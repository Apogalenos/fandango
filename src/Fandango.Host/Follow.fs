namespace Fandango.Host

open System.Text.RegularExpressions
open Fandango.Reading
open Fandango.Scene

/// <summary>
/// One sign of a quoted music text that sounds.
/// </summary>
type private Sign =
    {
        /// The character of the script it starts at, from nought.
        Place: int
        /// How many characters it takes.
        Size: int
        /// The beat it is struck, from the start of its text.
        Onset: float
        /// The share of a bar, in beats, that one step of its bar takes.
        Step: float
        /// The key, or nothing for a hit.
        Pitch: int option
    }

/// <summary>
/// A quoted music text of the script.
/// </summary>
type private Quote =
    {
        /// The character of the script its first quotation mark stands at.
        Opens: int
        /// How long it lasts, in beats.
        Beats: float
        /// The signs that sound, in order.
        Signs: Sign list
    }

/// <summary>
/// A name the script gives, and what is written for it.
/// </summary>
type private Definition =
    {
        /// The name.
        Name: string
        /// The character its line starts at.
        Starts: int
        /// What is written, up to the next line that begins at the margin.
        Body: string
    }

module Follow =

    let private beatsInBar = 4.0

    let private quoted = Regex "\"([^\"\\\\\\n]*)\""

    let private defining = Regex(@"^let\s+(\w+)[^\n]*(\n([ \t][^\n]*|[ \t]*(?=\n)))*", RegexOptions.Multiline)

    let private spreading = @"\b(?:Notes|Hits)\.over\s+(\d+)<beat>"

    let private rowed = @"\bTracker\.rows\s+(\d+)<row/beat>"

    let private channelled = @"\bTracker\.channel\s+(\d+)<ch>"

    let private cell = Regex @"\(\s*(\w+)\s*,\s*\w+\s*,\s*\w+\s*,\s*\w+\s*\)"

    let private row = Regex @"\([^()\n]*\)(?:[ \t]*,[ \t]*\([^()\n]*\))+"

    let private word = Regex "\"[^\"\\n]*\"|\\w+"

    /// <summary>
    /// The signs of a text of notes or of hits, with the beats they are struck on.
    /// </summary>
    /// <param name="lasting">The beats a bar of the text lasts.</param>
    /// <param name="opens">The character of the script the quotation mark stands at.</param>
    /// <param name="text">The text between the marks.</param>
    /// <returns>The quote, or nothing when the text is not music.</returns>
    let private quote lasting opens text =
        let signs readings bars =
            bars
            |> List.collect (fun bar ->
                let step = lasting / float (List.length bar.Steps)

                bar.Steps
                |> List.collect (fun written ->
                    let place = opens + written.Place.Character
                    let onset = float (bar.Number - 1) * lasting + float (written.Place.Step - 1) * step
                    readings place onset step written))

        let note place onset step written =
            let signsOf soundings =
                let spelled = written.Token.Split '+' |> List.ofArray
                let offsets = spelled |> List.scan (fun at piece -> at + String.length piece + 1) 0 |> List.truncate (List.length spelled)

                List.zip3 spelled offsets soundings
                |> List.map (fun (piece, offset, sounding) ->
                    let (Fonia.Music.Note.Number key) = sounding.Note
                    { Place = place + offset; Size = String.length piece; Onset = onset; Step = step; Pitch = Some key })

            match written.Reading with
            | Silent -> []
            | Sounds sounding -> signsOf [ sounding ]
            | Stacked soundings -> signsOf soundings

        let hit place onset step written =
            let share = step / float (List.length written.Reading)

            written.Reading
            |> List.mapi (fun index letter -> index, letter)
            |> List.choose (fun (index, letter) ->
                match letter with
                | Gap -> None
                | Hit ->
                    Some
                        { Place = place + index
                          Size = 1
                          Onset = onset + float index * share
                          Step = share
                          Pitch = None })

        match NotesReader.read text, HitsReader.read text with
        | Ok [], _
        | _, Ok [] -> None
        | Ok bars, _ -> Some { Opens = opens; Beats = float (List.length bars) * lasting; Signs = signs note bars }
        | Error _, Ok bars -> Some { Opens = opens; Beats = float (List.length bars) * lasting; Signs = signs hit bars }
        | Error _, Error _ -> None

    /// <summary>
    /// The signs of a tracker page, one row after another.
    /// </summary>
    /// <param name="channel">The channel wanted, counted from one, or every channel.</param>
    /// <param name="rows">The rows in a beat.</param>
    /// <param name="definition">The name the page is given to.</param>
    /// <returns>The quote.</returns>
    let private paged channel rows definition =
        let lines = row.Matches definition.Body |> List.ofSeq
        let step = 1.0 / rows

        let signs =
            lines
            |> List.indexed
            |> List.collect (fun (index, line) ->
                cell.Matches line.Value
                |> List.ofSeq
                |> List.indexed
                |> List.filter (fun (across, _) -> channel |> Option.forall ((=) (across + 1)))
                |> List.choose (fun (_, found) ->
                    let written = found.Groups[1]

                    let sign pitch =
                        { Place = definition.Starts + line.Index + written.Index
                          Size = written.Length
                          Onset = float index * step
                          Step = step
                          Pitch = pitch }

                    match written.Value, NotesReader.read (written.Value.Replace("_", "")) with
                    | "hit", _ -> Some(sign None)
                    | _, Ok [ { Steps = [ { Reading = Sounds { Note = Fonia.Music.Note.Number key } } ] } ] -> Some(sign (Some key))
                    | _ -> None))

        { Opens = definition.Starts
          Beats = float (List.length lines) * step
          Signs = signs }

    /// <summary>
    /// The music texts a name is made of, in the order they are written, those of the names it uses in their place.
    /// </summary>
    /// <param name="wanted">The channel wanted of a tracker page, or every channel.</param>
    /// <param name="earlier">The names given before it, the nearest first.</param>
    /// <param name="definition">The name.</param>
    /// <returns>The quotes.</returns>
    /// <remarks>A name uses only names given before it, so this ends.</remarks>
    let rec private quotes wanted earlier definition =
        let given sought =
            match Regex.Match(definition.Body, sought) with
            | found when found.Success -> Some(int found.Groups[1].Value)
            | _ -> None

        let lasting = given spreading |> Option.map float |> Option.defaultValue beatsInBar
        let channel = given channelled |> Option.orElse wanted

        match given rowed with
        | Some rows -> [ definition |> paged channel (float rows) ]
        | None ->
            word.Matches definition.Body
            |> Seq.skip 2
            |> List.ofSeq
            |> List.collect (fun found ->
                match found.Value.StartsWith '"' with
                | true -> found.Value.Trim '"' |> quote lasting (definition.Starts + found.Index) |> Option.toList
                | false ->
                    match earlier |> List.tryFindIndex (fun given -> given.Name = found.Value) with
                    | None -> []
                    | Some index -> earlier[index] |> quotes channel (List.skip (index + 1) earlier))

    /// <summary>
    /// The strikes a quote explains when it is laid at a beat, turned round by some beats.
    /// </summary>
    /// <param name="near">The strikes from that beat on, for as long as the quote lasts.</param>
    /// <param name="from">The beat.</param>
    /// <param name="turn">The beats it is turned by.</param>
    /// <param name="quote">The quote.</param>
    /// <returns>Each sign with a strike it explains.</returns>
    let private explained near from turn quote =
        quote.Signs
        |> List.choose (fun sign ->
            let onset = from + (sign.Onset + turn) % quote.Beats

            near
            |> List.tryFind (fun strike ->
                abs (strike.Begins - onset) < 0.45 * sign.Step
                && (Option.isNone strike.Key || Option.isNone sign.Pitch || strike.Key = sign.Pitch))
            |> Option.map (fun strike -> sign, strike))

    /// <summary>
    /// How well a quote fits the strikes from a beat on, from nought to one: signs that find no strike and strikes that
    /// find no sign both count against it.
    /// </summary>
    /// <param name="near">The strikes from that beat on, for as long as the quote lasts.</param>
    /// <param name="from">The beat.</param>
    /// <param name="turn">The beats it is turned by.</param>
    /// <param name="quote">The quote.</param>
    /// <returns>The fit.</returns>
    let private fit near from turn quote =
        let onsets = near |> List.distinctBy _.Begins |> List.length

        match List.length quote.Signs + onsets with
        | 0 -> 1.0
        | both -> 2.0 * float (explained near from turn quote |> List.length) / float both

    /// <summary>
    /// The turn of a quote that fits best: none when that fits well, or else one by whole steps, as a slipping part makes.
    /// </summary>
    /// <param name="near">The strikes from that beat on.</param>
    /// <param name="from">The beat.</param>
    /// <param name="quote">The quote.</param>
    /// <returns>The turn and its fit.</returns>
    let private turned near from quote =
        match fit near from 0.0 quote, quote.Signs with
        | straight, _ when straight >= 0.6 -> 0.0, straight
        | straight, [] -> 0.0, straight
        | straight, signs ->
            let step = signs |> List.map _.Step |> List.min

            (0.0, straight)
            :: [ for index in 1 .. int (quote.Beats / step) - 1 ->
                     let turn = float index * step
                     turn, fit near from turn quote ]
            |> List.maxBy snd

    /// <summary>
    /// The signs of one part and when they sound, found by laying its quotes one after another along its strikes.
    /// </summary>
    /// <param name="quotes">The quotes of the part, in the order they are used.</param>
    /// <param name="strikes">The strikes of the part.</param>
    /// <returns>The signs.</returns>
    let private along quotes strikes =
        let ends = strikes |> List.fold (fun last strike -> max last (strike.Begins + strike.Lasts)) 0.0
        let count = List.length quotes

        let rec lay from next found =
            match from < ends - 0.001 with
            | false -> List.concat found
            | true ->
                let turn, chosen, fitting, index =
                    [ for ahead in 0 .. count - 1 ->
                          let index = (next + ahead) % count
                          let quote = quotes[index]

                          let near =
                              strikes
                              |> List.filter (fun strike ->
                                  strike.Begins > from - 0.05 && strike.Begins < from + quote.Beats - 0.05)

                          let turn, fitting = quote |> turned near from
                          turn, (quote, near), fitting - 0.0001 * float ahead, index ]
                    |> List.maxBy (fun (_, _, fitting, _) -> fitting)

                let quote, near = chosen

                match fitting >= 0.5 with
                | false -> lay (from + beatsInBar) next found
                | true ->
                    let sung =
                        explained near from turn quote
                        |> List.map (fun (sign, strike) ->
                            { At = sign.Place
                              Length = sign.Size
                              Voice = strike.Part
                              Struck = strike.Begins
                              Held = strike.Lasts })

                    lay (from + quote.Beats) (index + 1) (sung :: found)

        match quotes with
        | [] -> []
        | _ -> lay 0.0 0 []

    /// <summary>
    /// The signs of a script and when they sound, for every part whose notes can be found again in a text it is made of.
    /// </summary>
    /// <param name="script">The script.</param>
    /// <param name="parts">The names of the parts.</param>
    /// <param name="strikes">What the song strikes.</param>
    /// <returns>The signs. A part that is not written as a text, or no longer sounds like it, gives none.</returns>
    /// <remarks>Nothing is guessed: a sign is only given for a strike on its own beat, at its own pitch.</remarks>
    /// <example><code>[] |> Follow.sung "let kick = \\"x . x .\\" |> Hits.on pulse" [ "kick" ]</code></example>
    let sung script parts strikes =
        let given =
            defining.Matches script
            |> Seq.map (fun found -> { Name = found.Groups[1].Value; Starts = found.Index; Body = found.Value })
            |> List.ofSeq
            |> List.rev

        parts
        |> List.distinct
        |> List.collect (fun part ->
            match given |> List.tryFindIndex (fun definition -> definition.Name = part) with
            | None -> []
            | Some index ->
                strikes
                |> List.filter (fun strike -> strike.Part = part)
                |> List.sortBy _.Begins
                |> along (given[index] |> quotes None (List.skip (index + 1) given)))

    /// <summary>
    /// The sections of a script and when each is played.
    /// </summary>
    /// <param name="script">The script.</param>
    /// <returns>For each section the beat it begins, how many beats it lasts, and the section. After one whose length is not a plain number nothing is known.</returns>
    let private timed script =
        Submit.staged script
        |> List.map (fun section -> section.Lasts |> Option.map (fun bars -> float bars * beatsInBar, section))
        |> List.takeWhile Option.isSome
        |> List.choose id
        |> List.mapFold (fun enters (stays, section) -> (enters, stays, section), enters + stays) 0.0
        |> fst

    /// <summary>
    /// The names in the sections of a script and when their parts strike in them.
    /// </summary>
    /// <param name="script">The script.</param>
    /// <param name="strikes">What the song strikes.</param>
    /// <returns>The names, each with one strike. A name in a section that is not being played has none then.</returns>
    /// <example><code>[] |> Follow.cast "[ [ kick ] |&gt; Bars.together 1&lt;bar&gt; ] |&gt; Song.inOrder 120.0&lt;bpm&gt;"</code></example>
    let cast script strikes =
        let struck = strikes |> List.groupBy (fun strike -> strike.Part) |> Map.ofList

        timed script
        |> List.collect (fun (enters, stays, section) ->
            section.Together
            |> List.collect (fun name ->
                struck
                |> Map.tryFind name.Word
                |> Option.defaultValue []
                |> List.filter (fun strike -> strike.Begins >= enters && strike.Begins < enters + stays)
                |> List.map (fun strike ->
                    { At = name.Place
                      Length = String.length name.Word
                      Voice = strike.Part
                      Struck = strike.Begins
                      Held = strike.Lasts })))

    /// <summary>
    /// The stretches of a script that stand for the sections of its song, and when each is played.
    /// </summary>
    /// <param name="script">The script.</param>
    /// <returns>The stretches: each section, and its name in the running order where it has one.</returns>
    /// <example><code>Follow.stretches "[ [ kick ] |&gt; Bars.together 1&lt;bar&gt; ] |&gt; Song.inOrder 120.0&lt;bpm&gt;"</code></example>
    let stretches script =
        timed script
        |> List.collect (fun (enters, stays, section) ->
            let stretch place size =
                { Written = place
                  Reach = size
                  Enters = enters
                  Stays = stays }

            stretch section.Bracket section.Size
            :: (section.Called |> Option.map (fun name -> stretch name.Place (String.length name.Word)) |> Option.toList))

    /// <summary>
    /// Where a stretch of a script stands after the script was edited.
    /// </summary>
    /// <param name="sent">The script as it was.</param>
    /// <param name="now">The script as it is.</param>
    /// <returns>Gives the new first character from the old one and the length, or nothing for a stretch inside of which something was edited.</returns>
    let private standing sent now =
        match String.length sent, String.length now, sent = now with
        | _, _, true -> fun from _ -> Some from
        | before, after, false ->
            let short = min before after
            let same = Seq.zip sent now |> Seq.takeWhile (fun (one, other) -> one = other) |> Seq.length

            let tail =
                Seq.zip (Seq.rev sent) (Seq.rev now)
                |> Seq.truncate (short - same)
                |> Seq.takeWhile (fun (one, other) -> one = other)
                |> Seq.length

            fun from count ->
                match from + count <= same, from >= before - tail with
                | true, _ -> Some from
                | false, true -> Some(from + after - before)
                | false, false -> None

    /// <summary>
    /// The signs that shine, moved to where they stand after the script was edited.
    /// </summary>
    /// <param name="sent">The script the signs were found in.</param>
    /// <param name="now">The script as it is.</param>
    /// <param name="lit">The signs.</param>
    /// <returns>The signs outside what was edited.</returns>
    /// <example><code>[] |> Follow.moved "a" "ab"</code></example>
    let moved sent now lit =
        let place = standing sent now
        lit |> List.choose (fun sign -> place sign.From sign.Count |> Option.map (fun from -> { sign with From = from }))

    /// <summary>
    /// The sections that are playing, moved to where they stand after the script was edited.
    /// </summary>
    /// <param name="sent">The script the sections were found in.</param>
    /// <param name="now">The script as it is.</param>
    /// <param name="passing">The sections.</param>
    /// <returns>The sections outside what was edited.</returns>
    /// <example><code>[] |> Follow.passed "a" "ab"</code></example>
    let passed sent now passing =
        let place = standing sent now
        passing |> List.choose (fun stretch -> place stretch.FirstSign stretch.Signs |> Option.map (fun first -> { stretch with FirstSign = first }))

    let private quotation = System.Text.RegularExpressions.Regex "\"[^\"\n]*\""

    /// <summary>
    /// Where a word that could not be read stands in the script.
    /// </summary>
    /// <param name="script">The script.</param>
    /// <param name="character">The character it stands at in its text, from one.</param>
    /// <param name="token">The word.</param>
    /// <returns>The place of its first letter, from nought: in the first text that has it at that character, or else the first place it stands by itself. Nothing, when it is not there any more.</returns>
    /// <example><code>"f#5" |> Follow.misread "let tune = \"a4 f#5\"" 4</code></example>
    let misread script character token =
        let alone = System.Text.RegularExpressions.Regex("(?<=[\"\\s|])" + System.Text.RegularExpressions.Regex.Escape token + "(?=[\"\\s|])")
        let places = alone.Matches script |> Seq.map _.Index |> List.ofSeq

        quotation.Matches script
        |> Seq.map (fun text -> text.Index + character)
        |> Seq.tryFind (fun place -> List.contains place places)
        |> Option.orElse (List.tryHead places)

    /// <summary>
    /// Where the script should be scrolled to for the signs that will sound to be seen.
    /// </summary>
    /// <param name="script">The script.</param>
    /// <param name="sung">The signs that will sound.</param>
    /// <param name="top">The first line in view, from nought.</param>
    /// <param name="high">How many lines are in view.</param>
    /// <returns>The line to have first in view, or nothing when every sign is in view already.</returns>
    /// <example><code>40 |> Follow.towards "let kick = \"x\"" [] 0</code></example>
    let towards script sung top high =
        let line at = script |> Seq.truncate at |> Seq.filter (fun letter -> letter = '\n') |> Seq.length

        match sung |> List.map (fun { Sung.At = at } -> at) |> List.distinct with
        | [] -> None
        | places ->
            let first, last = places |> List.min |> line, places |> List.max |> line

            match first >= top && last < top + high with
            | true -> None
            | false -> Some(line (Seq.length script) + 1 - high |> min (first - 1) |> max 0)
