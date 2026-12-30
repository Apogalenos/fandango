namespace Fandango.Scene

open System
open System.Text.RegularExpressions

/// <summary>
/// The columns of a cell of a tracker page.
/// </summary>
[<RequireQualifiedAccess>]
type Slot =
    | Pitch
    | Voice
    | Volume
    | Effect

/// <summary>
/// Where the caret stands in a cell of a tracker page.
/// </summary>
type private CellPlace =
    {
        /// The channel, from nought.
        Channel: int
        /// The column.
        Slot: Slot
        /// What stands in the column before the caret.
        Before: string
        /// What stands in it after the caret.
        After: string
        /// The rest of the line after the column.
        Beyond: string
    }

/// <summary>
/// The note column of one cell of a tracker page.
/// </summary>
type PitchCell =
    {
        /// The character of the script it starts at, from nought.
        From: int
        /// What it says: a note, an empty field, or a note's end.
        Sign: string
        /// The other columns of the cell, from the comma to the bracket.
        Beside: string
        /// What the same channel says in the rows above, the nearest first.
        Above: string list
        /// What it says in the rows below.
        Below: string list
        /// The channel, counted from one.
        Channel: int
    }

module Cells =

    let private slots = [ Slot.Pitch; Slot.Voice; Slot.Volume; Slot.Effect ]

    let private most = 12

    let private cell = Regex @"\(([^(),""]*),([^(),""]*),([^(),""]*),([^(),""]*)\)"

    let private row = Regex @"^\s*(let\s+\w+\s*=\s*)?\[?\s*\(([^(),""]*,){3}[^(),""]*\)"

    let private upTo = Regex @"^\s*(let\s+\w+\s*=\s*)?\[?\s*(\([^()""]*\)\s*,\s*)*\(([^()""]*)$"

    let private onward = Regex @"^\s*(,\s*|\)\s*,\s*\(\s*|\))"

    let private pitches =
        [ for octave in [ 4; 3; 5; 2; 6; 1; 7; 0; 8; 9 ] do
              for name in [ "c_"; "cs"; "db"; "d_"; "ds"; "eb"; "e_"; "f_"; "fs"; "gb"; "g_"; "gs"; "ab"; "a_"; "as"; "bb"; "b_" ] do
                  $"{name}{octave}" ]
        |> List.filter (fun name -> not (List.contains name [ "gs9"; "ab9"; "a_9"; "as9"; "bb9"; "b_9" ]))

    let private quiet = [ "___"; "__"; "off"; "cut" ]

    let private volumes = [ 64 .. -1 .. 0 ] |> List.map (fun loud -> $"v%02d{loud}")

    /// <summary>
    /// Whether a line holds a row of a page.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <returns>Whether it does.</returns>
    let private rowed line = row.IsMatch(string line)

    /// <summary>
    /// What an empty column is written as.
    /// </summary>
    /// <param name="slot">The column.</param>
    /// <returns>The sign.</returns>
    let private blank slot =
        match slot with
        | Slot.Voice -> "__"
        | Slot.Pitch
        | Slot.Volume
        | Slot.Effect -> "___"

    /// <summary>
    /// The cells of a row, each as what stands in its columns.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <returns>The cells, in order.</returns>
    let private cells line =
        [ for found in cell.Matches line -> [ for group in 1..4 -> found.Groups[group].Value.Trim() ] ]

    /// <summary>
    /// What stands in the note columns of a row of a tracker page.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <returns>Each sign and where it begins in the line, in order. None, for a line that is no row.</returns>
    /// <example><code>"[ (a_2, ba, ___, ___), (___, __, ___, ___)" |> Cells.pitched</code></example>
    let pitched line =
        match rowed line with
        | false -> []
        | true ->
            [ for found in cell.Matches line ->
                  let sign = found.Groups[1]
                  sign.Index + sign.Length - sign.Value.TrimStart().Length, sign.Value.Trim() ]

    /// <summary>
    /// The rows that touch a line, above it and below it.
    /// </summary>
    /// <param name="number">The line, from nought.</param>
    /// <param name="lines">The lines of the script.</param>
    /// <returns>The rows above, the nearest first, and the rows below.</returns>
    let private around number lines =
        let above = lines |> List.truncate number |> List.rev |> List.takeWhile rowed
        let below = lines |> List.skip (number + 1) |> List.takeWhile rowed
        above |> List.map cells, below |> List.map cells

    /// <summary>
    /// The note column that stands at a character of a script.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The column of its cell. Nothing beside it, and nothing for a hit, which has no note.</returns>
    /// <example><code>4 |> Cells.pitchAt "[ (a_2, ba, ___, ___) ]"</code></example>
    let pitchAt text character =
        let text = string text
        let begins = 1 + text.LastIndexOf('\n', max 0 (min character (String.length text) - 1))
        let line = text.Substring(begins).Split('\n')[0]

        [ for found in cell.Matches line -> found ]
        |> List.indexed
        |> List.tryPick (fun (channel, found) ->
            let written = found.Groups[1].Value
            let sign = written.Trim()
            let from = begins + found.Groups[1].Index + String.length written - String.length (written.TrimStart())

            match from <= character && character <= from + String.length sign, List.contains sign (quiet @ pitches) with
            | true, true ->
                let lines = text.Split '\n' |> List.ofArray
                let number = text.Substring(0, begins) |> Seq.filter ((=) '\n') |> Seq.length
                let above, below = lines |> around number
                let same = List.choose (List.tryItem channel >> Option.bind List.tryHead)

                Some
                    { From = from
                      Sign = sign
                      Beside = found.Value.Substring(found.Groups[2].Index - found.Index - 1).TrimEnd ')'
                      Above = same above
                      Below = same below
                      Channel = channel + 1 }
            | _, _ -> None)

    /// <summary>
    /// The voices a script binds for its pages.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <returns>The names, in order.</returns>
    /// <example><code>"let ba = Synths.tightBass |> Tracker.voice" |> Cells.voices</code></example>
    let voices text =
        [ for found in Regex.Matches(text, @"(?m)^let\s+(\w+)\s*=.*Tracker\.voice") -> found.Groups[1].Value ]

    /// <summary>
    /// The page that a character of a script stands in: the rows above and below it that follow each other without a gap.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>Where the first cell begins, and the text from there to the end of the last cell. Nothing outside a page.</returns>
    /// <example><code>4 |> Cells.pageAt "[ (a_2, ba, ___, ___), (hit, ki, ___, ___) ]"</code></example>
    let pageAt text character =
        let lines = (string text).Split '\n' |> List.ofArray
        let starts = lines |> List.scan (fun at line -> at + String.length line + 1) 0
        let number = (starts |> List.findIndexBack (fun start -> start <= max 0 character)) |> min (List.length lines - 1)

        let opens line =
            let line = string line
            line.Contains '[' && line.IndexOf '[' < line.IndexOf '('

        let above = lines |> List.truncate number |> List.rev |> List.takeWhile rowed
        let below = lines |> List.skip (number + 1) |> List.takeWhile (fun line -> rowed line && not (opens line))

        match rowed lines[number], opens lines[number], above |> List.tryFindIndex opens with
        | false, _, _ -> None
        | true, first, begun ->
            let back =
                match first, begun with
                | true, _ -> 0
                | false, Some index -> index + 1
                | false, None -> List.length above

            let top, foot = number - back, number + List.length below
            let from = starts[top] + lines[top].IndexOf '('
            let until = starts[foot] + lines[foot].LastIndexOf ')' + 1
            Some(from, (string text).Substring(from, until - from))

    /// <summary>
    /// The cells of a page, each as what stands in its four columns.
    /// </summary>
    /// <param name="page">The text of the page, from its first cell to its last.</param>
    /// <returns>The rows. Nothing, when the rows are not all as long, or something else than a comma stands between two cells.</returns>
    /// <example><code>"(a_2, ba, ___, ___), (hit, ki, ___, ___)" |> Cells.read</code></example>
    let read page =
        let lines = (string page).Split '\n'
        let rows = lines |> Array.map (cells >> Array.ofList)

        let tidy line =
            let found = [ for found in cell.Matches line -> found.Index, found.Index + found.Length ]
            found |> List.pairwise |> List.forall (fun ((_, ends), (starts, _)) -> (string line).Substring(ends, starts - ends).Trim() = ",")

        match lines |> Array.forall tidy, rows |> Array.map Array.length |> Array.distinct with
        | true, [| count |] when count > 0 -> Some rows
        | _, _ -> None

    /// <summary>
    /// A page with other words in one of its cells. When the cell is not as long as it was, every channel is brought in line again.
    /// </summary>
    /// <param name="row">The row, from nought.</param>
    /// <param name="channel">The channel, from nought.</param>
    /// <param name="words">What its four columns are to say.</param>
    /// <param name="page">The text of the page.</param>
    /// <returns>The text.</returns>
    /// <example><code>"(a_2, ba, ___, ___), (hit, ki, ___, ___)" |> Cells.rewritten 0 0 [ "c_3"; "ba"; "___"; "___" ]</code></example>
    let rewritten row channel words page =
        let joined words = "(" + String.concat ", " words + ")"
        let lines = (string page).Split '\n'
        let old = (cell.Matches lines[row])[channel]
        let fresh = joined words

        let put index line =
            match index = row with
            | true -> (string line).Remove(old.Index, old.Length).Insert(old.Index, fresh)
            | false -> line

        let changed = lines |> Array.mapi put

        match String.length fresh = old.Length with
        | true -> changed |> String.concat "\n"
        | false ->
            let rows = changed |> Array.map (cells >> List.map joined)
            let wide = rows |> List.ofArray |> List.transpose |> List.map (List.map String.length >> List.max)

            let aligned line held =
                let line = string line
                let starts, ends = line.IndexOf '(', line.LastIndexOf ')' + 1
                let last = List.length held - 1

                let set index (text, room) =
                    match index = last with
                    | true -> text
                    | false -> (text + ",").PadRight(room + 2)

                line.Substring(0, starts) + (List.zip held wide |> List.mapi set |> String.concat "") + line.Substring ends

            Array.map2 aligned changed rows |> String.concat "\n"

    /// <summary>
    /// What a column may hold, the likeliest first.
    /// </summary>
    /// <param name="named">The voices of the script.</param>
    /// <param name="above">What the column holds in the rows above, the nearest first.</param>
    /// <param name="below">What it holds in the rows below.</param>
    /// <param name="slot">The column.</param>
    /// <returns>The words.</returns>
    let private words named above below slot =
        let empty = blank slot

        let used =
            above @ below
            |> List.filter (fun word -> word <> empty && word <> "")
            |> List.countBy id
            |> List.sortByDescending snd
            |> List.map fst

        match slot with
        | Slot.Pitch -> used @ [ "hit"; "off"; empty; "cut" ] @ pitches
        | Slot.Voice ->
            match above |> List.exists (fun word -> List.contains word named) with
            | true -> empty :: used @ named
            | false -> used @ named @ [ empty ]
        | Slot.Volume -> empty :: used @ [ "v48"; "v32"; "v64"; "v16" ] @ volumes
        | Slot.Effect -> empty :: used @ [ "por"; "arp 3<semi>"; "arp 4<semi>"; "arp 7<semi>"; "arp 12<semi>"; "vib 30.0<cent>" ]
        |> List.distinct

    /// <summary>
    /// The cell the caret stands in.
    /// </summary>
    /// <param name="before">The line up to the caret.</param>
    /// <param name="after">The line from the caret.</param>
    /// <returns>The place, or nothing outside a cell of four columns.</returns>
    let private standing before after =
        let before, after = string before, string after

        match upTo.Match before with
        | found when found.Success ->
            let parts = found.Groups[3].Value.Split ','
            let ends = after.IndexOfAny [| ','; '('; ')' |]

            let rest, beyond =
                match ends with
                | -1 -> after, ""
                | _ -> after.Substring(0, ends), after.Substring ends

            slots
            |> List.tryItem (parts.Length - 1)
            |> Option.map (fun slot ->
                { Channel = before |> Seq.filter ((=) '(') |> Seq.length |> (+) -1
                  Slot = slot
                  Before = parts[parts.Length - 1].TrimStart()
                  After = rest.TrimEnd()
                  Beyond = rest.Substring(rest.TrimEnd().Length) + beyond })
        | _ -> None

    /// <summary>
    /// The guesses in a cell. Taking one goes on to the next column, or to the next channel.
    /// </summary>
    /// <param name="named">The voices of the script.</param>
    /// <param name="above">The rows above, the nearest first.</param>
    /// <param name="below">The rows below.</param>
    /// <param name="place">Where the caret stands.</param>
    /// <returns>The guesses. In a finished column what is there comes first, so that taking it only goes on.</returns>
    let private filling named above below place =
        let index = slots |> List.findIndex ((=) place.Slot)
        let held = List.choose (List.tryItem place.Channel >> Option.bind (List.tryItem index))
        let known = place.Slot |> words named (held above) (held below)
        let whole = place.Before + place.After

        let fitting =
            match whole = blank place.Slot || String.IsNullOrWhiteSpace whole, List.contains whole known with
            | true, _ -> known
            | false, true -> whole :: List.except [ whole ] known
            | false, false -> known |> List.filter _.StartsWith(place.Before, StringComparison.OrdinalIgnoreCase)

        let next = onward.Match place.Beyond

        let link, past =
            match next.Success, place.Slot with
            | true, _ -> next.Value, next.Length
            | false, Slot.Effect -> ")", 0
            | false, (Slot.Pitch | Slot.Voice | Slot.Volume) -> ", ", 0

        fitting
        |> List.truncate most
        |> List.map (fun word ->
            { Label = word
              Adds = word + link
              Drops = String.length place.Before
              Past = String.length place.After + past })

    /// <summary>
    /// A row as it is written.
    /// </summary>
    /// <param name="held">Its cells.</param>
    /// <returns>The text.</returns>
    let private written held =
        held |> List.map (fun words -> "(" + String.concat ", " words + ")") |> String.concat ", "

    /// <summary>
    /// The guesses where a row may begin, or where one ends.
    /// </summary>
    /// <param name="before">The line up to the caret.</param>
    /// <param name="after">The line from the caret.</param>
    /// <param name="above">The rows above, the nearest first.</param>
    /// <returns>An empty row and the row above again, or the channel a row still lacks. Nothing, elsewhere.</returns>
    let private rows before after above =
        let before, after = string before, string after
        let empty = slots |> List.map blank
        let guess text = { Label = string text; Adds = text; Drops = 0; Past = 0 }
        let own = cells before
        let closed = before.TrimEnd().EndsWith ')' && rowed before && after.Trim(' ', ']') = ""

        match String.IsNullOrWhiteSpace(before + after), closed, above with
        | true, _, last :: _ ->
            let lead = String.replicate (max 0 (6 - String.length before)) " "

            [ last |> List.map (fun _ -> empty); last ]
            |> List.map (fun held ->
                { guess (written held) with
                    Adds = lead + written held })
        | false, true, last :: _ when List.length last > List.length own -> [ guess (", " + written [ empty ]) ]
        | false, true, _ ->
            [ own |> List.map (fun _ -> empty); own ]
            |> List.map (fun held ->
                { guess (written held) with
                    Adds = "\n      " + written held })
        | _ -> []

    /// <summary>
    /// What may be written at the caret in a tracker page, the likeliest first.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="caret">The caret, in characters.</param>
    /// <returns>The guesses, twelve at most. Nothing at all, when the caret is not in a page.</returns>
    /// <remarks>Notes, volumes and effects used in the same channel of the page come first.</remarks>
    /// <example><code>Cells.at "[ (a_2, ba, ___, ___), (" 24</code></example>
    let at text caret =
        let text = string text
        let caret = caret |> max 0 |> min (String.length text)
        let head = text.Substring(0, caret).Split '\n'
        let number = head.Length - 1
        let lines = text.Split '\n' |> List.ofArray
        let before = head[number]
        let after = lines[number].Substring before.Length
        let above, below = lines |> around number
        let named = voices text
        let paged = above <> [] || below <> [] || lines[number].Contains "__" || named <> []

        let going =
            match lines |> List.tryItem (number - 1) with
            | Some last when last.TrimEnd().EndsWith ']' -> []
            | Some _
            | None -> above

        match paged, standing before after with
        | false, _ -> None
        | true, Some place -> Some(place |> filling named above below)
        | true, None ->
            match going |> rows before after with
            | [] -> None
            | guesses -> Some guesses
