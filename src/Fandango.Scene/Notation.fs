namespace Fandango.Scene

open System
open System.Text.RegularExpressions

/// <summary>
/// The names in which notes are shown. A script is always written, saved and played with the English ones.
/// </summary>
/// <remarks>All of them name fixed pitches, so that c is do, Sa, ハ and 1 in every song.</remarks>
[<RequireQualifiedAccess>]
type Notation =
    | English
    | Solfège
    | Sargam
    | Iroha
    | Jianpu
    | Arabic

/// <summary>
/// One note of a script that is shown by another name.
/// </summary>
type Renamed =
    {
        /// The character it begins at in what is written, from nought.
        At: int
        /// How many characters are written.
        Long: int
        /// The character it begins at in what is shown, from nought.
        Seat: int
        /// What is shown.
        Words: string
        /// The columns it takes at the least, so that the pages of a tracker stay in line.
        Room: int
    }

/// <summary>
/// A script as it is written, and as it is shown.
/// </summary>
type Gloss =
    {
        /// What is written.
        English: string
        /// What is shown.
        Display: string
        /// The notes that are shown by another name, in the order of the script.
        Renamed: Renamed list
    }

module Notation =

    let all = [ Notation.English; Notation.Solfège; Notation.Sargam; Notation.Iroha; Notation.Jianpu; Notation.Arabic ]

    let private note = Regex @"(?<![\w#])(?<letter>[a-g])(?<bent>[sb_]?)(?<octave>\d)(?!\w)"

    let private word = Regex @"^(?:[a-g][sb]?\d[!^~]*(?:\+[a-g][sb]?\d[!^~]*)*)$"

    let private quiet = Regex @"^(?:[.%~]|:\d+)$"

    /// <summary>
    /// The name of a system, as it is offered.
    /// </summary>
    /// <param name="notation">The system.</param>
    /// <returns>The name.</returns>
    /// <example><code>Notation.Iroha |> Notation.title</code></example>
    let title notation =
        match notation with
        | Notation.English -> "English"
        | Notation.Solfège -> "Solfège"
        | Notation.Sargam -> "Sargam"
        | Notation.Iroha -> "Iroha"
        | Notation.Jianpu -> "Jianpu"
        | Notation.Arabic -> "Arabic"

    /// <summary>
    /// The system of a name.
    /// </summary>
    /// <param name="name">The name.</param>
    /// <returns>The system, or English when no system has that name.</returns>
    /// <example><code>"Sargam" |> Notation.titled</code></example>
    let titled name =
        all |> List.tryFind (fun notation -> title notation = name) |> Option.defaultValue Notation.English

    /// <summary>
    /// The half-tone of a letter above c.
    /// </summary>
    /// <param name="letter">The letter.</param>
    /// <param name="bent">An s for a sharp note, a b for a flat one.</param>
    /// <returns>The half-tone, from nought to eleven.</returns>
    let private tone letter bent =
        let natural =
            match letter with
            | "c" -> 0
            | "d" -> 2
            | "e" -> 4
            | "f" -> 5
            | "g" -> 7
            | "a" -> 9
            | _ -> 11

        match bent with
        | "s" -> (natural + 1) % 12
        | "b" -> (natural + 11) % 12
        | _ -> natural

    /// <summary>
    /// The place of a letter in the scale of c.
    /// </summary>
    /// <param name="letter">The letter.</param>
    /// <returns>The place, from nought.</returns>
    let private degree letter = "cdefgab".IndexOf(string letter)

    /// <summary>
    /// The sign of a sharp or a flat note.
    /// </summary>
    /// <param name="sharp">What a sharp note has.</param>
    /// <param name="flat">What a flat note has.</param>
    /// <param name="bent">An s for a sharp note, a b for a flat one.</param>
    /// <returns>The sign, or an empty text.</returns>
    let private accidental sharp flat bent =
        match bent with
        | "s" -> sharp
        | "b" -> flat
        | _ -> ""

    /// <summary>
    /// The dots of an octave in numbered notation: none in the middle one, over the number above it and under the number below it.
    /// </summary>
    /// <param name="octave">The octave.</param>
    /// <returns>The dots, which stand on the character before them.</returns>
    let private dotted octave =
        match octave - 4 with
        | higher when higher >= 0 -> String('\u0307', higher)
        | lower -> String('\u0323', -lower)

    /// <summary>
    /// A note by its name in a system, with or without its octave.
    /// </summary>
    /// <param name="notation">The system.</param>
    /// <param name="letter">The English letter.</param>
    /// <param name="bent">An s for a sharp note, a b for a flat one.</param>
    /// <param name="octave">The octave, if it is to be told.</param>
    /// <returns>The name.</returns>
    let private named notation letter bent octave =
        let digit = octave |> Option.map string<int> |> Option.defaultValue ""

        match notation with
        | Notation.English -> $"{letter}{bent}{digit}"
        | Notation.Solfège ->
            let name = [ "do"; "re"; "mi"; "fa"; "sol"; "la"; "si" ][degree letter]
            $"""{name}{accidental "♯" "♭" bent}{digit}"""
        | Notation.Sargam ->
            let name = [ "Sa"; "re"; "Re"; "ga"; "Ga"; "ma"; "Ma"; "Pa"; "dha"; "Dha"; "ni"; "Ni" ][tone letter bent]
            $"{name}{digit}"
        | Notation.Iroha ->
            let name = "ハニホヘトイロ"[degree letter]
            $"""{accidental "嬰" "変" bent}{name}{digit}"""
        | Notation.Jianpu -> $"""{accidental "♯" "♭" bent}{degree letter + 1}{octave |> Option.map dotted |> Option.defaultValue ""}"""
        | Notation.Arabic ->
            let name = [ "دو"; "ري"; "مي"; "فا"; "صول"; "لا"; "سي" ][degree letter]
            $"""{name}{'\u200E'}{accidental "♯" "♭" bent}{digit}"""

    /// <summary>
    /// The columns a text takes where every letter is as wide as another: two for a Japanese sign, none for a dot that stands on the sign before it.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>The columns.</returns>
    /// <example><code>"嬰ハ4" |> Notation.columns</code></example>
    let columns text =
        string text
        |> Seq.sumBy (fun sign ->
            match sign with
            | '\u0307'
            | '\u0323'
            | '\u200E' -> 0
            | sign when sign >= '\u3000' && sign <= '\u9FFF' -> 2
            | _ -> 1)

    /// <summary>
    /// A text with every note in it renamed.
    /// </summary>
    /// <param name="notation">The system.</param>
    /// <param name="text">The text.</param>
    /// <returns>The text.</returns>
    let private renamed notation text =
        note.Replace(
            string text,
            MatchEvaluator(fun found ->
                named notation found.Groups["letter"].Value (found.Groups["bent"].Value.Trim '_') (Some(int found.Groups["octave"].Value)))
        )

    /// <summary>
    /// Whether a text reads as notes. One word may be unfinished, as long as there are two others.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>True when it does.</returns>
    let private musical text =
        let words = (string text).Split([| ' '; '|'; '\t'; '\n'; '\r' |], StringSplitOptions.RemoveEmptyEntries)
        let notes = words |> Array.filter word.IsMatch |> Array.length
        let others = words |> Array.filter (fun other -> not (word.IsMatch other || quiet.IsMatch other)) |> Array.length

        match others with
        | 0 -> notes > 0
        | 1 -> notes > 1
        | _ -> false

    /// <summary>
    /// A key of the keyboard by its name alone, without its octave.
    /// </summary>
    /// <param name="notation">The system.</param>
    /// <param name="number">The key, sixty for middle c. A black key is named as a sharp note.</param>
    /// <returns>The name.</returns>
    /// <example><code>60 |> Notation.key Notation.Sargam</code></example>
    let key notation number =
        let bent =
            match List.contains (number % 12) [ 1; 3; 6; 8; 10 ] with
            | true -> "s"
            | false -> ""

        named notation ("ccddeffggaab".Substring(number % 12, 1)) bent None

    /// <summary>
    /// A key of the keyboard by its name and its octave.
    /// </summary>
    /// <param name="notation">The system.</param>
    /// <param name="number">The key, sixty for middle c. A black key is named as a sharp note.</param>
    /// <returns>The name.</returns>
    /// <example><code>60 |> Notation.pitch Notation.Jianpu</code></example>
    let pitch notation number =
        let bent =
            match List.contains (number % 12) [ 1; 3; 6; 8; 10 ] with
            | true -> "s"
            | false -> ""

        named notation ("ccddeffggaab".Substring(number % 12, 1)) bent (Some(number / 12 - 1))

    /// <summary>
    /// The columns a note takes on the page of a tracker.
    /// </summary>
    /// <param name="notation">The system.</param>
    /// <returns>The columns of its longest name.</returns>
    let private widest notation =
        match notation with
        | Notation.English
        | Notation.Jianpu -> 3
        | Notation.Sargam -> 4
        | Notation.Solfège
        | Notation.Iroha
        | Notation.Arabic -> 5

    /// <summary>
    /// The notes of one line of a script by their names in a system.
    /// </summary>
    /// <param name="notation">The system.</param>
    /// <param name="line">The line.</param>
    /// <returns>Each note, by its place in the line. What is shown stands where it is written, as if nothing before it had changed.</returns>
    /// <example><code>"let a = \"c4 e4\" |> Notes.on pad" |> Notation.line Notation.Solfège</code></example>
    let line notation line =
        let quoted () =
            line
            |> Syntax.runs
            |> List.filter (fun (from, count, word) -> word = Quoted && musical ((string line).Substring(from, count).Trim '"'))
            |> List.collect (fun (from, count, _) ->
                [ for found in note.Matches((string line).Substring(from, count)) ->
                      { At = from + found.Index
                        Long = found.Length
                        Seat = from + found.Index
                        Words = renamed notation found.Value
                        Room = 0 } ])

        match notation, Cells.pitched line with
        | Notation.English, _ -> []
        | _, [] -> quoted ()
        | _, cells ->
            cells
            |> List.map (fun (from, sign) ->
                { At = from
                  Long = String.length sign
                  Seat = from
                  Words = renamed notation sign
                  Room = widest notation })

    /// <summary>
    /// A script and what is shown of it.
    /// </summary>
    /// <param name="notation">The system.</param>
    /// <param name="text">The script, in English names.</param>
    /// <returns>Both.</returns>
    /// <example><code>"let a = \"c4 e4\" |> Notes.on pad" |> Notation.glossed Notation.Solfège</code></example>
    let glossed notation text =
        let padded sign = sign.Words + String(' ', max 0 (sign.Room - columns sign.Words))

        let signs =
            match notation with
            | Notation.English -> []
            | _ ->
                (string text).Split '\n'
                |> Array.toList
                |> List.mapFold (fun from words -> line notation words |> List.map (fun sign -> { sign with At = from + sign.At }), from + words.Length + 1) 0
                |> fst
                |> List.concat

        let placed, _ =
            signs
            |> List.mapFold
                (fun grown sign ->
                    let words = padded sign
                    { sign with Words = words; Seat = sign.At + grown }, grown + words.Length - sign.Long)
                0

        let parts, reached =
            placed
            |> List.mapFold (fun reached sign -> (string text).Substring(reached, sign.At - reached) + sign.Words, sign.At + sign.Long) 0

        { English = text
          Display = String.concat "" parts + (string text).Substring reached
          Renamed = placed }

    /// <summary>
    /// What is said about notes, in the names of a system: notes by themselves, or lines of a script with notes in them. Everything else stays as it is.
    /// </summary>
    /// <param name="notation">The system.</param>
    /// <param name="text">The text, in English names.</param>
    /// <returns>The text.</returns>
    /// <example><code>"c4+e4 . g4" |> Notation.told Notation.Solfège</code></example>
    let told notation text =
        match notation, musical ((string text).Replace("_", "").Trim '"') with
        | Notation.English, _ -> text
        | _, true -> renamed notation text
        | _, false -> (text |> glossed notation).Display

    /// <summary>
    /// Where a place of the script stands in what is shown of it.
    /// </summary>
    /// <param name="gloss">The script and what is shown.</param>
    /// <param name="place">The place in what is written, in characters.</param>
    /// <returns>The place in what is shown. A place within a note that is renamed is where the note begins.</returns>
    /// <example><code>8 |> Notation.shownAt gloss</code></example>
    let shownAt gloss place =
        match gloss.Renamed |> List.tryFindBack (fun sign -> sign.At < place) with
        | None -> place
        | Some sign when place < sign.At + sign.Long -> sign.Seat
        | Some sign -> place + sign.Seat + sign.Words.Length - sign.At - sign.Long

    /// <summary>
    /// Where a place of what is shown stands in the script.
    /// </summary>
    /// <param name="gloss">The script and what is shown.</param>
    /// <param name="place">The place in what is shown, in characters.</param>
    /// <returns>The place in what is written. A place within a note that is renamed is within the note there too.</returns>
    /// <example><code>12 |> Notation.writtenAt gloss</code></example>
    let writtenAt gloss place =
        match gloss.Renamed |> List.tryFindBack (fun sign -> sign.Seat < place) with
        | None -> place
        | Some sign when place < sign.Seat + sign.Words.Length -> sign.At + 1
        | Some sign -> place + sign.At + sign.Long - sign.Seat - sign.Words.Length

    /// <summary>
    /// The script after a change was typed into what is shown of it.
    /// </summary>
    /// <param name="gloss">The script and what was shown.</param>
    /// <param name="shown">What is shown now.</param>
    /// <param name="caret">The caret in it, in characters.</param>
    /// <returns>The script, and the caret in it.</returns>
    /// <remarks>What did not change is written as it was. A renamed note is one sign: what takes away a part of it takes away the whole, and what is typed into it stands after it.</remarks>
    /// <example><code>"let a = \"do4 mi4 g4\" |> Notes.on pad" |> Notation.typed gloss 19</code></example>
    let typed gloss shown caret =
        let before, after = gloss.Display, string shown
        let common limit same = Seq.initInfinite id |> Seq.takeWhile (fun index -> index < limit && same index) |> Seq.length
        let ends limit = common limit (fun index -> before[before.Length - 1 - index] = after[after.Length - 1 - index])
        let last = after.Length - caret |> min before.Length |> min after.Length |> ends
        let first = common (min before.Length after.Length - last) (fun index -> before[index] = after[index])
        let until = before.Length - last
        let within place = gloss.Renamed |> List.tryFind (fun sign -> sign.Seat < place && place < sign.Seat + sign.Words.Length)

        let from, until =
            match first = until, within first, within until with
            | true, Some sign, _ -> sign.At + sign.Long, sign.At + sign.Long
            | true, None, _ -> writtenAt gloss first, writtenAt gloss first
            | false, opening, closing ->
                opening |> Option.map _.At |> Option.defaultValue (writtenAt gloss first),
                closing |> Option.map (fun sign -> sign.At + sign.Long) |> Option.defaultValue (writtenAt gloss until)

        let added = after.Substring(first, after.Length - last - first)
        let text = gloss.English.Substring(0, from) + added + gloss.English.Substring until

        let caret =
            match caret - first with
            | past when past < 0 -> writtenAt gloss caret
            | past when past <= added.Length -> from + past
            | past -> writtenAt gloss (until + past - added.Length) |> max 0 |> min text.Length

        text, caret

    /// <summary>
    /// What is shown of a song, its notes in the names of a system.
    /// </summary>
    /// <param name="notation">The system.</param>
    /// <param name="board">What is shown, in English names.</param>
    /// <returns>What is shown.</returns>
    /// <example><code>board |> Notation.scene Notation.Iroha</code></example>
    let scene notation board =
        match notation with
        | Notation.English -> board
        | _ ->
            { board with
                Lanes =
                    board.Lanes
                    |> List.map (fun lane ->
                        { lane with
                            Blocks = lane.Blocks |> List.map (fun block -> { block with Called = told notation block.Called }) }) }
