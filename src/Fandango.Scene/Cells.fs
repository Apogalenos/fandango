namespace Fandango.Scene

open System
open System.Text.RegularExpressions

/// <summary>
/// The columns of a cell of a tracker page.
/// </summary>
[<RequireQualifiedAccess>]
type private Slot =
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
    /// The voices a script binds for its pages.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <returns>The names, in order.</returns>
    let private voices text =
        [ for found in Regex.Matches(text, @"(?m)^let\s+(\w+)\s*=.*Tracker\.voice") -> found.Groups[1].Value ]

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
