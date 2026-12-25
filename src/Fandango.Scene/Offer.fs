namespace Fandango.Scene

open System
open Fandango.Reading

/// <summary>
/// Which text the cursor is inside.
/// </summary>
type Writing =
    | NoteText
    | HitText

/// <summary>
/// Where the cursor stands: which line, and how many characters along it.
/// </summary>
type Cursor =
    {
        /// The line, from nought.
        Line: int
        /// The characters before the cursor on that line.
        Column: int
    }

/// <summary>
/// A place in an offer that a completion walks, with the text that fills it in the example.
/// </summary>
type Hole =
    {
        /// The character where the example text starts, from nought.
        At: int
        /// The example text.
        Text: string
    }

/// <summary>
/// One completion: what is shown, what is inserted, and the places a completion walks.
/// </summary>
type Offer =
    {
        /// The text shown for the offer.
        Label: string
        /// The text inserted.
        Insert: string
        /// The places a completion walks, in order.
        Holes: Hole list
    }

module Offer =

    let private noteMarks = [ "!"; "^"; "~" ]

    let private hitPatterns = [ "x"; "."; "xx"; "x."; ".x"; "xxxx"; "x.x."; "...." ]

    /// <summary>
    /// Whether a reader accepts a text.
    /// </summary>
    /// <param name="read">The reader of that text.</param>
    /// <param name="text">The text.</param>
    /// <returns>True when the text has no fault.</returns>
    let private accepts read text =
        match read text with
        | Ok _ -> true
        | Error _ -> false

    /// <summary>
    /// The nearest spelling a reader names for a text, when the text is a fault and a spelling is named.
    /// </summary>
    /// <param name="read">The reader of that text.</param>
    /// <param name="text">The text.</param>
    /// <returns>The nearest spelling.</returns>
    let private nearest read text =
        match read text with
        | Ok _ -> None
        | Error faults -> faults |> List.tryPick _.Nearest

    let private noteSpellings =
        [ for letter in [ 'a' .. 'g' ] do
              for accidental in [ ""; "s"; "b" ] do
                  for octave in 0 .. 9 do
                      string letter + accidental + string octave ]
        |> List.filter (accepts NotesReader.read)

    /// <summary>
    /// The hole over the octave of a spelling, when it has one.
    /// </summary>
    /// <param name="spelling">The spelling.</param>
    /// <returns>The hole, or none.</returns>
    let private octaveHole spelling =
        match String.length spelling, spelling |> Seq.tryFindIndex Char.IsDigit with
        | 0, _
        | _, None -> []
        | _, Some at ->
            let digits =
                spelling[at..] |> Seq.takeWhile Char.IsDigit |> Seq.map string |> String.concat ""

            [ { At = at; Text = digits } ]

    /// <summary>
    /// An offer of one spelling.
    /// </summary>
    /// <param name="spelling">The spelling.</param>
    /// <returns>The offer.</returns>
    let private offerOf spelling =
        { Label = spelling
          Insert = spelling
          Holes = octaveHole spelling }

    /// <summary>
    /// The token the cursor is inside, up to the cursor.
    /// </summary>
    /// <param name="cursor">The cursor.</param>
    /// <param name="lines">The lines.</param>
    /// <returns>The token so far, or nothing when the cursor is not on a line.</returns>
    let private prefixAt cursor lines =
        match List.tryItem cursor.Line lines with
        | None -> ""
        | Some line ->
            let column = min (max cursor.Column 0) (String.length line)

            let start =
                line
                |> Seq.take column
                |> Seq.rev
                |> Seq.takeWhile (fun character -> not (Char.IsWhiteSpace character) && character <> '|')
                |> Seq.length
                |> (-) column

            line.Substring(start, column - start)

    /// <summary>
    /// The offers of a text of notes for what has been typed.
    /// </summary>
    /// <param name="typed">The token so far.</param>
    /// <returns>The offers. A note comes before a mark, and the nearest spelling the reader names comes first.</returns>
    let private notes typed =
        let spelled =
            match typed with
            | "" -> noteSpellings
            | prefix -> noteSpellings |> List.filter (fun spelling -> spelling.StartsWith prefix)
            |> List.map offerOf

        let rest =
            match typed = "" || typed = "." with
            | true -> [ offerOf "." ]
            | false -> []

        let marks =
            match accepts NotesReader.read typed with
            | false -> []
            | true ->
                noteMarks
                |> List.map (fun mark -> typed + mark)
                |> List.filter (accepts NotesReader.read)
                |> List.map offerOf

        let offered = spelled @ rest @ marks

        match nearest NotesReader.read typed with
        | Some spelling ->
            let rest = offered |> List.filter (fun offer -> offer.Insert <> spelling)
            offerOf spelling :: rest
        | None -> offered

    /// <summary>
    /// The offers of a text of hits for what has been typed.
    /// </summary>
    /// <param name="typed">The token so far.</param>
    /// <returns>The offers. The nearest spelling the reader names comes first.</returns>
    let private hits typed =
        let patterns =
            match typed with
            | "" -> hitPatterns
            | prefix -> hitPatterns |> List.filter (fun spelling -> spelling.StartsWith prefix)
            |> List.map offerOf

        match nearest HitsReader.read typed with
        | Some spelling ->
            let rest = patterns |> List.filter (fun offer -> offer.Insert <> spelling)
            offerOf spelling :: rest
        | None -> patterns

    /// <summary>
    /// The offers at a cursor inside a text of notes or a text of hits.
    /// </summary>
    /// <param name="writing">Which text the cursor is inside.</param>
    /// <param name="cursor">Where the cursor stands.</param>
    /// <param name="lines">The lines of the text.</param>
    /// <returns>The offers. A prefix keeps the spellings that start with it. A token the reader refuses offers the nearest spelling the reader names, and nothing invented past that.</returns>
    /// <example><code>[ "a" ] |> Offer.complete NoteText { Line = 0; Column = 1 }</code></example>
    let complete writing cursor lines =
        let typed = prefixAt cursor lines

        match writing with
        | NoteText -> notes typed
        | HitText -> hits typed
