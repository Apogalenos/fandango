namespace Fandango.Host

open System
open Fandango.Scene

/// <summary>
/// One row of the completion list.
/// </summary>
type Row =
    {
        /// The text shown.
        Shown: string
        /// The text written in place of what was typed.
        Written: string
        /// How many characters before the caret the writing replaces.
        Dropped: int
        /// How many characters after the caret it replaces too.
        Past: int
        /// The places a completion walks, in the written text.
        Holes: Hole list
    }

/// <summary>
/// What the caret is asking for.
/// </summary>
type Asked =
    | Music of Row list
    | Names

module Completion =

    /// <summary>
    /// The line and the column of an offset, both from nought.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <param name="offset">The offset, in characters.</param>
    /// <returns>The line and the column.</returns>
    let private place text offset =
        let _ = String.length text
        let held = text.Replace("\r\n", "\n")
        let cut = min (max offset 0) (String.length held)
        let head = held.Substring(0, cut)
        let broken = head.Split '\n'
        broken.Length - 1, String.length broken[broken.Length - 1]

    /// <summary>
    /// The opening quote of the string the column stands in, when it stands in one.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <param name="column">The column, from nought.</param>
    /// <returns>The index of the opening quote.</returns>
    let private opening line column =
        let rec scan index opened =
            match index >= column || index >= String.length line with
            | true -> opened
            | false ->
                match line[index] with
                | '"' ->
                    match opened with
                    | None -> scan (index + 1) (Some index)
                    | Some _ -> scan (index + 1) None
                | _ -> scan (index + 1) opened

        scan 0 None

    /// <summary>
    /// How many characters of the current token sit before the end of the text.
    /// </summary>
    /// <param name="text">The text up to the caret.</param>
    /// <returns>The length of the token.</returns>
    let private token text =
        text
        |> Seq.rev
        |> Seq.takeWhile (fun character -> not (Char.IsWhiteSpace character) && character <> '|')
        |> Seq.length

    /// <summary>
    /// How many characters of the name being typed sit before the caret.
    /// </summary>
    /// <param name="text">The text of the editor.</param>
    /// <param name="offset">The caret, in characters.</param>
    /// <returns>The length of that name.</returns>
    let typed text offset =
        let lineNumber, column = place text offset
        let lines = text.Replace("\r\n", "\n").Split '\n'
        let head = lines[lineNumber].Substring(0, min column (String.length lines[lineNumber]))

        head
        |> Seq.rev
        |> Seq.takeWhile (fun character -> Char.IsLetterOrDigit character || character = '_')
        |> Seq.length

    /// <summary>
    /// The rows a music text offers at an offset. Nothing, when the caret is not inside one.
    /// </summary>
    /// <param name="text">The text of the editor.</param>
    /// <param name="offset">The caret, in characters.</param>
    /// <returns>The rows, or nothing when the caret is outside a music text.</returns>
    let private music text offset =
        let lineNumber, column = place text offset
        let lines = text.Replace("\r\n", "\n").Split '\n'
        let line = lines[lineNumber]

        match opening line column with
        | None -> None
        | Some quote ->
            let inside = line.Substring(quote + 1, column - quote - 1)

            let writing =
                match line.Contains "Hits." with
                | true -> HitText
                | false -> NoteText

            let rows =
                [ inside ]
                |> Offer.complete writing { Line = 0; Column = String.length inside }
                |> List.map (fun offer ->
                    { Shown = offer.Label
                      Written = offer.Insert
                      Dropped = token inside
                      Past = 0
                      Holes = offer.Holes })

            Some rows

    /// <summary>
    /// The line and the column of a caret, both from nought.
    /// </summary>
    /// <param name="text">The text of the editor.</param>
    /// <param name="offset">The caret, in characters.</param>
    /// <returns>The line and the column.</returns>
    let position text offset = place text offset

    /// <summary>
    /// What the caret is asking for.
    /// </summary>
    /// <param name="text">The text of the editor.</param>
    /// <param name="offset">The caret, in characters.</param>
    /// <returns>The music rows, or a request for names.</returns>
    /// <example><code>Completion.asked "\"a" 2</code></example>
    let asked text offset =
        match music text offset with
        | Some rows -> Music rows
        | None -> Names

    /// <summary>
    /// The script the compiler reads: the references and the opens, then the editor's text.
    /// </summary>
    /// <param name="references">The assemblies, each a full path.</param>
    /// <param name="opens">The lines the song needs above it.</param>
    /// <param name="text">The text of the editor.</param>
    /// <returns>The script, and how many lines the references and the opens add.</returns>
    /// <example><code>Completion.prepared [] [] "let melody = []"</code></example>
    let prepared references opens text =
        let _ = String.length text

        let head =
            (references |> List.map (fun path -> "#r \"" + path + "\""))
            @ [ "open Fonia"; "open Fonia.Music"; "open Fandango" ]
            @ opens
            @ [ "" ]
            |> String.concat "\n"

        head + text.Replace("\r\n", "\n"), head |> Seq.filter ((=) '\n') |> Seq.length

    let private libraries =
        [ "Fonia.Flow.dll"
          "Fonia.Units.dll"
          "Fonia.Primitives.dll"
          "Fonia.Music.dll"
          "Fonia.Synth.dll"
          "Fonia.Patch.dll"
          "Fonia.Surface.dll"
          "Fonia.Phrase.dll"
          "Fonia.Engine.dll"
          "Fonia.Device.dll"
          "Fonia.Output.dll"
          "Fonia.Place.dll"
          "Fonia.Play.dll"
          "Fonia.Wav.dll"
          "Fonia.Render.dll"
          "Fonia.Instruments.dll"
          "Fandango.Kernel.dll"
          "Fandango.Reading.dll"
          "Fandango.Written.dll"
          "Fandango.Lowering.dll"
          "Fandango.Session.dll"
          "Fandango.Playing.dll" ]

    /// <summary>
    /// The assemblies a script needs so a name can be completed.
    /// </summary>
    /// <param name="directory">The folder the program is running from.</param>
    /// <returns>The full paths that are there.</returns>
    /// <example><code>Completion.references "."</code></example>
    let references directory =
        libraries
        |> List.map (fun name -> IO.Path.Combine(directory, name))
        |> List.filter IO.File.Exists
