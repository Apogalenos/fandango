namespace Fandango.Host

open Avalonia
open Avalonia.Media
open Avalonia.Media.TextFormatting
open AvaloniaEdit
open AvaloniaEdit.Rendering
open Fandango.Scene

module Engraving =

    /// <summary>
    /// The family a system is lettered in. The font of the script has no Arabic letters, and its Japanese ones are drawn too close.
    /// </summary>
    /// <param name="script">The family of the script.</param>
    /// <param name="notation">The system.</param>
    /// <returns>The family of the script, or that of this computer, which finds letters of every language.</returns>
    let private family script notation =
        match notation with
        | Notation.English
        | Notation.Solfège
        | Notation.Sargam -> script
        | Notation.Iroha
        | Notation.Jianpu
        | Notation.Arabic -> FontFamily.Default

    /// <summary>
    /// The name of a note as one piece of a line of the script.
    /// </summary>
    /// <param name="notation">The system.</param>
    /// <param name="sign">The note.</param>
    /// <param name="properties">How the letters it stands for are set.</param>
    /// <returns>The piece. It is as high as the letters round it and stands on their line.</returns>
    let private engraved notation sign properties =
        let properties = properties :> TextRunProperties
        let usual = properties.Typeface

        let set face words =
            FormattedText(words, System.Globalization.CultureInfo.InvariantCulture, FlowDirection.LeftToRight, face, properties.FontRenderingEmSize, properties.ForegroundBrush)

        let letter = set usual "0"
        let name = set (Typeface(family usual.FontFamily notation, usual.Style, usual.Weight)) sign.Words
        let wide = max name.WidthIncludingTrailingWhitespace (float sign.Room * letter.Width)

        { new DrawableTextRun() with
            /// <summary>
            /// How it is set.
            /// </summary>
            /// <returns>The properties.</returns>
            member _.Properties = properties

            /// <summary>
            /// How many characters it stands for in the line that is drawn.
            /// </summary>
            /// <returns>One.</returns>
            member _.Length = 1

            /// <summary>
            /// The room it takes.
            /// </summary>
            /// <returns>The size.</returns>
            member _.Size = Size(wide, letter.Height)

            /// <summary>
            /// Where its line lies, from its top.
            /// </summary>
            /// <returns>The distance.</returns>
            member _.Baseline = letter.Baseline

            /// <summary>
            /// Draws it.
            /// </summary>
            /// <param name="drawing">What is drawn on.</param>
            /// <param name="corner">Its left upper corner.</param>
            member _.Draw(drawing, corner) = drawing.DrawText(name, Point(corner.X, corner.Y + letter.Baseline - name.Baseline)) }

    /// <summary>
    /// Shows the notes of a script by the names of a system. The text of the editor stays as it is written: only its drawing changes, and a note is passed and taken away as one sign.
    /// </summary>
    /// <param name="notation">Tells the system, whenever a line is drawn.</param>
    /// <param name="editor">The editor.</param>
    /// <returns>What makes the names. It is to be added to the text view of the editor.</returns>
    /// <example><code>editor |> Engraving.names (fun () -> Notation.Solfège)</code></example>
    let names notation editor =
        let editor = editor :> TextEditor

        let after start =
            let line = editor.Document.GetLineByOffset start

            editor.Document.GetText line
            |> Notation.line (notation ())
            |> List.tryFind (fun sign -> line.Offset + sign.At >= start)
            |> Option.map (fun sign -> { sign with At = line.Offset + sign.At })

        { new VisualLineElementGenerator() with
            /// <summary>
            /// Finds the next note.
            /// </summary>
            /// <param name="start">The place it is looked for from, in characters.</param>
            /// <returns>Where it begins, or one less than nought when the line has no more.</returns>
            member _.GetFirstInterestedOffset start =
                after start |> Option.map _.At |> Option.defaultValue -1

            /// <summary>
            /// Makes the piece that shows a note.
            /// </summary>
            /// <param name="offset">Where the note begins, in characters.</param>
            /// <returns>The piece, or nothing where no note begins.</returns>
            member _.ConstructElement offset =
                match after offset with
                | Some sign when sign.At = offset ->
                    { new VisualLineElement(1, sign.Long) with
                        /// <summary>
                        /// Makes what is drawn.
                        /// </summary>
                        /// <param name="column">The column it is asked for.</param>
                        /// <param name="context">The line it stands in.</param>
                        /// <returns>The name of the note.</returns>
                        member this.CreateTextRun(column, context) = engraved (notation ()) sign this.TextRunProperties }
                | Some _
                | None -> Unchecked.defaultof<_> }
