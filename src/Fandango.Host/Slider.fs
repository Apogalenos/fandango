namespace Fandango.Host

open System
open Fandango.Scene
open Fandango.Stage
open Avalonia
open Avalonia.Controls
open Avalonia.Input
open Avalonia.Media
open Avalonia.Media.Immutable
open AvaloniaEdit
open AvaloniaEdit.Rendering

/// <summary>
/// What the sliders in a script need of the window they stand in.
/// </summary>
type SliderNeeds =
    {
        /// The colours of the theme.
        Tone: unit -> Tone
        /// The colour of a part, by its name.
        Colour: string -> Color
        /// Whether a song sounds.
        Sounding: unit -> bool
        /// The names of the sliders that are kept on show.
        Kept: unit -> string list
        /// Asks the player for the notes of a volume, given the script to ask with.
        Reach: string -> unit
        /// Plays them at another volume at once.
        Move: Held -> unit
        /// Gives the script to the player.
        Give: unit -> unit
        /// Closes whatever else is open over the script.
        Clear: unit -> unit
    }

/// <summary>
/// The sliders in a script, as the window sees them.
/// </summary>
type Slider =
    {
        /// Looks anew which sliders are kept on show.
        Look: unit -> unit
        /// Draws them anew, in the colours of the theme and of the song that sounds.
        Paint: unit -> unit
        /// Hears what the player tells.
        Hear: Report -> unit
        /// Whether the finger that was just lifted held one of them. It is told once.
        Spared: unit -> bool
    }

module Slider =

    let size = Size(138.0, 32.0)

    let private side = 15.0

    let private foot = 23.0

    /// <summary>
    /// How far along its scale a slider is drawn by a finger.
    /// </summary>
    /// <param name="across">The place, from the left of the slider.</param>
    /// <returns>From nought to one, and further past the ends.</returns>
    /// <example><code>69.0 |> Slider.along</code></example>
    let along across = (across - side) / (size.Width - 2.0 * side)

    /// <summary>
    /// Draws one slider.
    /// </summary>
    /// <param name="tone">The colours of the theme.</param>
    /// <param name="colour">The colour of its part.</param>
    /// <param name="held">Whether a finger holds it: then it says what it stands at.</param>
    /// <param name="fader">Its number.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private drawn tone colour held fader drawing =
        let drawing = drawing :> DrawingContext
        let ink = Color.Parse tone.Ink
        let whole = Rect(size = size).Deflate 1.0
        let long = size.Width - 2.0 * side
        let reach = side + long * (fader |> Fader.along fader.Stands)

        let line, round =
            match held with
            | true -> 22.0, 9.0
            | false -> 16.0, 8.0

        drawing.DrawRectangle(Slab.brush 0.10 ink, ImmutablePen(Slab.brush 0.16 ink, 1.0), whole, 10.0, 10.0)
        drawing.DrawRectangle(Slab.brush 0.2 ink, null, Rect(side, line - 2.0, long, 4.0), 2.0, 2.0)
        drawing.DrawRectangle(Slab.brush 1.0 colour, null, Rect(side, line - 2.0, reach - side, 4.0), 2.0, 2.0)
        drawing.DrawEllipse(Slab.brush 0.25 colour, null, Point(reach, line), round + 3.0, round + 3.0)
        drawing.DrawEllipse(Slab.brush 1.0 Colors.White, ImmutablePen(Slab.brush 0.25 Colors.Black, 1.0), Point(reach, line), round, round)
        drawing.DrawEllipse(Slab.brush 1.0 colour, null, Point(reach, line), 3.0, 3.0)

        match held with
        | false -> ()
        | true ->
            let words = fader |> Fader.shown |> Slab.lettered 10.0 FontWeight.SemiBold (Slab.brush 1.0 ink)
            drawing.DrawText(words, Point((size.Width - words.Width) / 2.0, 1.0))

    /// <summary>
    /// The sliders that stand in a script, each right after its number.
    /// </summary>
    /// <param name="needs">What they need of the window.</param>
    /// <param name="script">The editor of the script.</param>
    /// <returns>The sliders.</returns>
    /// <remarks>They take room in their line and hide nothing, and the text itself never holds them. A volume is heard as it moves. The script is written when the finger is lifted, as one step to undo.</remarks>
    /// <example><code>script |> Slider.within needs</code></example>
    let within needs script =
        let script = script :> TextEditor
        let view = script.TextArea.TextView
        let grip = ref None
        let spared = ref false
        let faces = ref Map.empty
        let stale = ref true
        let found = ref []

        let standing () =
            match !stale with
            | false -> ()
            | true ->
                stale := false
                let text = script.Text
                found := needs.Kept() |> List.choose (fun name -> name |> Rack.sought text |> Option.map (fun fader -> name, fader))

            !found

        let current name =
            match !grip with
            | Some(own, held) when own = name -> held |> Hand.numbered |> Option.map (fun fader -> fader, true)
            | Some _
            | None -> name |> Rack.sought script.Text |> Option.map (fun fader -> fader, false)

        let paint name image =
            let image = image :> Image

            current name
            |> Option.iter (fun (fader, held) ->
                let tone, colour = needs.Tone(), needs.Colour fader.Part
                Automation.AutomationProperties.SetName(image, $"slider {name} {Fader.shown fader}")

                image.Source <-
                    { new IImage with
                        /// <summary>
                        /// As large as a slider.
                        /// </summary>
                        member _.Size = size

                        /// <summary>
                        /// Draws the slider.
                        /// </summary>
                        /// <param name="drawing">What is drawn on.</param>
                        /// <param name="_source">The part of it asked for.</param>
                        /// <param name="_target">Where it goes.</param>
                        member _.Draw(drawing, _source, _target) = drawing |> drawn tone colour held fader })

        let ask name =
            match !grip, needs.Sounding() with
            | Some(_, held), true ->
                held
                |> Hand.asking script.Text
                |> Option.iter (fun (asked, held) ->
                    grip := Some(name, held)
                    needs.Reach asked)
            | Some _, false
            | None, _ -> ()

        let move name change =
            match !grip with
            | Some(_, held) ->
                let moved = held |> Hand.fading change
                grip := Some(name, moved)

                match moved = held with
                | true -> ()
                | false -> moved |> Hand.heard |> Option.iter needs.Move
            | None -> ()

        let keep name image =
            let put = !grip |> Option.bind (snd >> Hand.kept script.Text)
            grip := None

            match put with
            | None -> paint name image
            | Some(put, _) ->
                script.Document.Replace(put.Start, put.Gone, put.Put)

                match needs.Sounding() with
                | true -> needs.Give()
                | false -> ()

        let made name =
            let image = Image(Stretch = Stretch.None, Width = size.Width, Height = size.Height, Margin = Thickness(6.0, 2.0))
            image.Cursor <- new Cursor(StandardCursorType.Hand)
            TextBlock.SetBaselineOffset(image, foot)
            paint name image

            let pulled event =
                let event = event :> PointerEventArgs

                let step =
                    match event.KeyModifiers.HasFlag KeyModifiers.Shift with
                    | true -> Fader.fine
                    | false -> Fader.coarse

                move name (Fader.pulled step (along (event.GetPosition image).X))
                paint name image

            image.PointerPressed.Add(fun event ->
                event.Handled <- true

                match event.GetCurrentPoint(image).Properties.IsLeftButtonPressed, name |> Rack.sought script.Text with
                | true, Some fader ->
                    needs.Clear()
                    grip := Some(name, Hand.taking fader)
                    event.Pointer.Capture image
                    ask name
                    pulled event
                | true, None
                | false, _ -> ())

            image.PointerMoved.Add(fun event ->
                match !grip with
                | Some(own, _) when own = name -> pulled event
                | Some _
                | None -> ())

            image.PointerReleased.Add(fun event ->
                event.Handled <- true
                spared := true
                keep name image)

            image.PointerWheelChanged.Add(fun event ->
                event.Handled <- true

                match name |> Rack.sought script.Text, sign event.Delta.Y with
                | Some _, 0
                | None, _ -> ()
                | Some fader, turned ->
                    grip := Some(name, fader |> Hand.taking |> Hand.fading (Fader.stepped Fader.fine (5 * turned)))
                    keep name image)

            faces := !faces |> Map.add name image
            image

        let after start =
            let line = script.Document.GetLineByOffset start

            standing ()
            |> List.map (fun (name, fader) -> fader.From + Fader.length fader, name)
            |> List.filter (fun (place, _) -> place >= start && place <= line.EndOffset)
            |> List.sort
            |> List.tryHead

        view.ElementGenerators.Add
            { new VisualLineElementGenerator() with
                /// <summary>
                /// Finds the next number whose slider is kept.
                /// </summary>
                /// <param name="start">The place it is looked for from, in characters.</param>
                /// <returns>Where the number ends, or one less than nought when the line has no more.</returns>
                member _.GetFirstInterestedOffset start =
                    after start |> Option.map fst |> Option.defaultValue -1

                /// <summary>
                /// Makes the slider.
                /// </summary>
                /// <param name="offset">Where the number ends.</param>
                /// <returns>The slider, which stands for no character, or nothing where there is none.</returns>
                member _.ConstructElement offset =
                    match after offset with
                    | Some(place, name) when place = offset -> InlineObjectElement(0, made name)
                    | Some _
                    | None -> Unchecked.defaultof<_> }

        let look () =
            stale := true
            view.Redraw()

        script.TextChanged.Add(fun _ ->
            let before = !found |> List.map fst
            stale := true

            match standing () |> List.map fst = before with
            | true -> ()
            | false -> view.Redraw())

        let paintAll () =
            !faces |> Map.iter paint

        { Look = look
          Paint = paintAll
          Hear =
            fun report ->
                match !grip with
                | Some(name, held) ->
                    let known, heard = held |> Hand.told report
                    grip := Some(name, known)
                    heard |> Option.iter needs.Move

                    match report with
                    | Report.Began _ -> ask name
                    | _ -> ()
                | None -> ()

                match report with
                | Report.Began _
                | Report.Ended -> paintAll ()
                | _ -> ()
          Spared =
            fun () ->
                let was = !spared
                spared := false
                was }
