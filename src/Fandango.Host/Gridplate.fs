namespace Fandango.Host

open System
open Fandango.Scene
open Fandango.Host.Slab
open Avalonia
open Avalonia.Media
open Avalonia.Media.Immutable

/// <summary>
/// What stands under a finger on the open steps of a text.
/// </summary>
type Grasp =
    | Dabs of Dab
    | Returns

/// <summary>
/// The steps of a text at one moment, with all that their drawing needs.
/// </summary>
type Gridplate =
    {
        /// The glass it is on.
        Slab: Slab
        /// The steps.
        Grid: Grid
        /// What is said under its name, or an empty text.
        Said: string
        /// Where the hand stands, counted in steps, on its way when it moves.
        Hand: float
        /// The lowest octave in sight, on its way when it changes.
        View: float
        /// What the pointer is over.
        Over: Grasp option
        /// The keys that the part has struck, and how long ago, in beats.
        Ringing: (int * float) list
    }

module Gridplate =

    /// <summary>
    /// Where everything stands on the glass.
    /// </summary>
    type private Layout =
        {
            /// How large it is.
            Whole: Size
            /// Where the steps are.
            Field: Rect
            /// Where the bars are, of no height when there is but one.
            Strip: Rect
            /// Where the pads are.
            Pads: Rect
            /// How many steps stand in one line.
            Line: int
            /// How many lines there are.
            Lines: int
            /// How many octaves of keys are in sight.
            Octaves: int
        }

    let private side = 18.0

    let private head = 62.0

    let private key = 15.0

    let private piano = 40.0

    /// <summary>
    /// Where everything stands, on a page of a size.
    /// </summary>
    /// <param name="page">How large the page is.</param>
    /// <param name="grid">The steps.</param>
    /// <returns>The places.</returns>
    let private laid page grid =
        let page = Rect(size = page)
        let count = grid |> Grid.steps |> List.length

        let line =
            match grid.Sort with
            | Hits
            | Pedal -> min 16 count
            | Strengths
            | Notes -> count

        let lines = (count + line - 1) / line

        let octaves =
            match page.Height >= 24.0 * key + 204.0 with
            | true -> 2
            | false -> 1

        let left, high =
            match grid.Sort with
            | Hits -> side, 44.0 * float lines
            | Pedal -> side, 40.0 * float lines
            | Strengths -> side, 96.0
            | Notes -> side + piano, key * 12.0 * float octaves

        let wide = 60.0 + 32.0 * float line |> max 384.0 |> min 620.0 |> min (page.Width - 20.0)
        let field = Rect(left, head, wide - side - left, high)

        let strip =
            match Grid.bars grid with
            | [ _ ] -> Rect(side, field.Bottom, wide - 2.0 * side, 0.0)
            | _ -> Rect(side, field.Bottom + 8.0, wide - 2.0 * side, 28.0)

        let pads = Rect(side, strip.Bottom + 8.0, wide - 2.0 * side, 30.0)

        let bottom =
            match Grid.shared grid with
            | true -> pads.Bottom + 38.0
            | false -> pads.Bottom

        { Whole = Size(wide, bottom + 16.0)
          Field = field
          Strip = strip
          Pads = pads
          Line = line
          Lines = lines
          Octaves = octaves }

    /// <summary>
    /// Where the steps open.
    /// </summary>
    /// <param name="ground">The page and the text.</param>
    /// <param name="grid">The steps.</param>
    /// <returns>The place.</returns>
    /// <example><code>grid |> Gridplate.beside ground</code></example>
    let beside ground grid =
        ground |> Slab.beside (laid ground.Page grid).Whole

    /// <summary>
    /// The place of a step.
    /// </summary>
    /// <param name="layout">Where everything stands.</param>
    /// <param name="step">The step, from nought.</param>
    /// <returns>The place.</returns>
    let private cell layout step =
        let wide, high = layout.Field.Width / float layout.Line, layout.Field.Height / float layout.Lines
        Rect(layout.Field.X + wide * float (step % layout.Line), layout.Field.Y + high * float (step / layout.Line), wide, high)

    /// <summary>
    /// The place of a bar in the row of bars.
    /// </summary>
    /// <param name="layout">Where everything stands.</param>
    /// <param name="count">How many bars there are.</param>
    /// <param name="bar">The bar, from nought.</param>
    /// <returns>The place.</returns>
    let private chip layout count bar =
        let wide = layout.Strip.Width / float count |> min 64.0
        Rect(layout.Strip.X + wide * float bar, layout.Strip.Y, wide, layout.Strip.Height)

    /// <summary>
    /// The pads under the steps.
    /// </summary>
    /// <param name="layout">Where everything stands.</param>
    /// <param name="grid">The steps.</param>
    /// <returns>What each does, where it is, and what stands on it.</returns>
    let private pads layout grid =
        let room = layout.Pads
        let on left wide = Rect(room.X + left, room.Y, wide, room.Height)

        let own =
            match grid.Sort with
            | Hits -> [ for count in 1 .. Grid.rolls -> Dabs(Dab.Brush count), on (room.Width - 42.0 * float (Grid.rolls - count + 1) + 4.0) 38.0, Worded(String.replicate count "•") ]
            | Notes ->
                [ Dabs(Dab.Octave -1), on (room.Width - 80.0) 38.0, Drawn Icon.Before
                  Dabs(Dab.Octave 1), on (room.Width - 38.0) 38.0, Drawn Icon.After ]
            | Strengths
            | Pedal -> []

        let choice =
            match Grid.shared grid with
            | true ->
                let half = room.Width / 2.0

                [ Dabs(Dab.Alone false), Rect(room.X, room.Bottom + 8.0, half - 2.0, 30.0), Worded "All that repeat"
                  Dabs(Dab.Alone true), Rect(room.X + half + 2.0, room.Bottom + 8.0, half - 2.0, 30.0), Worded "This one only" ]
            | false -> []

        [ Dabs Finer, on 0.0 72.0, Both(Icon.More, "Finer")
          Dabs Coarser, on 78.0 86.0, Both(Icon.Less, "Coarser")
          Returns, Rect(layout.Whole.Width - 46.0 - trailing, 12.0, 32.0, 30.0), Drawn Icon.Back ]
        @ own
        @ choice

    /// <summary>
    /// The step at a place, or the nearest one, and how far down in it the place is.
    /// </summary>
    /// <param name="place">The place on the page.</param>
    /// <param name="ground">The page and the text.</param>
    /// <param name="grid">The steps.</param>
    /// <returns>The step, from nought, and how far down, from nought to one.</returns>
    /// <example><code>grid |> Gridplate.nearest (Point(300.0, 200.0)) ground</code></example>
    let nearest place ground grid =
        let layout = laid ground.Page grid
        let on = Point.op_Subtraction (place, (beside ground grid).TopLeft)
        let across = (on.X - layout.Field.X) / layout.Field.Width |> held
        let down = (on.Y - layout.Field.Y) / layout.Field.Height |> held
        let line = down * float layout.Lines |> int |> min (layout.Lines - 1)
        let step = layout.Line * line + (across * float layout.Line |> int |> min (layout.Line - 1))
        step |> min (List.length (Grid.steps grid) - 1), down * float layout.Lines - float line

    /// <summary>
    /// The key at a height of a roll of notes.
    /// </summary>
    /// <param name="down">How far down, from nought to one.</param>
    /// <param name="ground">The page and the text.</param>
    /// <param name="grid">The steps.</param>
    /// <returns>The number of the key.</returns>
    /// <example><code>grid |> Gridplate.pitched 0.5 ground</code></example>
    let pitched down ground grid =
        let { Grid.Lowest = lowest } = grid
        let rows = 12 * (laid ground.Page grid).Octaves
        12 * (lowest + 1) + rows - 1 - (down * float rows |> int |> min (rows - 1))

    /// <summary>
    /// What stands under a finger.
    /// </summary>
    /// <param name="place">The place on the page.</param>
    /// <param name="ground">The page and the text.</param>
    /// <param name="grid">The steps.</param>
    /// <returns>What is touched there, or nothing. A touch of a step says what is written there, a strength by its height.</returns>
    /// <example><code>grid |> Gridplate.touched (Point(300.0, 200.0)) ground</code></example>
    let touched place ground grid =
        let layout = laid ground.Page grid
        let on = Point.op_Subtraction (place, (beside ground grid).TopLeft)
        let count = grid |> Grid.bars |> List.length

        pads layout grid
        |> List.tryPick (fun (reach, rect, _) ->
            match rect.Contains on with
            | true -> Some reach
            | false -> None)
        |> Option.orElseWith (fun () ->
            match layout.Field.Contains on, layout.Strip.Contains on with
            | true, _ ->
                let step, down = grid |> nearest place ground

                match grid.Sort with
                | Hits
                | Pedal -> Some(Dabs(Paint(step, grid |> Grid.touched step)))
                | Strengths -> Some(Dabs(Paint(step, int (round (100.0 * (1.0 - down))))))
                | Notes -> Some(Dabs(Dab.Key(step, grid |> pitched down ground)))
            | false, true -> [ 0 .. count - 1 ] |> List.tryFind (fun bar -> (chip layout count bar).Contains on) |> Option.map (Dab.Bar >> Dabs)
            | false, false -> None)

    /// <summary>
    /// The ground under the steps: every beat a little lighter or darker than the one before, and the step of the hand.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="layout">Where everything stands.</param>
    /// <param name="count">How many steps there are.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private grounded plate layout count drawing =
        let drawing = drawing :> DrawingContext
        let ink = Color.Parse plate.Slab.Tone.Ink

        for step in 0 .. count - 1 do
            let strength =
                match 4 * step / count % 2 with
                | 0 -> 0.09
                | _ -> 0.04

            drawing.DrawRectangle(brush strength ink, null, (cell layout step).Deflate(Thickness(horizontal = 1.0, vertical = 0.0)), 4.0, 4.0)

        let from = cell layout (int plate.Hand |> min (count - 1))
        let across = from.X + from.Width * (plate.Hand - floor plate.Hand)
        drawing.DrawRectangle(brush 0.10 plate.Slab.Colour, ImmutablePen(brush 0.75 plate.Slab.Colour, 1.4), Rect(across, from.Y, from.Width, from.Height).Deflate 0.7, 5.0, 5.0)

    /// <summary>
    /// The keys of a roll of notes, at its left and as shades behind it.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="layout">Where everything stands.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private keyed plate layout drawing =
        let drawing = drawing :> DrawingContext
        let field = layout.Field
        let ink = Color.Parse plate.Slab.Tone.Ink

        for number in 12 * (int plate.View + 1) .. 12 * (int plate.View + 2 + layout.Octaves) - 1 do
            let from = field.Bottom - key * (float number - 12.0 * (plate.View + 1.0) + 1.0)
            let black = List.contains (number % 12) [ 1; 3; 6; 8; 10 ]
            let ringing = plate.Ringing |> List.filter (fst >> (=) number) |> List.map (fun (_, age) -> exp (-2.6 * age)) |> List.fold max 0.0

            let body, long =
                match black with
                | true -> brush 0.95 (Color.FromRgb(36uy, 38uy, 45uy)), 0.66 * piano
                | false -> brush 0.92 (Color.FromRgb(240uy, 242uy, 247uy)), piano - 3.0

            drawing.DrawRectangle(body, ImmutablePen(brush 0.25 Colors.Black, 0.5), Rect(field.X - piano, from, long, key), 1.5, 1.5)
            drawing.DrawRectangle(brush (0.9 * ringing) plate.Slab.Colour, null, Rect(field.X - piano, from, long, key), 1.5, 1.5)
            drawing.DrawRectangle(brush (0.22 * ringing) plate.Slab.Colour, null, Rect(field.X, from, field.Width, key))

            match black, number % 12 with
            | true, _ -> drawing.DrawRectangle(brush 0.05 ink, null, Rect(field.X, from, field.Width, key))
            | false, 0 ->
                let words = number |> Notation.pitch plate.Slab.Notation |> lettered 10.0 FontWeight.SemiBold (brush 0.7 Colors.Black)
                drawing.DrawText(words, Point(field.X - 5.0 - words.Width, from + (key - words.Height) / 2.0))
                drawing.DrawRectangle(brush 0.25 ink, null, Rect(field.X, from + key - 0.4, field.Width, 0.8))
            | false, _ -> ()

    /// <summary>
    /// What one step says.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="layout">Where everything stands.</param>
    /// <param name="own">Whether it is written here, and does not repeat what stands before it in the bar.</param>
    /// <param name="index">Which step it is.</param>
    /// <param name="step">The step.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private said plate layout own index step drawing =
        let drawing = drawing :> DrawingContext
        let room = cell layout index
        let ink = Color.Parse plate.Slab.Tone.Ink
        let value = plate.Grid |> Grid.value step

        let strength =
            match own with
            | true -> 1.0
            | false -> 0.62

        match plate.Grid.Sort with
        | Hits ->
            let box = room.Deflate(Thickness(horizontal = 4.0, vertical = 7.0))

            match value with
            | 0 -> drawing.DrawEllipse(brush 0.3 ink, null, room.Center, 1.8, 1.8)
            | count ->
                let each = box.Width / float count

                for hit in 0 .. count - 1 do
                    let round = min 6.0 (each / 2.2)
                    drawing.DrawRectangle(brush strength plate.Slab.Colour, null, Rect(box.X + each * float hit + 0.8, box.Y, each - 1.6, box.Height), round, round)
        | Strengths ->
            let high = room.Height * float value / 100.0
            let bar = Rect(room.X + 2.5, room.Bottom - high, room.Width - 5.0, high)
            drawing.DrawRectangle(brush (strength * between 0.45 1.0 (float value / 100.0)) plate.Slab.Colour, null, bar, 3.5, 3.5)

            match value > 0 && room.Width > 20.0, high > 18.0 with
            | true, true ->
                let words = string value |> lettered 9.5 FontWeight.SemiBold (brush 1.0 (Color.Parse plate.Slab.Tone.Panel))
                drawing.DrawText(words, Point(room.Center.X - words.Width / 2.0, bar.Y + 3.0))
            | true, false ->
                let words = string value |> lettered 9.5 FontWeight.SemiBold (brush 0.8 ink)
                drawing.DrawText(words, Point(room.Center.X - words.Width / 2.0, bar.Y - 14.0))
            | false, _ -> ()
        | Pedal ->
            let lane = Rect(room.X, room.Center.Y - 6.0, room.Width, 12.0)

            match value with
            | 0 -> drawing.DrawRectangle(brush 0.25 ink, null, Rect(room.X + 3.0, room.Center.Y - 0.8, room.Width - 6.0, 1.6))
            | 1 ->
                drawing.DrawRectangle(brush (0.75 * strength) plate.Slab.Colour, null, Rect(lane.X + 6.0, lane.Y, lane.Width - 6.0, lane.Height))
                drawing.DrawRectangle(brush strength plate.Slab.Colour, null, Rect(lane.X + 2.0, lane.Y - 6.0, 6.0, lane.Height + 12.0), 3.0, 3.0)
            | _ -> drawing.DrawRectangle(brush (0.75 * strength) plate.Slab.Colour, null, lane)
        | Notes ->
            for down in Key.downs step.Word do
                let from = layout.Field.Bottom - key * (float down.Number - 12.0 * (plate.View + 1.0) + 1.0)
                let long = min (layout.Field.Right - room.X) (room.Width * float (down.Held + 1))
                drawing.DrawRectangle(brush strength plate.Slab.Colour, null, Rect(room.X + 1.0, from + 0.6, long - 2.0, key - 1.2), 2.6, 2.6)

                match down.Accented with
                | true -> drawing.DrawRectangle(brush 0.95 Colors.White, null, Rect(room.X + 2.6, from + 2.0, 2.4, key - 4.0), 1.0, 1.0)
                | false -> ()

                let name = down.Number |> Notation.pitch plate.Slab.Notation |> lettered 10.0 FontWeight.SemiBold (brush strength (Color.Parse plate.Slab.Tone.Panel))

                match name.Width + 8.0 <= long with
                | true -> drawing.DrawText(name, Point(room.X + 6.0, from + (key - name.Height) / 2.0))
                | false -> ()

                let beyond edge = drawing.DrawRectangle(brush strength plate.Slab.Colour, null, Rect(room.Center.X - 7.0, edge, 14.0, 3.0), 1.5, 1.5)

                match from < layout.Field.Y - 1.0, from > layout.Field.Bottom - 1.0 with
                | true, _ -> beyond (layout.Field.Y + 1.0)
                | false, true -> beyond (layout.Field.Bottom - 4.0)
                | false, false -> ()

    /// <summary>
    /// The bars of the text, each with a small picture of what it plays.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="layout">Where everything stands.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private striped plate layout drawing =
        let drawing = drawing :> DrawingContext
        let ink = Color.Parse plate.Slab.Tone.Ink
        let bars = Grid.bars plate.Grid
        let written = bars |> List.item plate.Grid.Bar |> List.map _.At |> Set.ofList

        for index, steps in List.indexed bars do
            let room = (chip layout (List.length bars) index).Deflate(Thickness(horizontal = 1.5, vertical = 0.0))

            let paint, dots =
                match index = plate.Grid.Bar, plate.Over = Some(Dabs(Dab.Bar index)), steps |> List.exists (fun step -> written |> Set.contains step.At) with
                | true, _, _ -> brush 0.9 plate.Slab.Colour, brush 1.0 (Color.Parse plate.Slab.Tone.Panel)
                | false, true, _ -> brush 0.24 ink, brush 0.9 plate.Slab.Colour
                | false, false, true -> brush 0.28 plate.Slab.Colour, brush 0.9 plate.Slab.Colour
                | false, false, false -> brush 0.10 ink, brush 0.8 plate.Slab.Colour

            drawing.DrawRectangle(paint, null, room, 6.0, 6.0)
            let wide = (room.Width - 8.0) / float (List.length steps)

            for at, step in List.indexed steps do
                let high =
                    match plate.Grid.Sort, plate.Grid |> Grid.value step with
                    | _, 0 -> 0.0
                    | Strengths, value -> 14.0 * float value / 100.0
                    | (Hits | Pedal | Notes), _ -> 9.0

                drawing.DrawRectangle(dots, null, Rect(room.X + 4.0 + wide * float at, room.Bottom - 5.0 - high, max 1.0 (wide - 0.8), high), 0.8, 0.8)

    /// <summary>
    /// Everything on the glass.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private printed plate drawing =
        let drawing = drawing :> DrawingContext
        let layout = laid plate.Slab.Ground.Page plate.Grid
        let ink, quiet = Page.paint plate.Slab.Tone.Ink, Page.paint plate.Slab.Tone.Quiet
        let dark = Color.Parse plate.Slab.Tone.Ink
        let steps = Grid.steps plate.Grid
        let firsts = steps |> List.indexed |> List.distinctBy (fun (_, step) -> step.At) |> List.map fst
        drawing.DrawText(plate.Grid.Title |> lettered 13.0 FontWeight.SemiBold ink, Point(side + leading, 14.0))
        let place = $"{Grid.shown plate.Grid} · {List.length steps} steps"
        drawing.DrawText(place |> lettered 11.0 FontWeight.Normal quiet, Point(side + leading, 33.0))
        let name = plate.Said |> lettered 21.0 FontWeight.SemiBold ink
        drawing.DrawText(name, Point(layout.Whole.Width - 58.0 - trailing - name.Width, 14.0))
        drawing |> grounded plate layout (List.length steps)

        match plate.Grid.Sort with
        | Notes ->
            use _ = drawing.PushClip(Rect(side, layout.Field.Y, layout.Whole.Width - 2.0 * side, layout.Field.Height))
            drawing |> keyed plate layout
            steps |> List.iteri (fun index step -> drawing |> said plate layout (List.contains index firsts) index step)
        | Hits
        | Strengths
        | Pedal -> steps |> List.iteri (fun index step -> drawing |> said plate layout (List.contains index firsts) index step)

        match layout.Strip.Height > 0.0 with
        | true -> drawing |> striped plate layout
        | false -> ()

        for reach, rect, label in pads layout plate.Grid do
            let pressed, able =
                match reach with
                | Dabs(Dab.Brush count) -> plate.Grid.Brush = count, true
                | Dabs(Dab.Alone only) -> plate.Grid.Alone = only, true
                | Dabs dab -> false, plate.Grid |> Grid.takes dab
                | Returns -> false, plate.Grid.Stands <> plate.Grid.First

            let paint, letters =
                match pressed, able, plate.Over = Some reach with
                | true, _, _ -> brush 0.85 plate.Slab.Colour, brush 1.0 (Color.Parse plate.Slab.Tone.Panel)
                | false, false, _ -> brush 0.06 dark, brush 0.35 dark
                | false, true, true -> brush 0.24 dark, brush 1.0 dark
                | false, true, false -> brush 0.12 dark, brush 1.0 dark

            drawing.DrawRectangle(paint, null, rect, 8.0, 8.0)
            drawing |> labelled 12.0 letters rect.Height rect.Center label

    /// <summary>
    /// Draws the steps over the script.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Gridplate.drawn plate</code></example>
    let drawn plate drawing =
        drawing |> Slab.drawn (printed plate) plate.Slab
