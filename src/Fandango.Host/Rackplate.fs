namespace Fandango.Host

open System
open Fandango.Scene
open Fandango.Host.Slab
open Avalonia
open Avalonia.Media
open Avalonia.Media.Immutable

/// <summary>
/// What a finger takes hold of among the numbers of a sound.
/// </summary>
[<RequireQualifiedAccess>]
type Turn =
    | Dial of index: int
    | Leaf of index: int
    | Resets

/// <summary>
/// The numbers of a sound over the script at one moment, with all that their drawing needs.
/// </summary>
type Rackplate =
    {
        /// The glass they are on.
        Slab: Slab
        /// The numbers.
        Rack: Rack
        /// What is said beside them.
        Said: string
        /// Where the held one stands now along its scale, on its way to where it is written.
        Hand: float
        /// What the finger is over, if anything.
        Over: Turn option
        /// Whether the finger holds it.
        Held: bool
    }

module Rackplate =

    let private wide = 88.0

    let private high = 98.0

    let private head = 58.0

    let private side = 14.0

    let private radius = 24.0

    let private sweep = 270.0

    /// <summary>
    /// How many dials stand side by side, and how many lines of them, on a page.
    /// </summary>
    /// <param name="page">How large the page is.</param>
    /// <param name="rack">The numbers.</param>
    /// <returns>The columns and the lines. The dials that find no place stand on further leaves.</returns>
    let private spread page rack =
        let page = Rect(size = page)
        let count = List.length rack.Dials
        let most = int ((page.Width - 20.0 - 2.0 * side) / wide) |> max 1
        let lines = int ((page.Height - 14.0 - head) / high) |> max 1

        let even = [ 3..most ] |> List.tryFind (fun columns -> columns * min lines (columns / 3 + 1) >= count)
        let columns = even |> Option.defaultValue most |> max (min 3 most)
        columns, (count + columns - 1) / columns |> min lines

    /// <summary>
    /// How large the plate is.
    /// </summary>
    /// <param name="page">How large the page is.</param>
    /// <param name="rack">The numbers.</param>
    /// <returns>The size.</returns>
    let private sized page rack =
        let columns, lines = rack |> spread page
        Size(max 300.0 (float columns * wide + 2.0 * side), head + float lines * high + 10.0)

    /// <summary>
    /// Where the numbers of a sound open.
    /// </summary>
    /// <param name="ground">The page and the name in the script.</param>
    /// <param name="rack">The numbers.</param>
    /// <returns>The place.</returns>
    /// <example><code>rack |> Rackplate.beside ground</code></example>
    let beside ground rack =
        ground |> Slab.beside (sized ground.Page rack)

    /// <summary>
    /// The dials in sight, each with its place on the plate.
    /// </summary>
    /// <param name="page">How large the page is.</param>
    /// <param name="rack">The numbers.</param>
    /// <returns>The number of each dial and the square it stands in.</returns>
    let private seats page rack =
        let columns, lines = rack |> spread page
        let first = rack.Held / (columns * lines) * columns * lines
        let left = ((sized page rack).Width - float columns * wide) / 2.0

        [ for index in first .. min (List.length rack.Dials) (first + columns * lines) - 1 do
              let line, column = (index - first) / columns, (index - first) % columns
              index, Rect(left + float column * wide, head + float line * high, wide, high) ]

    /// <summary>
    /// The buttons of the plate.
    /// </summary>
    /// <param name="page">How large the page is.</param>
    /// <param name="rack">The numbers.</param>
    /// <returns>What each does, where it stands and what is drawn on it.</returns>
    let private pads page rack =
        let columns, lines = rack |> spread page
        let leaf = columns * lines
        let right = (sized page rack).Width - trailing
        let on left = Rect(left, 12.0, 32.0, 30.0)

        (Turn.Resets, on (right - 46.0), Drawn Icon.Back)
        :: match List.length rack.Dials > leaf with
           | true ->
               [ Turn.Leaf(max 0 (rack.Held - leaf)), on (right - 160.0), Drawn Icon.Before
                 Turn.Leaf(min (List.length rack.Dials - 1) (rack.Held + leaf)), on (right - 122.0), Drawn Icon.After ]
           | false -> []

    /// <summary>
    /// What stands under a finger.
    /// </summary>
    /// <param name="place">The place on the page.</param>
    /// <param name="ground">The page and the name in the script.</param>
    /// <param name="rack">The numbers.</param>
    /// <returns>A dial, a button, or nothing.</returns>
    /// <example><code>rack |> Rackplate.touched (Point(300.0, 200.0)) ground</code></example>
    let touched place ground rack =
        let on = Point.op_Subtraction (place, (beside ground rack).TopLeft)

        (pads ground.Page rack |> List.map (fun (turn, rect, _) -> turn, rect))
        @ (seats ground.Page rack |> List.map (fun (index, rect) -> Turn.Dial index, rect))
        |> List.tryPick (fun (turn, rect) ->
            match rect.Contains on with
            | true -> Some turn
            | false -> None)

    /// <summary>
    /// How far along its scale a dial is turned by a finger that is drawn over the page.
    /// </summary>
    /// <param name="across">How far it is drawn to the right.</param>
    /// <param name="up">How far up.</param>
    /// <param name="first">Where the dial stood when it was taken, from nought to one.</param>
    /// <returns>From nought to one.</returns>
    /// <example><code>0.5 |> Rackplate.turned (20.0, 0.0)</code></example>
    let turned (across, up) first = first + (across + up) / 150.0 |> held

    /// <summary>
    /// A place around the middle of a dial.
    /// </summary>
    /// <param name="x">How far the middle is from the left.</param>
    /// <param name="y">How far it is from the top.</param>
    /// <param name="far">How far the place is from the middle.</param>
    /// <param name="share">Where on the scale it is, from nought to one.</param>
    /// <returns>The place.</returns>
    let private on (x, y) far share =
        let angle = (share * sweep - sweep / 2.0) * Math.PI / 180.0
        Point(x + far * sin angle, y - far * cos angle)

    /// <summary>
    /// A part of the scale around a dial.
    /// </summary>
    /// <param name="middle">The middle of the dial.</param>
    /// <param name="far">How far from it.</param>
    /// <param name="from">Where the part begins, from nought to one.</param>
    /// <param name="until">Where it ends.</param>
    /// <returns>The arc.</returns>
    let private arc middle far from until =
        let steps = 48.0 * abs (until - from) |> ceil |> max 1.0
        PolylineGeometry([ for step in 0.0..steps -> on middle far (from + (until - from) * step / steps) ], false)

    /// <summary>
    /// Where the light around a dial begins: at nothing, for what goes to both sides of it.
    /// </summary>
    /// <param name="fader">The number.</param>
    /// <returns>From nought to one.</returns>
    let private rested fader =
        match fader.Gauge.Law with
        | Even(least, _) when least < 0.0 -> fader |> Fader.along 0.0
        | Bent _
        | Even _
        | Ratio _
        | Picked _ -> 0.0

    /// <summary>
    /// One dial: its scale with the light up to where it stands, the knob, what it says and what it is called.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="index">Which number it is.</param>
    /// <param name="left">Where its square begins, from the left.</param>
    /// <param name="top">Where it begins, from the top.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private dialled plate index (left, top) drawing =
        let drawing = drawing :> DrawingContext
        let name, fader = plate.Rack.Dials |> List.item index
        let dark = Color.Parse plate.Slab.Tone.Ink
        let own = index = plate.Rack.Held
        let x, y = left + wide / 2.0, top + 34.0
        let middle = Point(x, y)
        let colour = plate.Slab.Colour

        let share =
            match own with
            | true -> plate.Hand
            | false -> fader |> Fader.along fader.Stands

        let pen strength thick paint =
            ImmutablePen(brush = brush strength paint, thickness = thick, lineCap = PenLineCap.Round)

        match own, plate.Over = Some(Turn.Dial index) with
        | true, _ -> drawing.DrawRectangle(brush 0.13 colour, ImmutablePen(brush 0.5 colour, 1.2), Rect(left + 3.0, top, wide - 6.0, high - 5.0), 12.0, 12.0)
        | false, true -> drawing.DrawRectangle(brush 0.08 dark, null, Rect(left + 3.0, top, wide - 6.0, high - 5.0), 12.0, 12.0)
        | false, false -> ()

        let from = rested fader
        let felt = Slab.felt plate.Slab
        drawing.DrawGeometry(null, pen 0.16 4.0 dark, arc (x, y) (radius + 4.0) 0.0 1.0)
        drawing.DrawGeometry(null, pen (0.16 + 0.24 * felt) 9.0 colour, arc (x, y) (radius + 4.0) from share)
        drawing.DrawGeometry(null, pen 1.0 4.0 colour, arc (x, y) (radius + 4.0) from share)

        let first = fader |> Fader.along (float fader.First)
        drawing.DrawLine(pen 0.7 1.6 dark, on (x, y) (radius + 7.5) first, on (x, y) (radius + 10.0) first)

        let body =
            ImmutableLinearGradientBrush(
                [ ImmutableGradientStop(0.0, Color.FromRgb(92uy, 98uy, 112uy)); ImmutableGradientStop(1.0, Color.FromRgb(34uy, 37uy, 45uy)) ],
                startPoint = RelativePoint(0.3, 0.0, RelativeUnit.Relative),
                endPoint = RelativePoint(0.7, 1.0, RelativeUnit.Relative)
            )

        let size =
            match own && plate.Held with
            | true -> radius - 1.0
            | false -> radius - 3.0

        drawing.DrawEllipse(brush 0.22 Colors.Black, null, middle + Vector(0.0, 2.5), size + 1.0, size + 1.0)
        drawing.DrawEllipse(body, ImmutablePen(brush 0.35 Colors.White, 1.0), middle, size, size)
        drawing.DrawLine(pen 1.0 3.4 Colors.White, on (x, y) 7.0 share, on (x, y) (size - 4.0) share)

        let number = fader |> Fader.shown |> lettered 12.0 FontWeight.SemiBold (brush 1.0 dark)
        drawing.DrawText(number, Point(x - number.Width / 2.0, top + 61.0))
        let words = name |> lettered 10.5 FontWeight.Medium (Page.paint plate.Slab.Tone.Quiet)
        drawing.DrawText(words, Point(x - words.Width / 2.0, top + 76.0))

    /// <summary>
    /// Everything on the glass.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private printed plate drawing =
        let drawing = drawing :> DrawingContext
        let page = plate.Slab.Ground.Page
        let dark = Color.Parse plate.Slab.Tone.Ink
        drawing.DrawText(plate.Rack.Part |> lettered 15.0 FontWeight.SemiBold (brush 1.0 dark), Point(21.0 + leading, 11.0))
        drawing.DrawText(plate.Said |> lettered 10.5 FontWeight.Normal (Page.paint plate.Slab.Tone.Quiet), Point(21.0 + leading, 32.0))

        for index, seat in seats page plate.Rack do
            drawing |> dialled plate index (seat.X, seat.Y)

        for turn, rect, label in pads page plate.Rack do
            let strength =
                match plate.Over = Some turn with
                | true -> 0.22
                | false -> 0.10

            drawing.DrawRectangle(brush strength dark, null, rect, 8.0, 8.0)
            drawing |> Slab.labelled 12.0 (brush 1.0 dark) rect.Height rect.Center label

    /// <summary>
    /// Draws the numbers of a sound over the script.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Rackplate.drawn plate</code></example>
    let drawn plate drawing =
        drawing |> Slab.drawn (printed plate) plate.Slab
