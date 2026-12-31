namespace Fandango.Host

open Fandango.Scene
open Avalonia
open Avalonia.Media
open Avalonia.Media.Immutable
open Fandango.Host.Slab

/// <summary>
/// A fader at one moment, with all that its drawing needs.
/// </summary>
type Faceplate =
    {
        /// The glass it is on.
        Slab: Slab
        /// The fader.
        Fader: Fader
        /// What is said under its name, or an empty text.
        Said: string
        /// Where the thumb stands along the scale, from nought to one.
        Thumb: float
        /// Whether the thumb is held.
        Held: bool
        /// The bar the number shapes, if it belongs to a groove.
        Groove: Groove option
    }

module Faceplate =

    let size = Size(384.0, 116.0)

    let private side = 24.0

    let private groove = 68.0

    let private long = size.Width - 2.0 * side

    /// <summary>
    /// Where the plate of a fader opens.
    /// </summary>
    /// <param name="ground">The page and the number.</param>
    /// <returns>The place.</returns>
    /// <example><code>{ Page = Size(600.0, 500.0); Number = Rect(200.0, 90.0, 60.0, 18.0) } |> Faceplate.beside</code></example>
    let beside ground = ground |> Slab.beside size

    /// <summary>
    /// Where a number of groove opens, with its bar under it.
    /// </summary>
    /// <param name="ground">The page and the number in the script.</param>
    /// <returns>The place.</returns>
    /// <example><code>{ Page = Size(600.0, 500.0); Number = Rect(200.0, 90.0, 60.0, 18.0) } |> Faceplate.over</code></example>
    let over ground =
        ground |> Slab.beside (Size(size.Width, size.Height + 64.0))

    /// <summary>
    /// How far along the scale of an open plate a place is.
    /// </summary>
    /// <param name="across">The place, from the left of the page.</param>
    /// <param name="ground">The page and the number.</param>
    /// <returns>From nought to one, and further past the ends.</returns>
    /// <example><code>{ Page = Size(600.0, 500.0); Number = Rect(200.0, 90.0, 60.0, 18.0) } |> Faceplate.along 240.0</code></example>
    let along across ground =
        (across - (beside ground).Left - side) / long

    /// <summary>
    /// How far along its scale a fader is drawn by a finger. On tiles, it is the tile under the finger.
    /// </summary>
    /// <param name="across">The place, from the left of the page.</param>
    /// <param name="ground">The page and the number.</param>
    /// <param name="fader">The fader.</param>
    /// <returns>From nought to one, and further past the ends.</returns>
    /// <example><code>fader |> Faceplate.drawnTo 240.0 ground</code></example>
    let drawnTo across ground fader =
        let place = ground |> along across

        match fader.Gauge.Law with
        | Picked values ->
            let count = float (List.length values)
            floor (place * count) / max 1.0 (count - 1.0)
        | Bent _
        | Even _
        | Ratio _ -> place

    /// <summary>
    /// Where the decimal point of the number stands, or its last figure when it has none.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <returns>The place.</returns>
    let private dot plate =
        let written = plate.Fader.Written

        let place =
            match written.IndexOf '.' with
            | -1 -> String.length written - 1
            | found -> found

        let number = plate.Slab.Ground.Number
        Point(number.X + number.Width * (float place + 0.5) / float (Fader.length plate.Fader), number.Bottom - 0.28 * number.Height)

    /// <summary>
    /// Light that runs along the groove from its beginning to the thumb after a note is struck.
    /// </summary>
    /// <param name="reach">Where the thumb is.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <param name="age">How long ago the note was struck, in beats.</param>
    let private wave reach drawing age =
        let drawing = drawing :> DrawingContext
        let centre = side + age * (reach - side)
        let strength = 0.95 * (1.0 - age) ** 1.4
        let from, until = max side (centre - 34.0), min reach (centre + 12.0)

        let clear, bright = Color.FromArgb(0uy, 255uy, 255uy, 255uy), Color.FromArgb(byte (255.0 * strength), 255uy, 255uy, 255uy)

        let light =
            ImmutableLinearGradientBrush(
                [ ImmutableGradientStop(0.0, clear); ImmutableGradientStop(0.78, bright); ImmutableGradientStop(1.0, clear) ],
                startPoint = RelativePoint(0.0, 0.5, RelativeUnit.Relative),
                endPoint = RelativePoint(1.0, 0.5, RelativeUnit.Relative)
            )

        match until > from with
        | true -> drawing.DrawRectangle(light, null, Rect(from, groove - 3.0, until - from, 6.0), 3.0, 3.0)
        | false -> ()

    /// <summary>
    /// The values that can be picked, as a row of steps, each higher than the one before and lit up to the hand.
    /// </summary>
    /// <param name="values">The values.</param>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private tiled values plate drawing =
        let drawing = drawing :> DrawingContext
        let count = List.length values
        let wide = long / float count
        let dark = Color.Parse plate.Slab.Tone.Ink
        let chosen = plate.Thumb * float (count - 1)

        for index, value in List.indexed values do
            let near = held (1.0 - abs (float index - chosen))
            let high = between 8.0 34.0 (float (index + 1) / float count)
            let left = side + wide * float index
            let lit = held (chosen - float index + 1.0)
            drawing.DrawRectangle(brush 0.14 dark, null, Rect(left + 1.5, 88.0 - high, wide - 3.0, high), 3.5, 3.5)
            drawing.DrawRectangle(brush (lit * (0.35 + 0.65 * near)) plate.Slab.Colour, null, Rect(left + 1.5, 88.0 - high, wide - 3.0, high), 3.5, 3.5)

            let weight, paint =
                match near > 0.5 with
                | true -> FontWeight.Bold, brush 1.0 dark
                | false -> FontWeight.Normal, brush 0.6 dark

            let words = plate.Fader |> Fader.marked value |> lettered 11.0 weight paint
            drawing.DrawText(words, Point(left + (wide - words.Width) / 2.0, 92.0))

    /// <summary>
    /// The groove of a fader with its marks, filled up to the thumb.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private grooved plate drawing =
        let drawing = drawing :> DrawingContext
        let quiet, dark = Page.paint plate.Slab.Tone.Quiet, Color.Parse plate.Slab.Tone.Ink
        let reach = side + plate.Thumb * long
        drawing.DrawRectangle(brush 0.2 dark, null, Rect(side - 3.0, groove - 3.0, long + 6.0, 6.0), 3.0, 3.0)

        let filled =
            ImmutableLinearGradientBrush(
                [ ImmutableGradientStop(0.0, Color.FromArgb(70uy, plate.Slab.Colour.R, plate.Slab.Colour.G, plate.Slab.Colour.B)); ImmutableGradientStop(1.0, plate.Slab.Colour) ],
                startPoint = RelativePoint(0.0, 0.5, RelativeUnit.Relative),
                endPoint = RelativePoint(1.0, 0.5, RelativeUnit.Relative)
            )

        drawing.DrawRectangle(filled, null, Rect(side - 3.0, groove - 3.0, reach - side + 3.0, 6.0), 3.0, 3.0)
        plate.Slab.Struck |> List.iter (wave reach drawing)
        let first = side + long * (plate.Fader |> Fader.along (float plate.Fader.First))
        drawing.DrawRectangle(brush 0.75 dark, null, Rect(first - 1.0, groove - 9.0, 2.0, 4.0), 1.0, 1.0)

        for mark in plate.Fader.Gauge.Marks do
            let across = side + long * (plate.Fader |> Fader.along mark)
            drawing.DrawRectangle(brush 0.4 dark, null, Rect(across - 0.5, groove + 8.0, 1.0, 4.0))
            let words = plate.Fader |> Fader.marked mark |> lettered 10.0 FontWeight.Normal quiet
            drawing.DrawText(words, Point(across - words.Width / 2.0, groove + 15.0))

    let private bar = Rect(side, size.Height + 4.0, long, 44.0)

    /// <summary>
    /// The bar that a number of groove shapes: the hits where they fall, paler the less likely they are, soft ones low, and round each how far it may stray.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="shaped">The bar.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private barred plate shaped drawing =
        let drawing = drawing :> DrawingContext
        let ink = Color.Parse plate.Slab.Tone.Ink
        drawing.DrawRectangle(brush 0.06 ink, null, bar.Inflate(Thickness(horizontal = 6.0, vertical = 3.0)), 7.0, 7.0)

        for half in 0..8 do
            let across = bar.X + bar.Width * float half / 8.0

            let strength =
                match half % 2 with
                | 0 -> 0.32
                | _ -> 0.13

            drawing.DrawLine(ImmutablePen(brush strength ink, 1.0), Point(across, bar.Y), Point(across, bar.Bottom))

        for stroke in shaped.Strokes do
            let across = bar.X + bar.Width * stroke.Beat / 4.0
            let wide = bar.Width * stroke.Lasts / 4.0 |> min 14.0 |> max 3.0

            let high =
                match stroke.Ghost with
                | true -> 14.0
                | false -> 32.0

            let loose = bar.Width * shaped.Loose / 4.0

            match shaped.Loosened > 0.0 && loose > 0.0 with
            | true -> drawing.DrawRectangle(brush (0.16 + 0.3 * shaped.Loosened) plate.Slab.Colour, null, Rect(across - loose, bar.Bottom - high - 7.0, 2.0 * loose, high + 7.0), 1.0, 1.0)
            | false -> ()

            let box = Rect(across, bar.Bottom - high, max 2.0 (wide - 1.5), high)
            drawing.DrawRectangle(brush (0.08 + 0.92 * stroke.Likely) plate.Slab.Colour, ImmutablePen(brush 0.7 plate.Slab.Colour, 0.8), box, 2.5, 2.5)

    /// <summary>
    /// Everything on the glass but the thumb, as it stands on an open plate at the corner of the page.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private printed plate drawing =
        let drawing = drawing :> DrawingContext
        let ink, quiet = Page.paint plate.Slab.Tone.Ink, Page.paint plate.Slab.Tone.Quiet
        drawing.DrawText(plate.Fader.Title |> lettered 13.0 FontWeight.SemiBold ink, Point(side - 3.0 + leading, 15.0))
        drawing.DrawText(plate.Said |> lettered 11.0 FontWeight.Normal quiet, Point(side - 3.0 + leading, 33.0))
        let number = plate.Fader |> Fader.shown |> lettered 23.0 FontWeight.SemiBold ink
        drawing.DrawText(number, Point(size.Width - side + 3.0 - trailing - tacked plate.Slab - number.Width, 11.0))
        plate.Groove |> Option.iter (fun shaped -> drawing |> barred plate shaped)

        match plate.Fader.Gauge.Law with
        | Picked values -> drawing |> tiled values plate
        | Bent _
        | Even _
        | Ratio _ -> drawing |> grooved plate

    /// <summary>
    /// The thumb: the decimal point of the number, grown into a lamp.
    /// </summary>
    /// <param name="felt">How strongly a note of the part is felt, from nought to one.</param>
    /// <param name="grown">How far it has grown, from nought to one.</param>
    /// <param name="plate">The plate.</param>
    /// <param name="centre">Where it stands.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private lamp felt grown plate centre drawing =
        let drawing = drawing :> DrawingContext

        let wide =
            match plate.Held with
            | true -> between 1.5 12.0 grown
            | false -> between 1.5 10.0 grown

        for ring, strength in [ 3.2, 0.10; 2.3, 0.16; 1.6, 0.28 ] do
            let around = wide * ring * (1.0 + 0.25 * felt)
            drawing.DrawEllipse(brush (strength * grown * (0.55 + 0.45 * felt)) plate.Slab.Colour, null, centre, around, around)

        let body =
            ImmutableRadialGradientBrush(
                [ ImmutableGradientStop(0.0, Colors.White); ImmutableGradientStop(0.55, Color.FromRgb(236uy, 240uy, 248uy)); ImmutableGradientStop(1.0, Color.FromRgb(196uy, 204uy, 220uy)) ],
                center = RelativePoint(0.4, 0.32, RelativeUnit.Relative),
                gradientOrigin = RelativePoint(0.4, 0.32, RelativeUnit.Relative),
                radiusX = RelativeScalar(0.75, RelativeUnit.Relative),
                radiusY = RelativeScalar(0.75, RelativeUnit.Relative)
            )

        drawing.DrawEllipse(brush (0.28 * grown) Colors.Black, null, centre + Vector(0.0, 1.5), wide + 1.0, wide + 1.0)
        drawing.DrawEllipse(body, null, centre, wide, wide)
        drawing.DrawEllipse(plate.Slab.Colour |> brush 1.0, null, centre, 0.36 * wide, 0.36 * wide)

    /// <summary>
    /// Draws a fader over the script. It comes out of its number, whose decimal point becomes the thumb, and goes back into it.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Faceplate.drawn plate</code></example>
    let drawn plate drawing =
        let box = plate.Slab |> Slab.box

        drawing
        |> Slab.drawn (printed plate) plate.Slab

        let grown, felt = plate.Slab.Grown, Slab.felt plate.Slab
        let there = Point(box.X + (side + plate.Thumb * long) * box.Width / size.Width, box.Y + groove * box.Height / plate.Slab.Until.Height)
        let slid = held (1.25 * grown)
        let point = dot plate

        match plate.Fader.Gauge.Law with
        | Picked _ -> ()
        | Bent _
        | Even _
        | Ratio _ -> lamp felt slid plate (Point(between point.X there.X slid, between point.Y there.Y slid)) drawing
