namespace Fandango.Host

open Fandango.Scene
open Fandango.Host.Slab
open Avalonia
open Avalonia.Media
open Avalonia.Media.Immutable

/// <summary>
/// A curve over the script at one moment, with all that its drawing needs.
/// </summary>
type Curveplate =
    {
        /// The glass it is on.
        Slab: Slab
        /// The curve.
        Curve: Curve
        /// What is said under its name, or an empty text.
        Said: string
        /// Whether a point is held.
        Held: bool
    }

module Curveplate =

    let size = Size(384.0, 232.0)

    let private page = Rect(24.0, 56.0, 336.0, 142.0)

    /// <summary>
    /// Where a curve opens.
    /// </summary>
    /// <param name="ground">The page and the numbers in the script.</param>
    /// <returns>The place.</returns>
    /// <example><code>{ Page = Size(600.0, 500.0); Number = Rect(200.0, 90.0, 60.0, 18.0) } |> Curveplate.beside</code></example>
    let beside ground = ground |> Slab.beside size

    /// <summary>
    /// A place of the curve on the plate.
    /// </summary>
    /// <param name="across">How far from the left, from nought to one.</param>
    /// <param name="up">How far from the foot.</param>
    /// <returns>The point.</returns>
    let private on (across, up) =
        Point(page.X + across * page.Width, page.Bottom - up * page.Height)

    /// <summary>
    /// Where a finger is on the page of the curve.
    /// </summary>
    /// <param name="place">The place.</param>
    /// <param name="ground">The page and the numbers in the script.</param>
    /// <returns>How far from the left and from the foot, one being the whole page.</returns>
    /// <example><code>ground |> Curveplate.under (Point(300.0, 200.0))</code></example>
    let under place ground =
        let there = Point.op_Subtraction (place, (beside ground).TopLeft)
        (there.X - page.X) / page.Width, (page.Bottom - there.Y) / page.Height

    /// <summary>
    /// The point a finger takes hold of, and how far beside it the finger is.
    /// </summary>
    /// <param name="place">The place.</param>
    /// <param name="ground">The page and the numbers in the script.</param>
    /// <param name="curve">The curve.</param>
    /// <returns>The nearest point, and its distance across and up, which is nothing for a finger so far away that the point comes to it.</returns>
    /// <example><code>curve |> Curveplate.taken (Point(300.0, 200.0)) ground</code></example>
    let taken place ground curve =
        let across, up = ground |> under place
        let point = curve |> Curve.nearest (page.Width, page.Height) (across, up)
        let x, y = Curve.points curve |> List.item point

        match Point.Distance(on (x, y), on (across, up)) < 22.0 with
        | true -> point, (x - across, y - up)
        | false -> point, (0.0, 0.0)

    /// <summary>
    /// The lines and the words behind a curve.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private ruled plate drawing =
        let drawing = drawing :> DrawingContext
        let ink = Color.Parse plate.Slab.Tone.Ink
        let quiet = Page.paint plate.Slab.Tone.Quiet
        let thin strength = ImmutablePen(brush strength ink, 1.0)
        drawing.DrawRectangle(brush 0.05 ink, null, page.Inflate(Thickness 6.0), 8.0, 8.0)

        let upright across words =
            drawing.DrawLine(thin 0.14, on (across, 0.0), on (across, 1.0))
            let words = words |> lettered 9.5 FontWeight.Normal quiet
            drawing.DrawText(words, Point((on (across, 0.0)).X - words.Width / 2.0, page.Bottom + 9.0))

        match plate.Curve.Bend with
        | Loudness ->
            for up in [ 0.0; 0.5; 1.0 ] do
                drawing.DrawLine(thin 0.12, on (0.0, up), on (1.0, up))

            let edges = 0.0 :: (Curve.points plate.Curve |> List.map fst)

            for (from, until), words in List.zip (List.pairwise edges) [ "attack"; "decay"; "sustain"; "release" ] do
                let words = words |> lettered 9.5 FontWeight.Normal quiet
                drawing.DrawLine(thin 0.14, on (until, 0.0), on (until, 1.0))

                match (until - from) * page.Width > words.Width with
                | true -> drawing.DrawText(words, Point((on ((from + until) / 2.0, 0.0)).X - words.Width / 2.0, page.Bottom + 9.0))
                | false -> ()
        | Passing _ ->
            drawing.DrawLine(thin 0.2, on (0.0, 0.5), on (1.0, 0.5))

            for hertz, words in [ 20.0, "20"; 100.0, "100"; 1000.0, "1k"; 10000.0, "10k" ] do
                upright (log (hertz / 20.0) / log 1000.0) words
        | Movement _ ->
            let room = plate.Curve.Room

            for part in 0..4 do
                upright (float part / 4.0) $"{room * float part / 4.0}"

            for up in [ 0.0; 0.5; 1.0 ] do
                drawing.DrawLine(thin 0.12, on (0.0, up), on (1.0, up))

    /// <summary>
    /// Everything on the glass.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private printed plate drawing =
        let drawing = drawing :> DrawingContext
        let ink, quiet = Page.paint plate.Slab.Tone.Ink, Page.paint plate.Slab.Tone.Quiet
        let felt = Slab.felt plate.Slab
        drawing.DrawText(plate.Curve.Title |> lettered 13.0 FontWeight.SemiBold ink, Point(21.0 + leading, 14.0))
        drawing.DrawText(plate.Said |> lettered 11.0 FontWeight.Normal quiet, Point(21.0 + leading, 33.0))
        let name = plate.Curve |> Curve.shown |> lettered 17.0 FontWeight.SemiBold ink
        drawing.DrawText(name, Point(size.Width - 21.0 - trailing - name.Width, 13.0))
        drawing |> ruled plate

        let line = Curve.line plate.Curve
        let shape = PolylineGeometry(((0.0, 0.0) :: line @ [ fst (List.last line), 0.0 ]) |> List.map on, true)

        let clear = Color.FromArgb(0uy, plate.Slab.Colour.R, plate.Slab.Colour.G, plate.Slab.Colour.B)

        let fill =
            ImmutableLinearGradientBrush(
                gradientStops = [| ImmutableGradientStop(0.0, plate.Slab.Colour); ImmutableGradientStop(1.0, clear) |],
                opacity = 0.42 + 0.4 * felt,
                startPoint = RelativePoint(0.0, 0.0, RelativeUnit.Relative),
                endPoint = RelativePoint(0.0, 1.0, RelativeUnit.Relative)
            )

        drawing.DrawGeometry(fill, null, shape)
        drawing.DrawGeometry(null, ImmutablePen(brush = brush (0.25 + 0.4 * felt) plate.Slab.Colour, thickness = 8.0, lineJoin = PenLineJoin.Round, lineCap = PenLineCap.Round), PolylineGeometry(List.map on line, false))
        drawing.DrawGeometry(null, ImmutablePen(brush = brush 1.0 plate.Slab.Colour, thickness = 2.4, lineJoin = PenLineJoin.Round, lineCap = PenLineCap.Round), PolylineGeometry(List.map on line, false))

        for index, point in Curve.points plate.Curve |> List.indexed do
            let centre = on point

            let wide =
                match index = plate.Curve.Held, plate.Held with
                | true, true -> 10.0
                | true, false -> 8.5
                | false, _ -> 6.5

            drawing.DrawEllipse(brush 0.25 Colors.Black, null, centre + Vector(0.0, 1.2), wide + 0.8, wide + 0.8)
            drawing.DrawEllipse(brush 1.0 Colors.White, null, centre, wide, wide)

            match index = plate.Curve.Held with
            | true -> drawing.DrawEllipse(brush 1.0 plate.Slab.Colour, null, centre, 0.5 * wide, 0.5 * wide)
            | false -> ()

    /// <summary>
    /// Draws a curve over the script.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Curveplate.drawn plate</code></example>
    let drawn plate drawing =
        drawing |> Slab.drawn (printed plate) plate.Slab
