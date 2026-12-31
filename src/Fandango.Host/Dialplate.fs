namespace Fandango.Host

open System
open Fandango.Scene
open Fandango.Host.Slab
open Avalonia
open Avalonia.Media
open Avalonia.Media.Immutable

/// <summary>
/// The dial of a tempo at one moment, with all that its drawing needs.
/// </summary>
type Dialplate =
    {
        /// The glass it is on.
        Slab: Slab
        /// The tempo.
        Fader: Fader
        /// Where its hand stands along the scale, from nought to one.
        Hand: float
        /// The time, in seconds.
        Now: float
    }

module Dialplate =

    let size = Size(330.0, 190.0)

    let private centre = Point(96.0, 118.0)

    let private round = 52.0

    let private pad = Point(242.0, 118.0)

    let private wide = 46.0

    let private sweep = 270.0

    /// <summary>
    /// Where the dial opens.
    /// </summary>
    /// <param name="ground">The page and the number.</param>
    /// <returns>The place.</returns>
    /// <example><code>{ Page = Size(600.0, 500.0); Number = Rect(200.0, 90.0, 60.0, 18.0) } |> Dialplate.beside</code></example>
    let beside ground = ground |> Slab.beside size

    /// <summary>
    /// Whether a place of the page is on the pad on which the beat is tapped.
    /// </summary>
    /// <param name="place">The place.</param>
    /// <param name="ground">The page and the number.</param>
    /// <returns>True on the pad.</returns>
    /// <example><code>ground |> Dialplate.tapping (Point(300.0, 200.0))</code></example>
    let tapping place ground =
        let box = beside ground
        let off = Point.op_Subtraction (place, box.TopLeft) |> fun on -> Point.op_Subtraction (on, pad)
        off.X * off.X + off.Y * off.Y <= wide * wide

    /// <summary>
    /// How far along the scale the hand of the dial points, when a finger draws it to a place.
    /// </summary>
    /// <param name="place">The place on the page.</param>
    /// <param name="ground">The page and the number.</param>
    /// <returns>From nought to one.</returns>
    /// <example><code>ground |> Dialplate.along (Point(300.0, 200.0))</code></example>
    let along place ground =
        let box = beside ground
        let off = Point.op_Subtraction (place, box.TopLeft) |> fun on -> Point.op_Subtraction (on, centre)
        let degrees = Math.Atan2(off.X, -off.Y) * 180.0 / Math.PI
        (degrees + sweep / 2.0) / sweep |> held

    /// <summary>
    /// A place on a circle around the middle of the dial.
    /// </summary>
    /// <param name="far">How far from the middle.</param>
    /// <param name="share">Where on the scale, from nought to one.</param>
    /// <returns>The place.</returns>
    let private on far share =
        let turn = (share * sweep - sweep / 2.0) * Math.PI / 180.0
        Point(centre.X + far * sin turn, centre.Y - far * cos turn)

    /// <summary>
    /// Everything on the glass.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private printed plate drawing =
        let drawing = drawing :> DrawingContext
        let ink, dark = Page.paint plate.Slab.Tone.Ink, Color.Parse plate.Slab.Tone.Ink
        let quiet = Page.paint plate.Slab.Tone.Quiet
        drawing.DrawText(plate.Fader.Title |> lettered 13.0 FontWeight.SemiBold ink, Point(21.0 + leading, 15.0))
        let number = plate.Fader |> Fader.shown |> lettered 23.0 FontWeight.SemiBold ink
        drawing.DrawText(number, Point(size.Width - 21.0 - trailing - tacked plate.Slab - number.Width, 11.0))

        for tick in 0..40 do
            let share = float tick / 40.0

            let long, strength =
                match tick % 8 with
                | 0 -> 8.0, 0.7
                | _ -> 4.0, 0.3

            let paint =
                match share <= plate.Hand with
                | true -> brush 1.0 plate.Slab.Colour
                | false -> brush strength dark

            drawing.DrawLine(ImmutablePen(brush = paint, thickness = 2.0, lineCap = PenLineCap.Round), on (round + 6.0) share, on (round + 6.0 + long) share)

        for mark in plate.Fader.Gauge.Marks do
            let words = plate.Fader |> Fader.marked mark |> lettered 9.5 FontWeight.Normal quiet
            let there = on (round + 23.0) (plate.Fader |> Fader.along mark)
            drawing.DrawText(words, Point(there.X - words.Width / 2.0, there.Y - words.Height / 2.0))

        let felt = Slab.felt plate.Slab
        drawing.DrawEllipse(brush (0.10 + 0.25 * felt) plate.Slab.Colour, null, centre, round + 2.0, round + 2.0)
        drawing.DrawEllipse(brush 0.16 dark, ImmutablePen(brush 0.35 Colors.White, 1.0), centre, round - 4.0, round - 4.0)
        drawing.DrawLine(ImmutablePen(brush = brush 1.0 plate.Slab.Colour, thickness = 5.0, lineCap = PenLineCap.Round), on 20.0 plate.Hand, on (round - 12.0) plate.Hand)

        let fresh =
            match plate.Fader.Taps with
            | last :: _ -> 1.0 - (plate.Now - last) / 0.5 |> held
            | [] -> 0.0

        drawing.DrawEllipse(null, ImmutablePen(brush (0.8 * fresh) plate.Slab.Colour, 3.0), pad, wide + 14.0 * (1.0 - fresh), wide + 14.0 * (1.0 - fresh))
        drawing.DrawEllipse(brush (0.14 + 0.5 * fresh) plate.Slab.Colour, ImmutablePen(brush 0.7 plate.Slab.Colour, 1.6), pad, wide, wide)
        let words = "Tap the beat" |> lettered 12.5 FontWeight.SemiBold ink
        drawing.DrawText(words, Point.op_Subtraction (pad, Point(words.Width / 2.0, words.Height / 2.0)))

    /// <summary>
    /// Draws the dial over the script.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Dialplate.drawn plate</code></example>
    let drawn plate drawing =
        drawing |> Slab.drawn (printed plate) plate.Slab
