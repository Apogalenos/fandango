namespace Fandango.Host

open System
open Fandango.Scene
open Fandango.Host.Slab
open Avalonia
open Avalonia.Media
open Avalonia.Media.Immutable

/// <summary>
/// What a finger takes hold of on a ring.
/// </summary>
[<RequireQualifiedAccess>]
type Twist =
    | Spins of spin: Spin
    | Rim of step: float
    | Resets

/// <summary>
/// A ring over the script at one moment, with all that its drawing needs.
/// </summary>
type Ringplate =
    {
        /// The glass it is on.
        Slab: Slab
        /// The ring.
        Ring: Ring
        /// By how many steps it is turned now, on its way to where it is written.
        Turned: float
        /// What the finger is over, if anything.
        Over: Twist option
        /// Whether the rim is held.
        Held: bool
    }

module Ringplate =

    let size = Size(384.0, 236.0)

    let private middle = Point(116.0, 136.0)

    let private radius = 74.0

    let private rows = [ "hits", 86.0, Spin.Hits; "steps", 128.0, Spin.Steps; "turn", 170.0, Spin.Turn ]

    /// <summary>
    /// Where a ring opens.
    /// </summary>
    /// <param name="ground">The page and the words in the script.</param>
    /// <returns>The place.</returns>
    /// <example><code>{ Page = Size(600.0, 500.0); Number = Rect(200.0, 90.0, 60.0, 18.0) } |> Ringplate.beside</code></example>
    let beside ground = ground |> Slab.beside size

    let private pads =
        [ for _, top, spin in rows do
              Twist.Spins(spin -1), Rect(250.0, top, 34.0, 32.0), Drawn Icon.Less
              Twist.Spins(spin 1), Rect(328.0, top, 34.0, 32.0), Drawn Icon.More
          Twist.Resets, Rect(size.Width - 46.0 - trailing, 12.0, 32.0, 30.0), Drawn Icon.Back ]

    /// <summary>
    /// What a finger touches on the plate.
    /// </summary>
    /// <param name="place">The place.</param>
    /// <param name="ground">The page and the words in the script.</param>
    /// <param name="ring">The ring.</param>
    /// <returns>A pad, or the rim and which step of it, or nothing.</returns>
    /// <example><code>ring |> Ringplate.touched (Point(300.0, 200.0)) ground</code></example>
    let touched place ground ring =
        let { Ring.Count = count } = ring
        let on = Point.op_Subtraction (place, (beside ground).TopLeft)
        let across, down = on.X - middle.X, on.Y - middle.Y

        pads
        |> List.tryPick (fun (twist, rect, _) ->
            match rect.Contains on with
            | true -> Some twist
            | false -> None)
        |> Option.orElseWith (fun () ->
            match Math.Sqrt(across * across + down * down) with
            | away when away > 12.0 && away < radius + 22.0 -> Some(Twist.Rim(Math.Atan2(across, -down) / (2.0 * Math.PI) * float count))
            | _ -> None)

    /// <summary>
    /// Everything on the glass.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private printed plate drawing =
        let drawing = drawing :> DrawingContext
        let ink, quiet = Page.paint plate.Slab.Tone.Ink, Page.paint plate.Slab.Tone.Quiet
        let dark = Color.Parse plate.Slab.Tone.Ink
        let felt = Slab.felt plate.Slab
        let ring = plate.Ring
        drawing.DrawText(ring.Title |> lettered 13.0 FontWeight.SemiBold ink, Point(21.0 + leading, 14.0))
        drawing.DrawText("one bar, clockwise from the top" |> lettered 11.0 FontWeight.Normal quiet, Point(21.0 + leading, 33.0))

        let around away step =
            let angle = 2.0 * Math.PI * step / float ring.Count
            Point(middle.X + away * Math.Sin angle, middle.Y - away * Math.Cos angle)

        drawing.DrawEllipse(null, ImmutablePen(brush 0.12 dark, 16.0), middle, radius, radius)

        for beat in 0..3 do
            let there = around (radius - 17.0) (float beat * float ring.Count / 4.0)
            drawing.DrawEllipse(brush 0.5 dark, null, there, 1.6, 1.6)

        let struck = Ring.struck ring
        let slipping = plate.Turned - float ring.Turn
        let hits = struck |> List.indexed |> List.filter snd |> List.map (fun (step, _) -> around radius (float step + slipping))

        match hits with
        | _ :: _ :: _ :: _ -> drawing.DrawGeometry(brush (0.14 + 0.2 * felt) plate.Slab.Colour, ImmutablePen(brush 0.55 plate.Slab.Colour, 1.4), PolylineGeometry(hits @ [ List.head hits ], true))
        | [ one; other ] -> drawing.DrawLine(ImmutablePen(brush 0.55 plate.Slab.Colour, 1.4), one, other)
        | [ _ ]
        | [] -> ()

        for step in 0 .. ring.Count - 1 do
            drawing.DrawEllipse(brush 0.4 dark, null, around radius (float step), 2.0, 2.0)

        let wide = min 8.5 (0.42 * 2.0 * Math.PI * radius / float ring.Count)

        for index, there in List.indexed hits do
            drawing.DrawEllipse(brush (0.25 + 0.4 * felt) plate.Slab.Colour, null, there, 1.6 * wide, 1.6 * wide)
            drawing.DrawEllipse(brush 1.0 plate.Slab.Colour, null, there, wide, wide)

            match index = 0 && plate.Held with
            | true -> drawing.DrawEllipse(brush 0.9 Colors.White, null, there, 0.4 * wide, 0.4 * wide)
            | false -> ()

        let name = ring |> Ring.shown |> lettered 15.0 FontWeight.SemiBold ink
        drawing.DrawText(name, Point(middle.X - name.Width / 2.0, middle.Y - name.Height / 2.0))

        for (words, top, _), number in List.zip rows [ ring.Hits; ring.Count; ring.Turn ] do
            let words = words |> lettered 12.0 FontWeight.Medium quiet
            drawing.DrawText(words, Point(240.0 - words.Width, top + 16.0 - words.Height / 2.0))
            let number = string number |> lettered 16.0 FontWeight.SemiBold ink
            drawing.DrawText(number, Point(306.0 - number.Width / 2.0, top + 16.0 - number.Height / 2.0))

        for twist, rect, label in pads do
            let able =
                match twist with
                | Twist.Spins spin -> ring |> Ring.takes spin
                | Twist.Rim _
                | Twist.Resets -> true

            let strength =
                match able, plate.Over = Some twist with
                | true, true -> 0.22
                | true, false -> 0.10
                | false, _ -> 0.04

            drawing.DrawRectangle(brush strength dark, null, rect, 8.0, 8.0)

            let paint =
                match able with
                | true -> brush 1.0 dark
                | false -> brush 0.35 dark

            drawing |> Slab.labelled 12.0 paint rect.Height rect.Center label

    /// <summary>
    /// Draws a ring over the script.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Ringplate.drawn plate</code></example>
    let drawn plate drawing =
        drawing |> Slab.drawn (printed plate) plate.Slab
