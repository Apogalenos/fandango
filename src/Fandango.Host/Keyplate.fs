namespace Fandango.Host

open Fandango.Scene
open Fandango.Host.Slab
open Avalonia
open Avalonia.Media
open Avalonia.Media.Immutable

/// <summary>
/// A keyboard at one moment, with all that its drawing needs.
/// </summary>
type Keyplate =
    {
        /// The glass it is on.
        Slab: Slab
        /// The keyboard.
        Key: Key
        /// What is said under its name, or an empty text.
        Said: string
        /// Where the lamp stands, counted in white keys from the lowest octave there is.
        Lamp: float
        /// The octave at the left end, on its way when it changes.
        View: float
        /// What the pointer is over.
        Over: Touch option
        /// Whether the pointer is over the border, from which the whole row opens.
        Edged: bool
        /// The keys that the part has struck, and how long ago, in beats.
        Ringing: (int * float) list
    }

module Keyplate =

    let private size = Size(384.0, 190.0)

    let private taller = Size(384.0, 230.0)

    let private side = 24.0

    let private wide = 24.0

    let keyboard = Rect(side, 56.0, 14.0 * wide, 88.0)

    let private rim = 12.0

    /// <summary>
    /// How large the plate is: in a text it has one more row of pads.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>The size.</returns>
    let private sized key =
        match key.Stave with
        | InText -> taller
        | InCell _ -> size

    /// <summary>
    /// The sign from which the whole row or the whole text opens.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>Its place.</returns>
    let private whole key =
        match key.Stave with
        | InText -> Rect(308.0, 188.0, 52.0, 30.0)
        | InCell _ -> Rect(308.0, 150.0, 52.0, 30.0)

    /// <summary>
    /// The pads under the keys, which are others in a cell of a tracker page than in a text.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>What each does, where it is, and what stands on it.</returns>
    let private pads key =
        match key.Stave with
        | InText ->
            [ Lower, Rect(24.0, 150.0, 34.0, 30.0), Drawn Icon.Before
              Higher, Rect(62.0, 150.0, 34.0, 30.0), Drawn Icon.After
              Accent, Rect(102.0, 150.0, 80.0, 30.0), Both(Icon.Accented, "Accent")
              Rest, Rect(186.0, 150.0, 64.0, 30.0), Both(Icon.Resting, "Rest")
              Shorter, Rect(254.0, 150.0, 30.0, 30.0), Drawn Icon.Less
              Longer, Rect(330.0, 150.0, 30.0, 30.0), Drawn Icon.More
              Chord, Rect(24.0, 188.0, 72.0, 30.0), Both(Icon.Stacked, "Chord")
              match key |> Key.takes Single with
              | true -> Single, Rect(102.0, 188.0, 148.0, 30.0), Both(Icon.Apart, "This one only")
              | false -> () ]
        | InCell _ ->
            [ Lower, Rect(24.0, 150.0, 40.0, 30.0), Drawn Icon.Before
              Higher, Rect(68.0, 150.0, 40.0, 30.0), Drawn Icon.After
              Clear, Rect(150.0, 150.0, 44.0, 30.0), Drawn Icon.Cross
              Rest, Rect(200.0, 150.0, 66.0, 30.0), Both(Icon.Ended, "Off") ]

    /// <summary>
    /// Whether a place of the page is on the border of a keyboard, or on the sign beside its pads, from which the whole row of a tracker page, or the whole text, opens.
    /// </summary>
    /// <param name="across">How far from the left of the page.</param>
    /// <param name="down">How far from its top.</param>
    /// <param name="ground">The page and the note.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>True there.</returns>
    /// <example><code>key |> Keyplate.edged 240.0 180.0 ground</code></example>
    let edged across down ground key =
        let box = ground |> Slab.beside (sized key)
        let on = Point(across - box.X, down - box.Y)
        let all = Rect(sized key)
        all.Contains on && not (all.Deflate(rim).Contains on) || (whole key).Contains on

    /// <summary>
    /// Where a keyboard opens.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <param name="ground">The page and the note.</param>
    /// <returns>The place.</returns>
    /// <example><code>{ Page = Size(600.0, 500.0); Number = Rect(200.0, 90.0, 20.0, 18.0) } |> Keyplate.beside key</code></example>
    let beside key ground = ground |> Slab.beside (sized key)

    /// <summary>
    /// What stands on an open keyboard at a place of the page.
    /// </summary>
    /// <param name="across">How far from the left of the page.</param>
    /// <param name="down">How far from its top.</param>
    /// <param name="ground">The page and the note.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>What is touched there, or nothing.</returns>
    /// <example><code>key |> Keyplate.touched 240.0 180.0 ground</code></example>
    let touched across down ground key =
        let corner = (beside key ground).TopLeft
        let on = Point(across - corner.X, down - corner.Y)

        pads key
        |> List.tryPick (fun (touch, rect, _) ->
            match rect.Contains on with
            | true -> Some touch
            | false -> None)
        |> Option.orElseWith (fun () -> key |> Key.under ((on.X - keyboard.X) / wide) ((on.Y - keyboard.Y) / keyboard.Height) |> Option.map Press)

    /// <summary>
    /// One key.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <param name="number">The number of the key.</param>
    /// <param name="black">Whether it is black.</param>
    /// <param name="middle">Its middle, from the left.</param>
    let private key plate drawing (number, black, middle) =
        let drawing = drawing :> DrawingContext
        let down = plate.Key.Stands |> Option.exists (fun down -> down.Number = number)
        let beneath = plate.Key |> Key.beneath |> List.contains number
        let over = plate.Over = Some(Press number)
        let ringing = plate.Ringing |> List.filter (fst >> (=) number) |> List.map (fun (_, age) -> exp (-2.6 * age)) |> List.fold max 0.0

        let sunk =
            match down with
            | true -> 1.5
            | false -> 0.0

        let half, high, round =
            match black with
            | true -> 0.3 * wide, Key.deep * keyboard.Height, 3.0
            | false -> 0.5 * wide - 0.75, keyboard.Height, 5.0

        let rect = RoundedRect(Rect(middle - half, keyboard.Y - 4.0 + sunk, 2.0 * half, high + 4.0), 0.0, 0.0, round, round)

        let upper, lower =
            match black with
            | true -> Color.FromArgb(245uy, 24uy, 25uy, 30uy), Color.FromArgb(245uy, 62uy, 64uy, 74uy)
            | false -> Color.FromArgb(205uy, 214uy, 218uy, 228uy), Color.FromArgb(235uy, 255uy, 255uy, 255uy)

        let body =
            ImmutableLinearGradientBrush(
                [ ImmutableGradientStop(0.0, upper); ImmutableGradientStop(0.82, lower); ImmutableGradientStop(1.0, upper) ],
                startPoint = RelativePoint(0.5, 0.0, RelativeUnit.Relative),
                endPoint = RelativePoint(0.5, 1.0, RelativeUnit.Relative)
            )

        drawing.DrawRectangle(body, ImmutablePen(brush 0.22 Colors.Black, 0.8), rect)

        let lit =
            match down, over with
            | true, _ -> 0.62 + 0.38 * ringing
            | false, _ when beneath -> 0.46 + 0.4 * ringing
            | false, true -> max 0.22 (0.8 * ringing)
            | false, false -> 0.8 * ringing

        let glow =
            ImmutableLinearGradientBrush(
                [ ImmutableGradientStop(0.0, Color.FromArgb(40uy, plate.Slab.Colour.R, plate.Slab.Colour.G, plate.Slab.Colour.B)); ImmutableGradientStop(0.75, plate.Slab.Colour) ],
                opacity = lit,
                startPoint = RelativePoint(0.5, 0.0, RelativeUnit.Relative),
                endPoint = RelativePoint(0.5, 1.0, RelativeUnit.Relative)
            )

        drawing.DrawRectangle(glow, null, rect)

        match number % 12, black with
        | 0, _ ->
            let words = number |> Notation.pitch plate.Slab.Notation |> lettered 9.5 FontWeight.Medium (brush 0.6 Colors.Black)
            drawing.DrawText(words, Point(middle - words.Width / 2.0, keyboard.Bottom - 15.0))
        | _, true -> drawing.DrawRectangle(brush 0.16 Colors.White, null, Rect(middle - half + 2.0, keyboard.Y, 1.2, high - 8.0), 0.6, 0.6)
        | _, false -> ()

    /// <summary>
    /// The lamp on the key that is down.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="across">Where it stands.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private lit plate across drawing =
        let drawing = drawing :> DrawingContext
        let felt = Slab.felt plate.Slab

        let down =
            match plate.Key.Stands |> Option.map (fun down -> List.contains (down.Number % 12) [ 1; 3; 6; 8; 10 ]) with
            | Some true -> keyboard.Y + 0.44 * keyboard.Height
            | Some false
            | None -> keyboard.Y + 0.72 * keyboard.Height

        for ring, strength in [ 4.0, 0.10; 2.6, 0.18; 1.7, 0.30 ] do
            let around = 4.6 * ring * (1.0 + 0.3 * felt)
            drawing.DrawEllipse(brush (strength * (0.6 + 0.4 * felt)) plate.Slab.Colour, null, Point(across, down), around, around)

        drawing.DrawEllipse(brush 0.25 Colors.Black, null, Point(across, down + 1.0), 5.4, 5.4)
        drawing.DrawEllipse(brush 1.0 Colors.White, null, Point(across, down), 4.6, 4.6)

    /// <summary>
    /// The keys in sight and the lamp, cut at the ends of the keyboard while it slides.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Keyplate.played plate</code></example>
    let played plate drawing =
        let drawing = drawing :> DrawingContext
        use _ = drawing.PushClip(RoundedRect(keyboard, 5.0))

        let keys =
            [ int (floor plate.View); int (floor plate.View) + 1 ]
            |> List.collect (fun octave ->
                { plate.Key with Lowest = octave }
                |> Key.sight
                |> List.map (fun (number, black, middle) -> number, black, keyboard.X + wide * (middle + 7.0 * (float octave - plate.View))))
            |> List.distinctBy (fun (number, _, _) -> number)

        keys |> List.filter (fun (_, black, _) -> not black) |> List.iter (key plate drawing)
        keys |> List.filter (fun (_, black, _) -> black) |> List.iter (key plate drawing)

        match plate.Key.Stands with
        | Some _ -> drawing |> lit plate (keyboard.X + wide * (plate.Lamp - 7.0 * plate.View))
        | None -> ()

    /// <summary>
    /// Everything on the glass, as it stands on an open plate at the corner of the page.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private printed plate drawing =
        let drawing = drawing :> DrawingContext
        let ink, quiet = Page.paint plate.Slab.Tone.Ink, Page.paint plate.Slab.Tone.Quiet
        let dark = Color.Parse plate.Slab.Tone.Ink
        drawing.DrawText(plate.Key.Title |> lettered 13.0 FontWeight.SemiBold ink, Point(side - 3.0 + leading, 14.0))
        drawing.DrawText(plate.Said |> lettered 11.0 FontWeight.Normal quiet, Point(side - 3.0 + leading, 32.0))
        let name = plate.Key |> Key.shown |> Notation.told plate.Slab.Notation |> lettered 23.0 FontWeight.SemiBold ink
        drawing.DrawText(name, Point(size.Width - side + 3.0 - trailing - name.Width, 11.0))

        drawing |> played plate

        for touch, rect, label in pads plate.Key do
            let pressed =
                match touch, plate.Key.Stands with
                | Accent, Some down -> down.Accented
                | Rest, None -> plate.Key.Silence = "." || plate.Key.Silence = "off"
                | Chord, _ -> plate.Key.Together
                | Single, _ -> plate.Key.Alone
                | _, _ -> false

            let paint, letters =
                match pressed, plate.Over = Some touch with
                | true, _ -> brush 0.85 plate.Slab.Colour, brush 1.0 (Color.Parse plate.Slab.Tone.Panel)
                | false, true -> brush 0.24 dark, brush 1.0 dark
                | false, false -> brush 0.12 dark, brush 1.0 dark

            drawing.DrawRectangle(paint, null, rect, 8.0, 8.0)
            drawing |> labelled 12.0 letters rect.Height rect.Center label

        let held =
            match plate.Key.Stands with
            | _ when not (plate.Key |> Key.takes Longer) -> ""
            | Some { Held = 0 }
            | None -> "Hold"
            | Some down -> $"Hold {down.Held}"

        let words = held |> lettered 12.0 FontWeight.Medium ink
        drawing.DrawText(words, Point(307.0 - words.Width / 2.0, 165.0 - words.Height / 2.0))

        let strength =
            match plate.Edged with
            | true -> 1.0
            | false -> 0.42

        let whole = whole plate.Key
        drawing.DrawRectangle(null, ImmutablePen(brush strength plate.Slab.Colour, 1.0 + strength), Rect(sized plate.Key).Deflate(5.0), 19.0, 19.0)
        drawing.DrawRectangle(brush (0.10 + 0.2 * strength) plate.Slab.Colour, null, whole, 8.0, 8.0)

        let blocks =
            match plate.Key.Stave with
            | InCell _ -> [ for row, tall in [ 0.0, 3.0; 7.0, 6.0; 17.0, 3.0 ] do for column in 0..2 -> 11.0 * float column, row, 8.0, tall ]
            | InText -> [ 0.0, 13.0, 9.0, 4.0; 7.0, 7.0, 9.0, 4.0; 14.0, 1.0, 16.0, 4.0; 21.0, 16.0, 9.0, 4.0 ]

        for across, down, wide, tall in blocks do
            drawing.DrawRectangle(brush (0.5 + 0.5 * strength) plate.Slab.Colour, null, Rect(whole.X + 11.0 + across, whole.Y + 5.0 + down, wide, tall), 1.5, 1.5)

    /// <summary>
    /// Draws a keyboard over the script. It comes out of its note and goes back into it.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Keyplate.drawn plate</code></example>
    let drawn plate drawing =
        drawing |> Slab.drawn (printed plate) plate.Slab
