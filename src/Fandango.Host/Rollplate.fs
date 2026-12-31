namespace Fandango.Host

open Fandango.Scene
open Fandango.Host.Slab
open Avalonia
open Avalonia.Media
open Avalonia.Media.Immutable

/// <summary>
/// What stands under a finger on an open tracker page.
/// </summary>
type Reach =
    | Does of Poke
    | Undoes

/// <summary>
/// An open tracker page at one moment, with all that its drawing needs.
/// </summary>
type Rollplate =
    {
        /// The glass it is on.
        Slab: Slab
        /// The page.
        Roll: Roll
        /// The row in the middle, on its way when it changes.
        Middle: float
        /// The channel at the left end, on its way when it changes.
        Slid: float
        /// Where the lamp of the keyboard stands, counted in white keys from the lowest octave there is.
        Lamp: float
        /// The octave at the left end of the keyboard, on its way when it changes.
        View: float
        /// The colour of each channel, and how strongly a note of it is felt.
        Lanes: (Color * float) list
        /// What the pointer is over.
        Over: Reach option
        /// The keys that the part has struck, and how long ago, in beats.
        Ringing: (int * float) list
    }

module Rollplate =

    /// <summary>
    /// Where everything stands on an open tracker page.
    /// </summary>
    type private Layout =
        {
            /// How large it is.
            Whole: Size
            /// How many channels are seen at once.
            Shown: int
            /// How wide a channel is.
            Wide: float
            /// Where the rows are.
            Rows: Rect
            /// Where the editor of the open column is.
            Strip: Rect
        }

    let private side = 18.0

    let private gutter = 26.0

    let private small = 26.0

    let private card = 120.0

    let private head = 70.0

    let private strip = 98.0

    let private undo = 48.0 + trailing

    let private signs = 134.0

    /// <summary>
    /// Where everything stands, on a page of a size.
    /// </summary>
    /// <param name="page">How large the page is.</param>
    /// <param name="roll">The tracker page.</param>
    /// <returns>The places.</returns>
    let private laid page roll =
        let page = Rect(size = page)
        let count = Roll.channels roll
        let wide = 2.0 * side + gutter + 100.0 * float count |> max 640.0 |> min (page.Width - 20.0)
        let room = wide - 2.0 * side - gutter
        let shown = int (room / 78.0) |> max 1 |> min count
        let rows = page.Height - 20.0 - head - strip - 28.0 |> max (card + 2.0 * small) |> min 380.0

        { Whole = Size(wide, head + rows + 12.0 + strip + 16.0)
          Shown = shown
          Wide = room / float shown
          Rows = Rect(side, head, wide - 2.0 * side, rows)
          Strip = Rect(side, head + rows + 12.0, wide - 2.0 * side, strip) }

    /// <summary>
    /// Where an open tracker page stands: in the middle of the page.
    /// </summary>
    /// <param name="page">How large the page is.</param>
    /// <param name="roll">The tracker page.</param>
    /// <returns>The place.</returns>
    /// <example><code>roll |> Rollplate.beside (Size(600.0, 600.0))</code></example>
    let beside page roll =
        let page, whole = Rect(size = page), (laid page roll).Whole
        Rect(Point((page.Width - whole.Width) / 2.0 |> max 0.0, (page.Height - whole.Height) / 2.0 |> max 0.0), whole)

    /// <summary>
    /// The channel at the left end, so that the open one is in sight.
    /// </summary>
    /// <param name="page">How large the page is.</param>
    /// <param name="roll">The tracker page.</param>
    /// <returns>The channel, from nought.</returns>
    /// <example><code>roll |> Rollplate.leftmost (Size(600.0, 600.0))</code></example>
    let leftmost page roll =
        let layout = laid page roll
        roll.Channel - (layout.Shown - 1) / 2 |> min (Roll.channels roll - layout.Shown) |> max 0

    let each = small

    /// <summary>
    /// The tiles of a choice, in as many lines as they need.
    /// </summary>
    /// <param name="least">How narrow a tile may be.</param>
    /// <param name="count">How many there are.</param>
    /// <param name="layout">Where everything stands.</param>
    /// <returns>Their places.</returns>
    let private tiles least count layout =
        let room = layout.Strip
        let across = int ((room.Width + 6.0) / (least + 6.0)) |> max 1 |> min (max 1 count)
        let down = (count + across - 1) / across |> max 1
        let wide = (room.Width + 6.0) / float across - 6.0 |> min 110.0
        let high = (room.Height + 6.0) / float down - 6.0
        let left = room.X + (room.Width - float across * (wide + 6.0) + 6.0) / 2.0
        [ for index in 0 .. count - 1 -> Rect(left + float (index % across) * (wide + 6.0), room.Y + float (index / across) * (high + 6.0), wide, high) ]

    /// <summary>
    /// The pads beside the keyboard.
    /// </summary>
    /// <param name="layout">Where everything stands.</param>
    /// <returns>What each does, where it is, and what stands on it.</returns>
    let private pads layout =
        let room = layout.Strip

        [ Poke.Octave -1, 0.0, 0.0, Drawn Icon.Before
          Poke.Octave 1, 1.0, 0.0, Drawn Icon.After
          Poke.Hit, 0.0, 1.0, Both(Icon.Struck, "Hit")
          Poke.Off, 1.0, 1.0, Both(Icon.Ended, "Off") ]
        |> List.map (fun (poke, across, down, label) -> poke, Rect(room.Right - signs + 14.0 + 62.0 * across, room.Y + 50.0 * down, 58.0, 45.0), label)

    /// <summary>
    /// Where the keyboard stands: as large as there is room for.
    /// </summary>
    /// <param name="layout">Where everything stands.</param>
    /// <returns>The place.</returns>
    let private piano layout =
        let room = layout.Strip
        Rect(room.X, room.Y, room.Width - signs, room.Height - 3.0)

    /// <summary>
    /// What stands under a finger.
    /// </summary>
    /// <param name="place">The place on the page.</param>
    /// <param name="page">How large the page is.</param>
    /// <param name="roll">The tracker page.</param>
    /// <returns>What is touched there, or nothing.</returns>
    /// <example><code>roll |> Rollplate.touched (Point(300.0, 200.0)) (Size(600.0, 600.0))</code></example>
    let touched place page roll =
        let layout = laid page roll
        let box = roll |> beside page
        let on = Point.op_Subtraction (place, box.TopLeft)
        let rows = layout.Rows
        let strip = layout.Strip

        let channel = int (floor ((on.X - rows.X - gutter) / layout.Wide)) + leftmost page roll
        let known = on.X >= rows.X + gutter && on.X < rows.Right && channel < Roll.channels roll
        let top = rows.Center.Y - card / 2.0

        let row =
            match on.Y < top, on.Y >= top + card with
            | true, _ -> roll.Row - int (ceil ((top - on.Y) / small))
            | false, true -> roll.Row + 1 + int (floor ((on.Y - top - card) / small))
            | false, false -> roll.Row

        let reached =
            match rows.Contains on, row = roll.Row, known with
            | false, _, _ -> None
            | true, true, true ->
                let along = on.X - rows.X - gutter - layout.Wide * float (channel - leftmost page roll)

                match on.Y - top, along > layout.Wide - 38.0, Roll.blank (roll |> Roll.word row channel Slot.Pitch) with
                | down, true, false when down < 43.5 -> Some(Does(Poke.Remove channel))
                | down, true, true when down < 43.5 && roll |> Roll.back channel -> Some(Does(Poke.Bring channel))
                | down, _, _ when down < 43.5 -> Some(Does(Poke.Go(row, channel, Slot.Pitch)))
                | down, _, _ when down < 69.5 -> Some(Does(Poke.Go(row, channel, Slot.Voice)))
                | down, _, _ when down < 93.5 -> Some(Does(Poke.Go(row, channel, Slot.Volume)))
                | _, _, _ -> Some(Does(Poke.Go(row, channel, Slot.Effect)))
            | true, false, _ when row >= 0 && row < Roll.rows roll ->
                match known with
                | true -> Some(Does(Poke.Go(row, channel, roll.Column)))
                | false -> Some(Does(Poke.Go(row, roll.Channel, roll.Column)))
            | true, _, _ -> None

        let among least offered poke =
            tiles least (List.length offered) layout
            |> List.zip offered
            |> List.tryPick (fun (word, rect) ->
                match rect.Contains on with
                | true -> Some(Does(poke word))
                | false -> None)

        let chosen =
            match strip.Contains on, roll.Column with
            | false, _ -> None
            | true, Slot.Pitch ->
                let piano = piano layout

                pads layout
                |> List.tryPick (fun (poke, rect, _) ->
                    match rect.Contains on with
                    | true -> Some(Does poke)
                    | false -> None)
                |> Option.orElseWith (fun () ->
                    Roll.key roll
                    |> Key.under ((on.X - piano.X) / piano.Width * 7.0 * float Key.octaves) ((on.Y - piano.Y) / piano.Height)
                    |> Option.map (Poke.Press >> Does))
            | true, Slot.Voice -> among 52.0 roll.Voices Poke.Voice
            | true, Slot.Volume -> Some(Does(Poke.Volume(int (round (float Roll.full * held ((on.X - strip.X - 4.0) / (strip.Width - 8.0)))))))
            | true, Slot.Effect -> among 74.0 (Roll.effects roll) Poke.Effect

        match on.Y >= 8.0 && on.Y < 44.0, on.X - layout.Whole.Width with
        | true, off when off >= -undo && off < 38.0 - undo -> Some Undoes
        | _, _ -> reached |> Option.orElse chosen

    /// <summary>
    /// Whether a place is over the rows, which a finger can push up and down.
    /// </summary>
    /// <param name="place">The place on the page.</param>
    /// <param name="page">How large the page is.</param>
    /// <param name="roll">The tracker page.</param>
    /// <returns>True over the rows.</returns>
    /// <example><code>roll |> Rollplate.pushed (Point(300.0, 200.0)) (Size(600.0, 600.0))</code></example>
    let pushed place page roll =
        (laid page roll).Rows.Contains(Point.op_Subtraction (place, (roll |> beside page).TopLeft))

    /// <summary>
    /// Words in the middle of a place.
    /// </summary>
    /// <param name="points">How large they are.</param>
    /// <param name="weight">How heavy they are.</param>
    /// <param name="paint">What they are drawn with.</param>
    /// <param name="middle">The middle.</param>
    /// <param name="words">The words.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private middled points weight paint middle words drawing =
        let drawing = drawing :> DrawingContext
        let words = words |> lettered points weight paint
        drawing.DrawText(words, Point.op_Subtraction (middle, Point(words.Width / 2.0, words.Height / 2.0)))

    /// <summary>
    /// The shape of an effect: steps, a wave, a slide, or a short line where there is none.
    /// </summary>
    /// <param name="paint">What it is drawn with.</param>
    /// <param name="across">Where it stands, from the left.</param>
    /// <param name="from">Where it stands, from the top.</param>
    /// <param name="wide">How wide it is.</param>
    /// <param name="high">How high it is.</param>
    /// <param name="words">The effect.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private curved paint across from wide high words drawing =
        let drawing = drawing :> DrawingContext
        let words = string words

        let points =
            match words.Split(' ')[0] with
            | "arp" -> [ 0.0, 0.9; 0.2, 0.9; 0.2, 0.5; 0.4, 0.5; 0.4, 0.1; 0.6, 0.1; 0.6, 0.9; 0.8, 0.9; 0.8, 0.5; 1.0, 0.5 ]
            | "vib" -> [ for step in 0..28 -> float step / 28.0, 0.5 - 0.42 * sin (float step / 28.0 * 6.0 * System.Math.PI) ]
            | "por" -> [ 0.0, 0.9; 0.25, 0.9; 0.75, 0.1; 1.0, 0.1 ]
            | _ -> [ 0.36, 0.5; 0.64, 0.5 ]

        let pen = ImmutablePen(brush = paint, thickness = 1.8, lineCap = PenLineCap.Round)

        points
        |> List.map (fun (along, down) -> Point(across + along * wide, from + down * high))
        |> List.pairwise
        |> List.iter (fun (start, until) -> drawing.DrawLine(pen, start, until))

    /// <summary>
    /// One cell as it is seen above and below the open row: a block for a note, wider the louder it is, a dot for a hit, a bar for an end, and a tail for as long as the note sounds.
    /// </summary>
    /// <param name="plate">The page.</param>
    /// <param name="strength">How strongly it is seen.</param>
    /// <param name="across">Where it stands, from the left.</param>
    /// <param name="from">Where it stands, from the top.</param>
    /// <param name="wide">How wide it is.</param>
    /// <param name="high">How high it is.</param>
    /// <param name="row">The row.</param>
    /// <param name="channel">The channel.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private flowing plate strength across from wide high row channel drawing =
        let drawing = drawing :> DrawingContext
        let room = Rect(across, from, wide, high)
        let colour = plate.Lanes |> List.item channel |> fst
        let sign = plate.Roll |> Roll.word row channel Slot.Pitch
        let loud = float (plate.Roll |> Roll.loudness row channel) / float Roll.full
        let middle = room.Center

        match plate.Roll |> Roll.rings row channel, Key.numbered sign with
        | false, _ -> ()
        | true, note ->
            let starts =
                match note with
                | Some _ -> middle.Y
                | None -> room.Y

            drawing.DrawRectangle(brush (0.32 * strength) colour, null, Rect(middle.X - 4.0, starts, 8.0, room.Bottom - starts))

        match sign, Key.numbered sign with
        | _, Some _ ->
            let broad = between 30.0 (room.Width - 12.0) loud
            drawing.DrawRectangle(brush (strength * between 0.5 0.95 loud) colour, null, Rect(middle.X - broad / 2.0, middle.Y - 10.5, broad, 21.0), 10.5, 10.5)
            drawing |> middled 13.0 FontWeight.SemiBold (brush strength (Color.Parse plate.Slab.Tone.Panel)) middle (sign |> Roll.plain |> Notation.told plate.Slab.Notation)
        | "hit", _ ->
            let round = between 3.0 8.0 loud
            drawing.DrawEllipse(brush (strength * between 0.6 0.95 loud) colour, null, middle, round, round)
        | ("off" | "cut"), _ -> drawing.DrawRectangle(brush (0.8 * strength) colour, null, Rect(middle.X - 14.0, middle.Y - 1.5, 28.0, 3.0), 1.5, 1.5)
        | _, None -> ()

    /// <summary>
    /// One cell of the open row: its note, its voice, its volume and its effect, one under the other.
    /// </summary>
    /// <param name="plate">The page.</param>
    /// <param name="strength">How strongly it is seen.</param>
    /// <param name="across">Where it stands, from the left.</param>
    /// <param name="from">Where it stands, from the top.</param>
    /// <param name="wide">How wide it is.</param>
    /// <param name="high">How high it is.</param>
    /// <param name="row">The row.</param>
    /// <param name="channel">The channel.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private carded plate strength across from wide high row channel drawing =
        let drawing = drawing :> DrawingContext
        let room = Rect(across, from, wide, high)
        let colour, felt = plate.Lanes |> List.item channel
        let ink = Color.Parse plate.Slab.Tone.Ink
        let word column = plate.Roll |> Roll.word row channel column
        let sign = word Slot.Pitch
        let chosen = plate.Roll.Channel = channel
        use _ = drawing.PushOpacity strength
        use _ = drawing.PushClip(RoundedRect(room, 12.0))

        let edge =
            match chosen with
            | true -> 1.0
            | false -> 0.3

        drawing.DrawRectangle(brush 0.62 (Color.Parse plate.Slab.Tone.Panel), null, room, 12.0, 12.0)
        drawing.DrawRectangle(brush (0.06 + 0.3 * felt) colour, null, room, 12.0, 12.0)

        let rooms =
            [ Slot.Pitch, 3.0, 40.0; Slot.Voice, 44.0, 25.0; Slot.Volume, 70.0, 23.0; Slot.Effect, 94.0, 23.0 ]
            |> List.map (fun (column, down, tall) -> column, Rect(room.X + 3.0, room.Y + down * room.Height / card, room.Width - 6.0, tall * room.Height / card))

        for column, there in rooms do
            let over = plate.Over = Some(Does(Poke.Go(row, channel, column)))

            match chosen && plate.Roll.Column = column, over with
            | true, _ -> drawing.DrawRectangle(brush 0.26 colour, null, there, 8.0, 8.0)
            | false, true -> drawing.DrawRectangle(brush 0.12 ink, null, there, 8.0, 8.0)
            | false, false -> ()

            match column with
            | Slot.Pitch ->
                let middle = Point(there.X + (there.Width - 22.0) / 2.0 + 2.0, there.Center.Y)

                match sign, Key.numbered sign with
                | _, Some _ -> drawing |> middled 21.0 FontWeight.SemiBold (brush 1.0 colour) middle (sign |> Roll.plain |> Notation.told plate.Slab.Notation)
                | "hit", _ -> drawing.DrawEllipse(brush 1.0 colour, null, middle, 10.0 + 2.0 * felt, 10.0 + 2.0 * felt)
                | ("off" | "cut"), _ -> drawing.DrawRectangle(brush 1.0 colour, null, Rect(middle.X - 15.0, middle.Y - 2.0, 30.0, 4.0), 2.0, 2.0)
                | _, None -> drawing.DrawEllipse(brush 0.4 ink, null, middle, 2.0, 2.0)

                let mark = Point(there.Right - 14.0, there.Y + 15.0)

                match Roll.blank sign, plate.Roll |> Roll.back channel with
                | false, _ ->
                    let strong =
                        match plate.Over = Some(Does(Poke.Remove channel)) with
                        | true -> 1.0
                        | false -> 0.55

                    drawing.DrawEllipse(brush strong colour, null, mark, 11.5, 11.5)
                    drawing |> Icon.drawn 15.0 (brush 1.0 (Color.Parse plate.Slab.Tone.Panel)) mark Icon.Cross
                | true, true ->
                    drawing.DrawEllipse(brush 0.16 ink, null, mark, 11.5, 11.5)
                    drawing |> Icon.drawn 15.0 (brush 0.95 ink) mark Icon.Back
                | true, false -> ()
            | Slot.Voice ->
                let own = not (Roll.blank (word Slot.Voice))
                let name = plate.Roll |> Roll.voice row channel |> Option.defaultValue "–"
                let broad = min (there.Width - 8.0) 46.0
                let pill = Rect(there.Center.X - broad / 2.0, there.Y + 2.0, broad, there.Height - 4.0)

                let line, letters =
                    match own with
                    | true -> brush 0.9 colour, brush 1.0 colour
                    | false -> brush 0.25 ink, brush 0.65 ink

                drawing.DrawRectangle(null, ImmutablePen(line, 1.0), pill, 7.0, 7.0)
                drawing |> middled 12.0 FontWeight.Medium letters pill.Center name
            | Slot.Volume ->
                let track = Rect(there.X + 9.0, there.Center.Y - 3.0, there.Width - 18.0, 6.0)
                let share = float (plate.Roll |> Roll.loudness row channel) / float Roll.full
                drawing.DrawRectangle(brush 0.16 ink, null, track, 3.0, 3.0)

                match sign = "hit" || Option.isSome (Key.numbered sign), share > 0.0 with
                | true, true -> drawing.DrawRectangle(brush 1.0 colour, null, track.WithWidth(track.Width * share |> max 6.0), 3.0, 3.0)
                | true, false
                | false, _ -> ()
            | Slot.Effect ->
                let effect = word Slot.Effect

                let paint =
                    match Roll.blank effect with
                    | true -> brush 0.3 ink
                    | false -> brush 1.0 colour

                drawing |> curved paint (there.Center.X - 21.0) (there.Y + 3.0) 42.0 (there.Height - 7.0) effect

        drawing.DrawRectangle(null, ImmutablePen(brush edge colour, 1.6), room.Deflate(0.8), 11.5, 11.5)

    /// <summary>
    /// The rows of the page, the open one large in the middle.
    /// </summary>
    /// <param name="plate">The page.</param>
    /// <param name="layout">Where everything stands.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private rolled plate layout drawing =
        let drawing = drawing :> DrawingContext
        let area = layout.Rows
        let ink = Color.Parse plate.Slab.Tone.Ink
        let first = int (floor plate.Middle)
        let along = plate.Middle - float first
        let tall row = small + (card - small) * held (1.0 - abs (float row - plate.Middle))
        let top = area.Center.Y - card / 2.0 - along * small

        let above =
            first - 1
            |> List.unfold (fun row ->
                let from = top - small * float (first - row)

                match from + small > area.Y && row >= 0 with
                | true -> Some((row, from), row - 1)
                | false -> None)

        let below =
            (first, top)
            |> List.unfold (fun (row, from) ->
                match from < area.Bottom && row < Roll.rows plate.Roll with
                | true -> Some((row, from), (row + 1, from + tall row))
                | false -> None)

        let across channel = area.X + gutter + layout.Wide * (float channel - plate.Slid)
        let lanes = [ 0 .. Roll.channels plate.Roll - 1 ] |> List.filter (fun channel -> across channel + layout.Wide > area.X + gutter && across channel < area.Right)

        use _ = drawing.PushClip(Rect(area.X, area.Y - 20.0, area.Width, area.Height + 20.0))

        for channel in lanes do
            let colour, felt = plate.Lanes |> List.item channel
            let name = plate.Roll.Parts |> List.item channel
            let face = Typeface(FontFamily.Default, FontStyle.Normal, FontWeight.SemiBold)
            let paint = brush (0.8 + 0.2 * felt) colour
            let culture = System.Globalization.CultureInfo.InvariantCulture
            let words = FormattedText(name, culture, FlowDirection.LeftToRight, face, 11.5, paint, MaxTextWidth = layout.Wide - 8.0, MaxLineCount = 1, Trimming = TextTrimming.CharacterEllipsis)
            drawing.DrawText(words, Point(across channel + (layout.Wide - words.Width) / 2.0, area.Y - 19.0))

        use _ = drawing.PushClip area

        for row, from in above @ below do
            let high = tall row
            let open' = held (1.0 - abs (float row - plate.Middle))
            let far = abs (from + high / 2.0 - area.Center.Y) / (area.Height / 2.0) |> held
            let strength = 1.0 - 0.75 * far * far

            let number =
                match row = plate.Roll.Row with
                | true -> brush 1.0 ink
                | false -> brush (0.5 * strength) ink

            drawing |> middled 10.0 FontWeight.Medium number (Point(area.X + gutter / 2.0 - 2.0, from + high / 2.0)) (string (row + 1))

            match row % 4 = 0 && open' < 0.5 with
            | true -> drawing.DrawRectangle(brush (0.06 * strength) ink, null, Rect(area.X + gutter, from, area.Width - gutter, high))
            | false -> ()

            for channel in lanes do
                match open' < 1.0 with
                | true -> drawing |> flowing plate (strength * (1.0 - open')) (across channel) from layout.Wide high row channel
                | false -> ()

                match open' > 0.0 with
                | true -> drawing |> carded plate open' (across channel + 3.0) (from + 2.0) (layout.Wide - 6.0) (high - 4.0) row channel
                | false -> ()

    /// <summary>
    /// One tile of a choice.
    /// </summary>
    /// <param name="plate">The page.</param>
    /// <param name="chosen">Whether it is what the cell says.</param>
    /// <param name="over">Whether the pointer is over it.</param>
    /// <param name="room">Where it stands.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <returns>What is to be drawn on it with.</returns>
    let private tiled plate chosen over room drawing =
        let drawing = drawing :> DrawingContext
        let ink = Color.Parse plate.Slab.Tone.Ink

        let paint, letters =
            match chosen, over with
            | true, _ -> brush 0.88 plate.Slab.Colour, brush 1.0 (Color.Parse plate.Slab.Tone.Panel)
            | false, true -> brush 0.22 ink, brush 1.0 ink
            | false, false -> brush 0.10 ink, brush 1.0 ink

        drawing.DrawRectangle(paint, null, room, 10.0, 10.0)
        letters

    /// <summary>
    /// The editor of the open column.
    /// </summary>
    /// <param name="plate">The page.</param>
    /// <param name="layout">Where everything stands.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private chosen plate layout drawing =
        let drawing = drawing :> DrawingContext
        let roll, room = plate.Roll, layout.Strip
        let own = roll |> Roll.word roll.Row roll.Channel roll.Column
        let ink = Color.Parse plate.Slab.Tone.Ink
        let over poke = plate.Over = Some(Does poke)

        match roll.Column with
        | Slot.Pitch ->
            for poke, rect, label in pads layout do
                let down = poke = Poke.Hit && own = "hit" || poke = Poke.Off && own = "off"
                let letters = drawing |> tiled plate down (over poke) rect
                drawing |> labelled 13.0 letters rect.Height rect.Center label

            let piano, keys = piano layout, Keyplate.keyboard
            use _ = drawing.PushTransform(Matrix.CreateTranslation(-keys.X, -keys.Y) * Matrix.CreateScale(piano.Width / keys.Width, piano.Height / keys.Height) * Matrix.CreateTranslation(piano.X, piano.Y))

            let pressed =
                match plate.Over with
                | Some(Does(Poke.Press number)) -> Some(Press number)
                | Some _
                | None -> None

            drawing
            |> Keyplate.played
                { Slab = plate.Slab
                  Key = Roll.key roll
                  Said = ""
                  Lamp = plate.Lamp
                  View = plate.View
                  Over = pressed
                  Edged = false
                  Ringing = plate.Ringing }
        | Slot.Voice ->
            let sounding = roll |> Roll.voice roll.Row roll.Channel

            for name, rect in tiles 52.0 (List.length roll.Voices) layout |> List.zip roll.Voices do
                let letters = drawing |> tiled plate (own = name) (over (Poke.Voice name)) rect
                drawing |> middled 13.0 FontWeight.SemiBold letters rect.Center name

                match own <> name && sounding = Some name with
                | true -> drawing.DrawRectangle(null, ImmutablePen(brush 0.9 plate.Slab.Colour, 1.5), rect.Deflate(0.75), 9.5, 9.5)
                | false -> ()
        | Slot.Volume ->
            let bars = Roll.full / 2
            let step = (room.Width - 8.0) / float (bars + 1)
            let level = float (roll |> Roll.loudness roll.Row roll.Channel)

            let strong =
                match Roll.struck roll with
                | true -> 1.0
                | false -> 0.25

            for bar in 0..bars do
                let high = between 12.0 room.Height (float bar / float bars)
                let lit = held (level / 2.0 - float bar + 1.0)
                let there = Rect(room.X + 4.0 + step * float bar, room.Bottom - high, step - 3.0, high)
                drawing.DrawRectangle(brush (0.12 * strong) ink, null, there, 3.5, 3.5)
                drawing.DrawRectangle(brush (lit * strong * between 0.55 1.0 (float bar / float bars)) plate.Slab.Colour, null, there, 3.5, 3.5)
        | Slot.Effect ->
            let offered = Roll.effects roll

            for words, rect in tiles 74.0 (List.length offered) layout |> List.zip offered do
                let taken = roll |> Roll.bears words

                use _ =
                    drawing.PushOpacity(
                        match taken with
                        | true -> 1.0
                        | false -> 0.35
                    )

                let letters = drawing |> tiled plate (own = words) (taken && over (Poke.Effect words)) rect
                let high = min 26.0 (rect.Height - 24.0)
                drawing |> curved letters (rect.Center.X - 24.0) (rect.Center.Y - 7.0 - high / 2.0) 48.0 high words

                let name =
                    match Roll.blank words with
                    | true -> "none"
                    | false -> words

                drawing |> middled 10.0 FontWeight.Medium letters (Point(rect.Center.X, rect.Bottom - 10.0)) name

    /// <summary>
    /// Everything on the glass.
    /// </summary>
    /// <param name="plate">The page.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private printed plate drawing =
        let drawing = drawing :> DrawingContext
        let layout = laid plate.Slab.Ground.Page plate.Roll
        let ink = Color.Parse plate.Slab.Tone.Ink
        let title = plate.Roll |> Roll.title |> lettered 13.5 FontWeight.SemiBold (brush 1.0 ink)
        drawing.DrawText(title, Point(side + 4.0 + leading, 17.0))
        let shown = plate.Roll |> Roll.shown |> Notation.told plate.Slab.Notation |> lettered 21.0 FontWeight.SemiBold (brush 1.0 plate.Slab.Colour)
        drawing.DrawText(shown, Point(layout.Whole.Width - undo - 14.0 - shown.Width, 11.0))

        let room = Rect(layout.Whole.Width - undo + 2.0, 12.0, 32.0, 30.0)
        let letters = drawing |> tiled plate false (plate.Over = Some Undoes) room
        drawing |> labelled 13.0 letters room.Height room.Center (Drawn Icon.Back)

        drawing |> rolled plate layout
        drawing |> chosen plate layout

    /// <summary>
    /// Draws an open tracker page over the script. It comes out of the row, or out of the keyboard it was opened from.
    /// </summary>
    /// <param name="plate">The page.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Rollplate.drawn plate</code></example>
    let drawn plate drawing =
        drawing |> Slab.drawn (printed plate) plate.Slab
