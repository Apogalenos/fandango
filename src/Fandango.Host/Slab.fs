namespace Fandango.Host

open System
open Fandango.Scene
open Avalonia
open Avalonia.Media
open Avalonia.Media.Immutable

/// <summary>
/// The page something opens on, and where its value stands there.
/// </summary>
type Ground =
    {
        /// How large the page is.
        Page: Size
        /// Where the value stands.
        Number: Rect
    }

/// <summary>
/// The glass that something stands on over the script, at one moment.
/// </summary>
type Slab =
    {
        /// The colours of the theme.
        Tone: Tone
        /// The names by which notes are shown.
        Notation: Notation
        /// The colour of the part.
        Colour: Color
        /// The page, and where the value stands.
        Ground: Ground
        /// Where it stands once it is open.
        Until: Rect
        /// How far it has come out of the value: nought is in it, one is open. A spring goes a little past one.
        Grown: float
        /// Where the pointer stands, from which the light comes.
        Light: Point
        /// How long ago the notes of the part were struck, in beats, none of them longer than one.
        Struck: float list
        /// The button that keeps its slider on show, if it has one, and whether it is kept.
        Tack: (Rect * bool) option
    }

/// <summary>
/// The corner in which windows of a system are closed.
/// </summary>
[<RequireQualifiedAccess>]
type Corner =
    | Left
    | Right

module Slab =

    let corner =
        match OperatingSystem.IsWindows() || OperatingSystem.IsLinux() with
        | true -> Corner.Right
        | false -> Corner.Left

    let private breadth = 38.0

    let leading =
        match corner with
        | Corner.Left -> breadth
        | Corner.Right -> 0.0

    let trailing = breadth - leading

    /// <summary>
    /// The button that closes a slab: in the corner in which this system closes its windows.
    /// </summary>
    /// <param name="corner">The corner.</param>
    /// <param name="size">How large the slab is.</param>
    /// <returns>Where the button stands on the slab.</returns>
    /// <example><code>Size(348.0, 116.0) |> Slab.shutting Slab.corner</code></example>
    let shutting corner size =
        let whole = Rect(size = size)

        match corner with
        | Corner.Left -> Rect(14.0, 12.0, 32.0, 30.0)
        | Corner.Right -> Rect(whole.Width - 46.0, 12.0, 32.0, 30.0)

    /// <summary>
    /// The button that keeps a slider on show, in the right upper corner of a slab or left of what stands there.
    /// </summary>
    /// <param name="before">How many buttons stand right of it.</param>
    /// <param name="size">How large the slab is.</param>
    /// <returns>Where the button stands on the slab.</returns>
    /// <example><code>Size(348.0, 116.0) |> Slab.tack 0</code></example>
    let tack before size =
        let whole = Rect(size = size)
        Rect(whole.Width - 46.0 - trailing - breadth * float before, 12.0, 32.0, 30.0)

    /// <summary>
    /// The room that the button for keeping takes from what stands beside it.
    /// </summary>
    /// <param name="slab">The slab.</param>
    /// <returns>How wide it is, or nought where there is none.</returns>
    /// <example><code>slab |> Slab.tacked</code></example>
    let tacked slab =
        match slab.Tack with
        | Some _ -> breadth
        | None -> 0.0

    /// <summary>
    /// A part of the way from one number to another.
    /// </summary>
    /// <param name="from">The first.</param>
    /// <param name="until">The second.</param>
    /// <param name="share">How far, from nought to one.</param>
    /// <returns>The number between them.</returns>
    /// <example><code>0.5 |> Slab.between 2.0 4.0</code></example>
    let between from until share = from + (until - from) * share

    /// <summary>
    /// A number held between nought and one.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The number.</returns>
    /// <example><code>1.2 |> Slab.held</code></example>
    let held value = value |> max 0.0 |> min 1.0

    /// <summary>
    /// A brush of a colour.
    /// </summary>
    /// <param name="strength">How strongly it covers, from nought to one.</param>
    /// <param name="colour">The colour.</param>
    /// <returns>The brush.</returns>
    /// <example><code>Colors.White |> Slab.brush 0.5</code></example>
    let brush strength colour = ImmutableSolidColorBrush(color = colour, opacity = strength)

    /// <summary>
    /// Words ready to be drawn.
    /// </summary>
    /// <param name="points">How large they are.</param>
    /// <param name="weight">How heavy they are.</param>
    /// <param name="paint">What they are drawn with.</param>
    /// <param name="words">The words.</param>
    /// <returns>The words.</returns>
    /// <example><code>"bass" |> Slab.lettered 13.0 FontWeight.SemiBold ink</code></example>
    let lettered points weight paint words =
        let face = Typeface(FontFamily.Default, FontStyle.Normal, weight)
        FormattedText(words, System.Globalization.CultureInfo.InvariantCulture, FlowDirection.LeftToRight, face, points, paint)

    let private roomy = Size(404.0, 376.0)

    let private finger = 1.6

    let private lead = 26.0

    let private value = 90.0

    /// <summary>
    /// How much larger than drawn every slab stands on a page, so that a finger can press what is on it: as large as a finger needs, and smaller only where the page has no room.
    /// </summary>
    /// <param name="page">How large the page is.</param>
    /// <returns>How many times larger, never less than one.</returns>
    /// <example><code>Size(1148.0, 610.0) |> Slab.enlarged</code></example>
    let enlarged page =
        let page = Rect(size = page)
        min (page.Width / roomy.Width) (page.Height / roomy.Height) |> min finger |> max 1.0

    /// <summary>
    /// Where a slab opens: under the line of its number, over it where there is no room below, or beside it where there is none above either. It covers the value only on a page too small for all three, and stays where it is while the value grows longer.
    /// </summary>
    /// <param name="size">How large it is.</param>
    /// <param name="ground">The page and the value.</param>
    /// <returns>The place.</returns>
    /// <example><code>{ Page = Size(600.0, 500.0); Number = Rect(200.0, 90.0, 60.0, 18.0) } |> Slab.beside (Size(348.0, 116.0))</code></example>
    let beside size ground =
        let whole = Rect size
        let left = ground.Number.Left + lead - 0.36 * whole.Width |> min (ground.Page.Width - whole.Width - 10.0) |> max 10.0
        let under = ground.Number.Bottom + 14.0

        let over = ground.Number.Top - whole.Height - 14.0
        let after, before = max ground.Number.Right (ground.Number.Left + value) + 14.0, ground.Number.Left - whole.Width - 14.0
        let level = ground.Number.Center.Y - whole.Height / 2.0 |> min (ground.Page.Height - whole.Height - 10.0) |> max 4.0

        match under + whole.Height + 10.0 <= ground.Page.Height, over >= 4.0, after + whole.Width + 10.0 <= ground.Page.Width, before >= 4.0 with
        | true, _, _, _ -> Rect(Point(left, under), whole.Size)
        | false, true, _, _ -> Rect(Point(left, over), whole.Size)
        | false, false, true, _ -> Rect(Point(after, level), whole.Size)
        | false, false, false, true -> Rect(Point(before, level), whole.Size)
        | false, false, false, false -> Rect(Point(left, 4.0), whole.Size)

    /// <summary>
    /// The place it takes now, on its way out of the value.
    /// </summary>
    /// <param name="slab">The slab.</param>
    /// <returns>The place.</returns>
    /// <example><code>slab |> Slab.box</code></example>
    let box slab =
        let grown = slab.Grown
        let from, until = slab.Ground.Number, slab.Until
        let wide, high = between from.Width until.Width grown |> max 8.0, between from.Height until.Height grown |> max 8.0
        Rect(between from.Center.X until.Center.X grown - wide / 2.0, between from.Center.Y until.Center.Y grown - high / 2.0, wide, high)

    /// <summary>
    /// How strongly a note of the part is felt.
    /// </summary>
    /// <param name="slab">The slab.</param>
    /// <returns>One when it is struck, and less as it is gone.</returns>
    /// <example><code>slab |> Slab.felt</code></example>
    let felt slab =
        slab.Struck |> List.map (fun age -> exp (-3.5 * age)) |> List.fold max 0.0

    /// <summary>
    /// Draws the glass, what is printed on it, and the button that closes it.
    /// </summary>
    /// <param name="printed">Draws what is on it, with its corner at the corner of the page.</param>
    /// <param name="slab">The slab.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Slab.drawn ignore slab</code></example>
    let drawn printed slab drawing =
        let drawing = drawing :> DrawingContext
        let box = slab |> box
        let whole = slab.Until
        let grown = slab.Grown

        drawing
        |> Glass.drawn
            { Box = box
              Round = between 5.0 24.0 (held grown) |> min (box.Height / 2.0)
              Light = slab.Light
              Stain = Color.Parse slab.Tone.Panel
              Density = 0.46
              Glow = slab.Colour, 0.38 * felt slab * held grown
              Presence = held (3.0 * grown) }

        let shown = (grown - 0.45) / 0.45 |> held

        match shown > 0.0 with
        | false -> ()
        | true ->
            use _ = drawing.PushTransform(Matrix.CreateScale(box.Width / whole.Width, box.Height / whole.Height) * Matrix.CreateTranslation(box.X, box.Y))
            use _ = drawing.PushOpacity shown
            printed drawing
            let button = whole.Size |> shutting corner
            let ink = Color.Parse slab.Tone.Ink

            let strength =
                match button.Contains(Point.op_Subtraction (slab.Light, whole.TopLeft)) with
                | true -> 0.24
                | false -> 0.10

            drawing.DrawRectangle(brush strength ink, null, button, 8.0, 8.0)
            drawing |> Icon.drawn 20.0 (brush 1.0 ink) button.Center Icon.Cross

            match slab.Tack with
            | None -> ()
            | Some(rect, kept) ->
                let over = rect.Contains(Point.op_Subtraction (slab.Light, whole.TopLeft))

                let ground, sign =
                    match kept, over with
                    | true, _ -> brush 0.9 slab.Colour, brush 1.0 (Color.Parse slab.Tone.Panel)
                    | false, true -> brush 0.24 ink, brush 1.0 ink
                    | false, false -> brush 0.10 ink, brush 1.0 ink

                drawing.DrawRectangle(ground, null, rect, 8.0, 8.0)
                drawing |> Icon.drawn 20.0 sign rect.Center Icon.Pin

    /// <summary>
    /// Draws what stands on a button, in the middle of it.
    /// </summary>
    /// <param name="points">How large words are. A sign is as large as the button lets it be.</param>
    /// <param name="paint">What it is drawn with.</param>
    /// <param name="high">How high the button is.</param>
    /// <param name="middle">The middle of the button.</param>
    /// <param name="label">What stands on it.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Slab.labelled 12.0 ink 30.0 (Point(20.0, 15.0)) (Drawn Icon.Cross)</code></example>
    let labelled points paint high middle label drawing =
        let drawing = drawing :> DrawingContext

        match label with
        | Drawn icon -> drawing |> Icon.drawn (min 24.0 (0.68 * high)) paint middle icon
        | Worded words ->
            let words = words |> lettered points FontWeight.Medium paint
            drawing.DrawText(words, Point.op_Subtraction (middle, Point(words.Width / 2.0, words.Height / 2.0)))
        | Both(icon, words) ->
            let words = words |> lettered points FontWeight.Medium paint
            let sign = min 18.0 (0.56 * high)
            let left = middle.X - (sign + 6.0 + words.Width) / 2.0
            drawing |> Icon.drawn sign paint (Point(left + sign / 2.0, middle.Y)) icon
            drawing.DrawText(words, Point(left + sign + 6.0, middle.Y - words.Height / 2.0))
