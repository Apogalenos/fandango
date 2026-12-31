namespace Fandango.Host

open Fandango.Scene
open Fandango.Host.Slab
open Avalonia
open Avalonia.Media
open Avalonia.Media.Immutable

/// <summary>
/// What a finger touches on a page of blocks.
/// </summary>
[<RequireQualifiedAccess>]
type Plank =
    | Shoves of shove: Shove
    | Grabs of index: int
    | Resets

/// <summary>
/// Blocks over the script at one moment, with all that their drawing needs.
/// </summary>
type Suiteplate =
    {
        /// The glass it is on.
        Slab: Slab
        /// The blocks.
        Suite: Suite
        /// The blocks as they lay before, and how far they are on their way from there, from nought to one.
        Before: Suite * float
        /// Where the middle of the held block is carried to, the whole row being one, while a finger carries it.
        Carried: float option
        /// What the finger is over, if anything.
        Over: Plank option
        /// The colour of a block, by what the script says.
        Paint: string -> Color
    }

module Suiteplate =

    /// <summary>
    /// Where the things of the plate are.
    /// </summary>
    type private Layout =
        {
            /// The whole plate.
            Whole: Size
            /// The blocks.
            Field: Rect
            /// Everything that can be touched but the blocks, with what stands on it.
            Pads: (Plank * Rect * Label) list
        }

    let private side = 18.0

    let private head = 62.0

    let private lane = 30.0

    /// <summary>
    /// Buttons one after another, on as many lines as they need.
    /// </summary>
    /// <param name="wide">How wide a line is.</param>
    /// <param name="top">Where the first line is.</param>
    /// <param name="wanted">What each does, how wide it is, and what stands on it.</param>
    /// <returns>The buttons.</returns>
    let private flowed wide top wanted =
        let place (across, down) (plank, long, label) =
            match across > 0.0 && across + long > wide with
            | true -> (plank, Rect(side, top + down + 36.0, long, 30.0), label), (long + 6.0, down + 36.0)
            | false -> (plank, Rect(side + across, top + down, long, 30.0), label), (across + long + 6.0, down)

        wanted |> List.mapFold place (0.0, 0.0) |> fst

    /// <summary>
    /// Where everything is on a plate that fits its page.
    /// </summary>
    /// <param name="page">How large the page is.</param>
    /// <param name="suite">The blocks.</param>
    /// <returns>The places.</returns>
    let private laid page suite =
        let page = Rect(size = page)
        let wide = min 620.0 (page.Width - 20.0)
        let room = wide - 2.0 * side
        let count = List.length suite.Things

        let high =
            match suite.Of with
            | Blocks.Parts -> lane * float count
            | Blocks.Sections
            | Blocks.Bars -> 54.0

        let field = Rect(side, head, room, high)

        let own =
            match suite.Of with
            | Blocks.Parts -> [ Plank.Shoves Shove.Away, 112.0, Both(Icon.Less, "Take away") ]
            | Blocks.Sections
            | Blocks.Bars ->
                [ Plank.Shoves(Shove.To(suite.Held - 1)), 38.0, Drawn Icon.Before
                  Plank.Shoves(Shove.To(suite.Held + 1)), 38.0, Drawn Icon.After
                  Plank.Shoves Shove.Twice, 84.0, Both(Icon.Stacked, "Twice")
                  Plank.Shoves Shove.Away, 112.0, Both(Icon.Less, "Take away") ]

        let own = own |> flowed room (field.Bottom + 12.0)

        let offers =
            suite.Offers
            |> List.filter (fun (says, _) -> suite.Of <> Blocks.Parts || suite |> Suite.takes (Shove.Add says))
            |> List.map (fun (says, _) ->
                let words =
                    match suite.Of with
                    | Blocks.Bars -> says.Replace("<bar>", "")
                    | Blocks.Sections
                    | Blocks.Parts -> says

                Plank.Shoves(Shove.Add says), 38.0 + 6.6 * float words.Length, Both(Icon.More, words))
            |> flowed room (field.Bottom + 50.0)

        let bottom = own @ offers |> List.map (fun (_, rect, _) -> rect.Bottom) |> List.max

        { Whole = Size(wide, bottom + 16.0)
          Field = field
          Pads =
            own
            @ offers
            @ [ Plank.Resets, Rect(wide - 46.0 - trailing, 12.0, 32.0, 30.0), Drawn Icon.Back ] }

    /// <summary>
    /// Where the blocks open.
    /// </summary>
    /// <param name="ground">The page and the list in the script.</param>
    /// <param name="suite">The blocks.</param>
    /// <returns>The place.</returns>
    /// <example><code>suite |> Suiteplate.beside { Page = Size(600.0, 500.0); Number = Rect(200.0, 90.0, 60.0, 18.0) }</code></example>
    let beside ground suite =
        ground |> Slab.beside (laid ground.Page suite).Whole

    /// <summary>
    /// The boxes of the blocks: in a row, or the parts that play together one under another.
    /// </summary>
    /// <param name="layout">Where everything is.</param>
    /// <param name="suite">The blocks.</param>
    /// <returns>The boxes, in order.</returns>
    let private boxes layout suite =
        let field = layout.Field

        match suite.Of with
        | Blocks.Parts -> suite.Things |> List.mapi (fun index _ -> Rect(field.X, field.Y + lane * float index, field.Width, lane))
        | Blocks.Sections
        | Blocks.Bars -> suite |> Suite.spans |> List.map (fun (from, wide) -> Rect(field.X + from * field.Width, field.Y, wide * field.Width, field.Height))

    /// <summary>
    /// How far along the row of blocks a finger is.
    /// </summary>
    /// <param name="place">The place.</param>
    /// <param name="ground">The page and the list in the script.</param>
    /// <param name="suite">The blocks.</param>
    /// <returns>The place, the whole row being one.</returns>
    /// <example><code>suite |> Suiteplate.along (Point(300.0, 200.0)) ground</code></example>
    let along place ground suite =
        let layout = laid ground.Page suite
        let on = Point.op_Subtraction (place, (beside ground suite).TopLeft)
        (on.X - layout.Field.X) / layout.Field.Width

    /// <summary>
    /// What a finger touches on the plate.
    /// </summary>
    /// <param name="place">The place.</param>
    /// <param name="ground">The page and the list in the script.</param>
    /// <param name="suite">The blocks.</param>
    /// <returns>A block, a pad, or nothing.</returns>
    /// <example><code>suite |> Suiteplate.touched (Point(300.0, 200.0)) ground</code></example>
    let touched place ground suite =
        let layout = laid ground.Page suite
        let on = Point.op_Subtraction (place, (beside ground suite).TopLeft)

        layout.Pads
        |> List.tryPick (fun (plank, rect, _) ->
            match rect.Contains on with
            | true -> Some plank
            | false -> None)
        |> Option.orElseWith (fun () -> suite |> boxes layout |> List.tryFindIndex _.Contains(on) |> Option.map Plank.Grabs)

    /// <summary>
    /// One block.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="index">Its place in the row.</param>
    /// <param name="brick">The block.</param>
    /// <param name="room">Where it is.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private said plate index brick room drawing =
        let drawing = drawing :> DrawingContext
        let ink = Color.Parse plate.Slab.Tone.Ink
        let colour = plate.Paint brick.Says
        let own = index = plate.Suite.Held

        let strength =
            match own, plate.Over = Some(Plank.Grabs index) with
            | true, _ -> 0.72
            | false, true -> 0.46
            | false, false -> 0.32

        let edge =
            match own with
            | true -> ImmutablePen(brush 1.0 ink, 1.6)
            | false -> ImmutablePen(brush 0.7 colour, 1.0)

        drawing.DrawRectangle(brush = brush strength colour, pen = edge, rect = room, radiusX = 7.0, radiusY = 7.0)
        use _ = drawing.PushClip(room.Deflate(Thickness(horizontal = 2.0, vertical = 0.0)))
        let paint = brush 1.0 ink

        match plate.Suite.Of with
        | Blocks.Parts ->
            let words = brick.Says |> lettered 12.0 FontWeight.Medium paint
            drawing.DrawText(words, Point(room.X + 10.0, room.Center.Y - words.Height / 2.0))
        | Blocks.Sections
        | Blocks.Bars ->
            let says = brick.Says.Replace("<bar>", "")
            let points = 12.0 * min 1.0 ((room.Width - 5.0) / (says |> lettered 12.0 FontWeight.SemiBold paint).Width) |> max 9.0
            let words = says |> lettered points FontWeight.SemiBold paint
            let left = max (room.X + 3.0) (room.Center.X - words.Width / 2.0)

            match plate.Suite.Of, brick.Bars with
            | Blocks.Sections, Some bars ->
                let count = $"{bars}" |> lettered 11.0 FontWeight.Normal (brush 0.75 ink)
                drawing.DrawText(words, Point(left, room.Center.Y - words.Height))
                drawing.DrawText(count, Point(max (room.X + 3.0) (room.Center.X - count.Width / 2.0), room.Center.Y + 2.0))
            | _, _ -> drawing.DrawText(words, Point(left, room.Center.Y - words.Height / 2.0))

    /// <summary>
    /// Everything on the glass.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private printed plate drawing =
        let drawing = drawing :> DrawingContext
        let suite = plate.Suite
        let layout = laid plate.Slab.Ground.Page suite
        let ink, quiet = Page.paint plate.Slab.Tone.Ink, Page.paint plate.Slab.Tone.Quiet
        let dark = Color.Parse plate.Slab.Tone.Ink
        drawing.DrawText(suite.Title |> lettered 13.0 FontWeight.SemiBold ink, Point(side + leading, 14.0))
        drawing.DrawText(Suite.told suite |> lettered 11.0 FontWeight.Normal quiet, Point(side + leading, 33.0))
        let name = Suite.shown suite |> lettered 15.0 FontWeight.SemiBold ink
        drawing.DrawText(name, Point(layout.Whole.Width - 58.0 - trailing - name.Width, 18.0))
        let before, share = plate.Before
        let earlier = List.zip (before.Things |> List.map _.Own) (before |> boxes layout) |> Map.ofList

        let placed =
            List.zip suite.Things (suite |> boxes layout)
            |> List.indexed
            |> List.map (fun (index, (brick, box)) ->
                match index = suite.Held, plate.Carried, earlier |> Map.tryFind brick.Own with
                | true, Some middle, _ -> index, brick, box.WithX(layout.Field.X + middle * layout.Field.Width - box.Width / 2.0 |> max layout.Field.X |> min (layout.Field.Right - box.Width))
                | _, _, Some from -> index, brick, Rect(between from.X box.X share, between from.Y box.Y share, between from.Width box.Width share, box.Height)
                | _, _, None -> index, brick, Rect(box.Center.X - box.Width * share / 2.0, box.Y, box.Width * share, box.Height))

        for index, brick, box in placed |> List.sortBy (fun (index, _, _) -> index = suite.Held) do
            match box.Width > 4.0 with
            | true -> drawing |> said plate index brick (box.Deflate 1.5)
            | false -> ()

        for plank, rect, label in layout.Pads do
            let able =
                match plank with
                | Plank.Shoves shove -> suite |> Suite.takes shove
                | Plank.Grabs _
                | Plank.Resets -> true

            let strength, words =
                match able, plate.Over = Some plank with
                | true, true -> 0.22, brush 1.0 dark
                | true, false -> 0.10, brush 1.0 dark
                | false, _ -> 0.04, brush 0.35 dark

            drawing.DrawRectangle(brush strength dark, null, rect, 8.0, 8.0)
            drawing |> Slab.labelled 12.0 words rect.Height rect.Center label

    /// <summary>
    /// Draws the blocks over the script.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Suiteplate.drawn plate</code></example>
    let drawn plate drawing =
        drawing |> Slab.drawn (printed plate) plate.Slab
