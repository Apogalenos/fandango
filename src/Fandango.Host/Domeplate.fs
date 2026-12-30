namespace Fandango.Host

open Fandango.Scene
open Fandango.Kernel
open Fandango.Host.Slab
open Avalonia
open Avalonia.Media

/// <summary>
/// What a hand has taken hold of on a dome.
/// </summary>
type Hold =
    | Shadow of apart: Vector
    | Handle of apart: float
    | Scale
    | Side
    | Hop of number: int

/// <summary>
/// A dome over the script at one moment, with all that its drawing needs.
/// </summary>
type Domeplate =
    {
        /// The glass it is on.
        Slab: Slab
        /// The place.
        Perch: Perch
        /// What is said under its name, or an empty text.
        Said: string
        /// What is known of the sound, for the loudspeakers.
        Board: Board
        /// How far the room is turned from the view from behind, which is nought, to the one from above, which is one.
        Tilt: float
        /// How large the circle of the ears is drawn, which follows its size on a spring.
        Radius: float
        /// Where the halo is drawn, which follows the sound on a spring: to the right, in front and above.
        Haunt: float * float * float
        /// Whether the sound is held.
        Held: bool
        /// How many seconds the dome has been open.
        Open: float
    }

module Domeplate =

    let size = Size(384.0, 326.0)

    let private side = 24.0

    let private across = 172.0

    let private pad = Rect(16.0, 288.0, 118.0, 28.0)

    let private scale = 354.0

    let private level = 180.0

    let private tall = 84.0

    let private lift = Vector(0.0, -26.0)

    /// <summary>
    /// The room as the plate shows it.
    /// </summary>
    /// <param name="tilt">How far it is turned to the view from above, from nought to one.</param>
    /// <param name="radius">How large the circle of the ears is.</param>
    /// <returns>The room.</returns>
    let private room tilt radius =
        radius |> Dome.turned tilt (across, between 212.0 167.0 tilt)

    /// <summary>
    /// How large the room can be drawn so that it fills the plate: as large as the dome itself lets it, and smaller only when a place that is written lies far outside.
    /// </summary>
    /// <param name="perch">The place, of which what is written counts and not where the hand is, so that the room keeps still under it.</param>
    /// <returns>The radius of the circle of the ears.</returns>
    /// <example><code>perch |> Domeplate.fitted</code></example>
    let fitted perch =
        match perch.View with
        | FromBehind -> perch |> Perch.fitting 60.0 128.0 152.0 (132.0, 66.0)
        | FromAbove -> perch |> Perch.fitting 60.0 112.0 152.0 (112.0, 112.0)

    /// <summary>
    /// A point of the room on the plate.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <param name="spot">The point.</param>
    /// <returns>The point of the plate.</returns>
    let private pointed room spot =
        let left, top = spot |> Dome.point room
        Point(left, top)

    /// <summary>
    /// Where a dome opens.
    /// </summary>
    /// <param name="ground">The page and the place in the script.</param>
    /// <returns>The place.</returns>
    /// <example><code>{ Page = Size(600.0, 500.0); Number = Rect(200.0, 90.0, 60.0, 18.0) } |> Domeplate.beside</code></example>
    let beside ground = ground |> Slab.beside size

    /// <summary>
    /// Where a sound, its shadow and its handle stand on an open dome.
    /// </summary>
    /// <param name="ground">The page and the place in the script.</param>
    /// <param name="perch">The place.</param>
    /// <returns>The three points, from the corner of the page.</returns>
    /// <example><code>perch |> Domeplate.standing ground</code></example>
    let standing ground perch =
        let corner = (beside ground).TopLeft
        let room = perch |> fitted |> room (Perch.tilted perch)
        let sound = Board.drawn perch.Stands |> pointed room
        let shadow = Board.shadow perch.Stands |> pointed room
        corner + Vector(sound.X, sound.Y), corner + Vector(shadow.X, shadow.Y), corner + Vector(sound.X, sound.Y) + lift

    /// <summary>
    /// What a hand takes hold of at a place of the page.
    /// </summary>
    /// <param name="place">The place.</param>
    /// <param name="ground">The page and the place in the script.</param>
    /// <param name="perch">The place that is held.</param>
    /// <returns>What it holds. Away from the sound it holds the shadow, which comes to it.</returns>
    /// <example><code>perch |> Domeplate.taken (Point(300.0, 200.0)) ground</code></example>
    let taken place ground perch =
        let sound, shadow, handle = standing ground perch
        let on = place - (beside ground).TopLeft
        let near point reach = Point.Distance(place, point) <= reach

        let room = perch |> fitted |> room (Perch.tilted perch)

        let other =
            Perch.stops perch
            |> List.filter (fun (_, _, own) -> not own)
            |> List.map (fun (number, spot, _) -> number, Point.Distance(on, Board.drawn spot |> pointed room))
            |> List.filter (fun (_, away) -> away <= 13.0)
            |> List.sortBy snd
            |> List.tryHead

        match pad.Contains on, on.X >= scale - 16.0, perch.View = FromBehind && near handle 12.0, near sound 14.0 || near shadow 8.0, other with
        | true, _, _, _, _ -> Side
        | _, true, _, _, _ -> Scale
        | _, _, true, _, _ -> Handle(sound.Y - place.Y)
        | _, _, _, true, _ -> Shadow(Vector(shadow.X - place.X, shadow.Y - place.Y))
        | _, _, _, false, Some(number, _) -> Hop number
        | _, _, _, false, None -> Shadow(Vector(0.0, 0.0))

    /// <summary>
    /// A place led by a hand that holds something of its dome.
    /// </summary>
    /// <param name="hold">What it holds.</param>
    /// <param name="place">Where the hand is on the page.</param>
    /// <param name="ground">The page and the place in the script.</param>
    /// <param name="perch">The place.</param>
    /// <returns>The place.</returns>
    /// <example><code>perch |> Domeplate.pulled Scale (Point(300.0, 200.0)) ground</code></example>
    let pulled hold place ground perch =
        let room = perch |> fitted |> room (Perch.tilted perch)
        let on = place - (beside ground).TopLeft

        match hold with
        | Side
        | Hop _ -> perch
        | Scale -> perch |> Perch.slid ((level - on.Y) / tall)
        | Handle apart -> perch |> Perch.lifted (Dome.under room (on.X, on.Y + apart) |> snd)
        | Shadow apart -> perch |> Perch.led (Dome.under room (on.X + apart.X, on.Y + apart.Y))

    /// <summary>
    /// The colour of something in the room.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="shade">What it is for.</param>
    /// <returns>The colour, which is that of the part for the sound that is held.</returns>
    let private coloured plate shade =
        match shade with
        | Parted _ -> plate.Slab.Colour
        | Inked
        | Quieter
        | Floor
        | Living
        | Warmer -> shade |> Page.shaded plate.Slab.Tone |> Color.Parse

    /// <summary>
    /// A flat shape on the plate.
    /// </summary>
    /// <param name="corners">Its corners, in order.</param>
    /// <returns>The shape.</returns>
    let private shape corners =
        PolylineGeometry(corners |> List.map (fun (left, top) -> Point(left, top)), true)

    /// <summary>
    /// Draws one thing of the room.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <param name="figure">The thing.</param>
    let private figured plate drawing figure =
        let drawing = drawing :> DrawingContext
        let coloured = coloured plate
        let pen thick shade strength = Immutable.ImmutablePen(coloured shade |> brush strength, thick)

        match figure with
        | Figure.Line((left, top), (right, foot), thick, shade, strength) -> drawing.DrawLine(pen thick shade strength, Point(left, top), Point(right, foot))
        | Figure.Sheet(corners, fill, edge, strength) -> drawing.DrawGeometry(coloured fill |> brush (0.75 * strength), pen 1.25 edge strength, shape corners)
        | Glazing(corners, shade) -> drawing.DrawGeometry(coloured shade |> Page.shining, pen 1.25 shade 0.59, shape corners)
        | Halo((left, top), radius, shade, strength) ->
            use _ = drawing.PushOpacity(min 1.0 strength)
            drawing.DrawEllipse(coloured shade |> Page.fading, null, Point(left, top), radius, radius)
        | Circle((left, top), radius, thick, shade, strength) -> drawing.DrawEllipse(null, pen thick shade strength, Point(left, top), radius, radius)
        | Slip((left, top), wide, high, round, shade, strength) -> drawing.DrawRectangle(coloured shade |> brush strength, null, Rect(left, top, wide, high), round, round)

    /// <summary>
    /// The names of the places, each brighter the nearer the sound is to it. The one the sound is at stands above, and from above a name over the floor gives way to the one under it.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="room">The room.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private called plate room drawing =
        let drawing = drawing :> DrawingContext
        let ink = Color.Parse plate.Slab.Tone.Ink
        let sound = Board.drawn plate.Perch.Stands |> pointed room

        for name, spot in Perch.names do
            let point = Board.drawn spot |> pointed room
            let near = 1.0 - Point.Distance(point, sound) / 44.0 |> held

            drawing.DrawEllipse(ink |> brush (0.55 + 0.4 * near), null, point, 2.0 + near, 2.0 + near)

            let clear =
                match spot.Above > 0.0 with
                | true -> 1.0 - held plate.Tilt
                | false -> 1.0

            match near < 0.75 with
            | true ->
                let words = name |> lettered (11.0 + 1.5 * near) FontWeight.Medium (ink |> brush (clear * (0.7 + 0.3 * near)))
                drawing.DrawText(words, point + Vector(-words.Width / 2.0, 7.0))
            | false -> ()

    /// <summary>
    /// The heights beside the room, with a thumb where the sound is.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="height">Where the thumb is on the scale.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private measured plate height drawing =
        let drawing = drawing :> DrawingContext
        let ink = Color.Parse plate.Slab.Tone.Ink
        let at height = level - height * tall
        drawing.DrawRectangle(ink |> brush 0.18, null, Rect(scale - 2.0, at 1.6, 4.0, 3.2 * tall), 2.0, 2.0)
        let first, last = min (at 0.0) (at height), max (at 0.0) (at height)
        drawing.DrawRectangle(plate.Slab.Colour |> brush 0.85, null, Rect(scale - 2.0, first, 4.0, last - first), 2.0, 2.0)

        for metres in [ 5.0; 2.0; 1.0; 0.0; -1.0; -2.0; -5.0 ] do
            let down = at (Perch.tall metres)
            drawing.DrawRectangle(ink |> brush 0.4, null, Rect(scale + 5.0, down - 0.5, 4.0, 1.0))

            let words = $"{abs metres}" |> lettered 9.0 FontWeight.Normal (Page.paint plate.Slab.Tone.Quiet)
            drawing.DrawText(words, Point(scale + 12.0, down - words.Height / 2.0))

        let words = "m" |> lettered 9.0 FontWeight.Normal (Page.paint plate.Slab.Tone.Quiet)
        drawing.DrawText(words, Point(scale - words.Width / 2.0, at 1.6 - 14.0))
        let thumb = Point(scale, at height)
        drawing.DrawEllipse(Colors.Black |> brush 0.25, null, thumb + Vector(0.0, 1.0), 7.6, 7.6)
        drawing.DrawEllipse(Colors.White |> brush 1.0, null, thumb, 7.0, 7.0)
        drawing.DrawEllipse(plate.Slab.Colour |> brush 1.0, null, thumb, 2.6, 2.6)

    /// <summary>
    /// The handle over the sound, by which it is lifted.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="room">The room.</param>
    /// <param name="strength">How strongly it is seen, from nought to one.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private handled plate room strength drawing =
        let drawing = drawing :> DrawingContext
        let sound = Board.drawn plate.Perch.Stands |> pointed room
        let centre = sound + lift
        use _ = drawing.PushOpacity(held strength)
        drawing.DrawLine(Immutable.ImmutablePen(plate.Slab.Colour |> brush 0.8, 1.25), sound + Vector(0.0, -7.0), centre + Vector(0.0, 9.0))
        drawing.DrawRectangle(Colors.White |> brush 0.95, Immutable.ImmutablePen(plate.Slab.Colour |> brush 1.0, 1.25), Rect(centre.X - 6.5, centre.Y - 9.5, 13.0, 19.0), 6.5, 6.5)

        for way in [ -1.0; 1.0 ] do
            let tip = centre + Vector(0.0, way * 5.5)
            let pen = Immutable.ImmutablePen(plate.Slab.Colour |> brush 1.0, 1.5)
            drawing.DrawLine(pen, tip, tip + Vector(-3.0, -3.0 * way))
            drawing.DrawLine(pen, tip, tip + Vector(3.0, -3.0 * way))

    /// <summary>
    /// The way the place belongs to: its line, a sound that travels along it, and its places with their numbers.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="room">The room.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private travelled plate room drawing =
        let drawing = drawing :> DrawingContext

        plate.Perch
        |> Perch.route
        |> Option.bind Route.voyage
        |> Option.iter (fun voyage ->
            voyage |> Route.drawn room |> List.iter (figured plate drawing)
            let beat = voyage |> Route.showing plate.Open
            let drawn beat = voyage |> Voyage.at (max 0.0 beat) |> Board.drawn
            let right, front, above = drawn beat
            let step = Voyage.lasting voyage / 60.0

            Dome.mover
                room
                { Lane = 0
                  Rightwards = right
                  Forwards = front
                  Upwards = above
                  Shine = 0.7
                  Trail = [ for back in 1..5 -> drawn (beat - step * float back) ] }
            |> List.iter (figured plate drawing))

        for number, spot, own in Perch.stops plate.Perch do
            match own with
            | true -> ()
            | false ->
                let point = Board.drawn spot |> pointed room
                drawing.DrawEllipse(plate.Slab.Tone.Panel |> Color.Parse |> brush 0.95, Immutable.ImmutablePen(plate.Slab.Colour |> brush 1.0, 1.5), point, 9.0, 9.0)
                let words = string number |> lettered 10.5 FontWeight.SemiBold (Page.paint plate.Slab.Tone.Ink)
                drawing.DrawText(words, Point(point.X - words.Width / 2.0, point.Y - words.Height / 2.0))

    /// <summary>
    /// Everything on the glass, as it stands on an open plate at the corner of the page.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private printed plate drawing =
        let drawing = drawing :> DrawingContext
        let ink, quiet = Page.paint plate.Slab.Tone.Ink, Page.paint plate.Slab.Tone.Quiet
        let tilt = held plate.Tilt
        let room = room tilt plate.Radius
        let felt = Slab.felt plate.Slab
        let right, front, above = Board.drawn plate.Perch.Stands
        let sound = (right, front, above) |> pointed room

        Dome.furnished room plate.Board 0.85 |> List.iter (figured plate drawing)
        drawing |> called plate room
        drawing |> travelled plate room

        let left, top, near = plate.Haunt |> Dome.seen room

        Halo((left, top), near * (34.0 + 14.0 * felt), Parted 0, 0.42 + 0.3 * felt) |> figured plate drawing

        plate.Slab.Struck
        |> List.iter (fun age -> Circle((left, top), near * (9.0 + 34.0 * age), 1.5, Parted 0, 0.75 * (1.0 - age)) |> figured plate drawing)

        Dome.mover
            room
            { Lane = 0
              Rightwards = right
              Forwards = front
              Upwards = above
              Shine = 0.55 + 0.45 * felt
              Trail = [] }
        |> List.iter (figured plate drawing)

        let wide =
            match plate.Held with
            | true -> 8.0
            | false -> 6.8

        drawing.DrawEllipse(Colors.Black |> brush 0.25, null, sound + Vector(0.0, 1.2), wide + 0.8, wide + 0.8)
        drawing.DrawEllipse(Colors.White |> brush 1.0, null, sound, wide, wide)

        match Perch.stops plate.Perch |> List.tryFind (fun (_, _, own) -> own) with
        | Some(number, _, _) ->
            let words = string number |> lettered 11.0 FontWeight.Bold (plate.Slab.Colour |> brush 1.0)
            drawing.DrawEllipse(null, Immutable.ImmutablePen(plate.Slab.Colour |> brush 1.0, 1.6), sound, wide + 0.6, wide + 0.6)
            drawing.DrawText(words, Point(sound.X - words.Width / 2.0, sound.Y - words.Height / 2.0))
        | None -> drawing.DrawEllipse(plate.Slab.Colour |> brush 1.0, null, sound, 0.42 * wide, 0.42 * wide)

        drawing |> handled plate room (1.0 - 2.0 * tilt)
        drawing |> measured plate (Perch.tall plate.Perch.Stands.Above)

        drawing.DrawText(plate.Perch.Title |> lettered 13.0 FontWeight.SemiBold ink, Point(side - 3.0 + leading, 14.0))
        drawing.DrawText(plate.Said |> lettered 11.0 FontWeight.Normal quiet, Point(side - 3.0 + leading, 32.0))
        let name = plate.Perch |> Perch.shown |> lettered 18.0 FontWeight.SemiBold ink
        drawing.DrawText(name, Point(size.Width - side + 3.0 - trailing - name.Width, 12.0))

        drawing.DrawRectangle(Color.Parse plate.Slab.Tone.Ink |> brush 0.12, null, pad, 8.0, 8.0)

        let label =
            match plate.Perch.View with
            | FromBehind -> Both(Icon.Above, "From above")
            | FromAbove -> Both(Icon.Behind, "From behind")

        drawing |> labelled 12.0 ink pad.Height pad.Center label

    /// <summary>
    /// Draws a dome over the script. It comes out of its place and goes back into it.
    /// </summary>
    /// <param name="plate">The plate.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Domeplate.drawn plate</code></example>
    let drawn plate drawing =
        drawing |> Slab.drawn (printed plate) plate.Slab
