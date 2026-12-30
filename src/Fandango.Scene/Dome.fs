namespace Fandango.Scene

/// <summary>
/// A colour of the room, by what it is for.
/// </summary>
type Shade =
    | Inked
    | Quieter
    | Floor
    | Living
    | Warmer
    | Parted of lane: int

/// <summary>
/// One thing drawn of a room. Every place is on the page, from its left and from its top.
/// </summary>
type Figure =
    | Line of start: (float * float) * finish: (float * float) * thick: float * Shade * strength: float
    | Sheet of corners: (float * float) list * fill: Shade * edge: Shade * strength: float
    | Glazing of corners: (float * float) list * Shade
    | Halo of middle: (float * float) * radius: float * Shade * strength: float
    | Circle of middle: (float * float) * radius: float * thick: float * Shade * strength: float
    | Slip of corner: (float * float) * wide: float * high: float * round: float * Shade * strength: float

/// <summary>
/// Where a room is drawn on a page, how large, and from where it is seen.
/// </summary>
type Room =
    {
        /// Where the listener is, from the left of the page and from its top.
        Middle: float * float
        /// How large the circle of the ears is.
        Radius: float
        /// The direction it is seen from.
        Look: Look
        /// The outline of the dome from there.
        Outline: Sight list
    }

module Dome =

    let private flat = Board.domeFrom Board.overhead

    /// <summary>
    /// A room turned towards the view from above.
    /// </summary>
    /// <param name="tilt">How far it is turned: nought is seen from behind the listener, and one from above.</param>
    /// <param name="middle">Where the listener is on the page.</param>
    /// <param name="radius">How large the circle of the ears is.</param>
    /// <returns>The room.</returns>
    /// <example><code>40.0 |> Dome.turned 1.0 (54.0, 100.0)</code></example>
    let turned tilt middle radius =
        let between first last = first + (last - first) * tilt

        let look =
            { Slope = between Board.behind.Slope Board.overhead.Slope
              Veer = between Board.behind.Veer Board.overhead.Veer }

        { Middle = middle
          Radius = radius
          Look = look
          Outline =
            match tilt with
            | 0.0 -> Board.dome
            | 1.0 -> flat
            | _ -> Board.domeFrom look }

    /// <summary>
    /// A room seen from behind the listener.
    /// </summary>
    /// <param name="middle">Where the listener is on the page.</param>
    /// <param name="radius">How large the circle of the ears is.</param>
    /// <returns>The room.</returns>
    /// <example><code>40.0 |> Dome.behind (54.0, 100.0)</code></example>
    let behind middle radius = turned 0.0 middle radius

    /// <summary>
    /// Where a point of the room is on the page.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <param name="spot">How far to the right of the listener it is drawn, how far in front and how far above.</param>
    /// <returns>Where it is, from the left and from the top, and how large.</returns>
    /// <example><code>(1.0, 0.0, 0.0) |> Dome.seen room</code></example>
    let seen room spot =
        let point = spot |> Board.seenFrom room.Look
        let across, down = room.Middle
        across + point.Across * room.Radius, down - point.Up * room.Radius, point.Near

    /// <summary>
    /// Where a point of the room is on the page, whatever its size.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <param name="spot">The point.</param>
    /// <returns>Where it is, from the left and from the top.</returns>
    /// <example><code>(1.0, 0.0, 0.0) |> Dome.point room</code></example>
    let point room spot =
        let across, down, _ = seen room spot
        across, down

    /// <summary>
    /// A place of the page as the room counts it: the way back of <c>Dome.point</c> to <c>Board.pointed</c>.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <param name="across">How far from the left of the page it is.</param>
    /// <param name="down">How far from its top.</param>
    /// <returns>How far to the right of the listener, and how far above.</returns>
    /// <example><code>(54.0, 60.0) |> Dome.under room</code></example>
    let under room (across, down) =
        let middle, ears = room.Middle
        (across - middle) / room.Radius, (ears - down) / room.Radius

    /// <summary>
    /// A ring about the listener.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <param name="size">How large it is, one being the circle of the ears.</param>
    /// <param name="above">How far above the ears.</param>
    /// <returns>Its points.</returns>
    let private ring room size above =
        [ 0..47 ]
        |> List.map (fun step -> float step * System.Math.PI / 24.0)
        |> List.map (fun turn -> point room (size * sin turn, size * cos turn, above))

    /// <summary>
    /// The line from the floor to something above or below it.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <param name="right">How far to the right it is drawn.</param>
    /// <param name="front">How far in front.</param>
    /// <param name="above">How far above.</param>
    /// <param name="shade">The colour.</param>
    /// <param name="strength">How strongly it is seen, from nought to one.</param>
    /// <returns>The line.</returns>
    let private stem room (right, front, above) shade strength =
        Line(point room (right, front, 0.0), point room (right, front, above), 1.0, shade, strength)

    /// <summary>
    /// The floor at the height of the ears, with a cross through the listener.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <returns>What is drawn.</returns>
    /// <example><code>room |> Dome.ground</code></example>
    let ground room =
        Sheet(ring room 1.0 0.0, Floor, Quieter, 0.7)
        :: ([ (-1.0, 0.0, 0.0), (1.0, 0.0, 0.0); (0.0, -1.0, 0.0), (0.0, 1.0, 0.0) ]
            |> List.map (fun (start, finish) -> Line(point room start, point room finish, 1.0, Quieter, 0.2)))

    /// <summary>
    /// The listener, with a small mark on the side they look to.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <returns>What is drawn.</returns>
    /// <example><code>room |> Dome.listener</code></example>
    let listener room =
        let x, y = point room (0.0, 0.16, 0.0)
        let across, down = room.Middle
        [ Slip((x - 2.0, y - 2.0), 4.0, 4.0, 2.0, Inked, 1.0); Slip((across - 4.0, down - 4.0), 8.0, 8.0, 4.0, Inked, 1.0) ]

    /// <summary>
    /// The dome over the listener, with two arches that cross above them.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <returns>What is drawn.</returns>
    /// <example><code>room |> Dome.glass</code></example>
    let glass room =
        let across, down = room.Middle

        let arch across' =
            [ -9 .. 8 ]
            |> List.map (fun step ->
                let along at = across' (sin (float at * System.Math.PI / 18.0)) (cos (float at * System.Math.PI / 18.0)) |> point room
                Line(along step, along (step + 1), 1.0, Living, 0.28))

        Glazing(room.Outline |> List.map (fun spot -> across + spot.Across * room.Radius, down - spot.Up * room.Radius), Living)
        :: arch (fun aside up -> aside, 0.0, up)
        @ arch (fun aside up -> 0.0, aside, up)

    /// <summary>
    /// The rings on which the loudspeakers overhead stand.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <param name="marks">The channels of the output.</param>
    /// <returns>What is drawn.</returns>
    /// <example><code>[] |> Dome.ceiling room</code></example>
    let ceiling room marks =
        marks
        |> List.choose (fun mark ->
            match mark.Where with
            | At(right, front, above) when above > 0.2 -> Some(sqrt (right * right + front * front), above)
            | At _
            | Low
            | Unstated -> None)
        |> List.distinctBy (fun (size, above) -> round (size * 20.0), round (above * 20.0))
        |> List.filter (fun (size, _) -> size > 0.1)
        |> List.map (fun (size, above) -> Sheet(ring room size above, Living, Living, 0.14))

    /// <summary>
    /// A loudspeaker, as strong as its channel sounds, with the rounds that leave it.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <param name="board">What is known of the sound.</param>
    /// <param name="slight">How large it is, one being its usual size.</param>
    /// <param name="mark">The channel.</param>
    /// <returns>What is drawn. Nothing, for a channel without a place.</returns>
    /// <example><code>{ Channel = 0; Where = Low } |> Dome.speaker room board 1.0</code></example>
    let speaker room board slight mark =
        match mark.Where with
        | At(right, front, above) ->
            let x, y, near = seen room (right, front, above)
            let force = mark |> Board.loudness board |> Option.map _.Share |> Option.defaultValue 0.0
            let size = (8.0 + 7.0 * force) * slight * near

            let foot =
                match above > 0.2 with
                | true -> [ stem room (right, front, above) Living 0.45 ]
                | false -> []

            foot
            @ Halo((x, y), (10.0 + 15.0 * force) * slight * near, Living, 0.55 * force)
              :: (board.Rounds
                  |> List.map (fun gone -> Circle((x, y), (6.0 + 18.0 * gone) * slight * near, 1.5, Living, 0.8 * force * (1.0 - gone))))
            @ [ Slip((x - size / 2.0, y - size / 2.0), size, size, 3.0, Living, 0.45 + 0.55 * force) ]
        | Low
        | Unstated -> []

    /// <summary>
    /// The empty room with its loudspeakers: the floor, those at the height of the ears, the listener, the dome, and those overhead, the furthest first.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <param name="board">What is known of the sound.</param>
    /// <param name="slight">How large a loudspeaker is, one being its usual size.</param>
    /// <returns>What is drawn, from the back to the front.</returns>
    /// <example><code>1.0 |> Dome.furnished room board</code></example>
    let furnished room board slight =
        let marks = board.Output |> Option.map _.Channels |> Option.defaultValue []

        let ears, overhead =
            marks
            |> List.sortBy (fun mark ->
                match mark.Where with
                | At(right, front, above) -> (Board.seenFrom room.Look (right, front, above)).Near
                | Low
                | Unstated -> 0.0)
            |> List.partition (fun mark ->
                match mark.Where with
                | At(_, _, above) -> above <= 0.2
                | Low
                | Unstated -> true)

        ground room
        @ (ears |> List.collect (speaker room board slight))
        @ listener room
        @ glass room
        @ ceiling room marks
        @ (overhead |> List.collect (speaker room board slight))

    /// <summary>
    /// A part with a place of its own: a halo in the colour of its lane, with where it was a moment ago fading behind it, and a line to its shadow on the floor while it is above or below.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <param name="mover">The part.</param>
    /// <returns>What is drawn.</returns>
    /// <example><code>board.Movers |> List.collect (Dome.mover room)</code></example>
    let mover room { Mover.Lane = lane; Rightwards = right; Forwards = front; Upwards = height; Shine = shine; Trail = trail } =
        let shade = Parted lane
        let x, y, near = seen room (right, front, height)

        let foot =
            match abs height > 0.05 with
            | true ->
                let under, below = point room (right, front, 0.0)
                [ stem room (right, front, height) shade 0.7; Slip((under - 4.0, below - 1.5), 8.0, 3.0, 1.5, shade, 0.6) ]
            | false -> []

        (trail
         |> List.mapi (fun index spot ->
             let x, y, near = seen room spot
             Halo((x, y), near * (11.0 - 1.2 * float index), shade, 0.5 * shine * (1.0 - float index / 6.0))))
        @ foot
        @ [ Halo((x, y), near * (13.0 + 9.0 * shine), shade, 0.75 * shine)
            Circle((x, y), near * (5.0 + 4.0 * shine), 1.25, shade, 0.8 * shine)
            Slip((x - 3.5, y - 3.5), 7.0, 7.0, 3.5, shade, 1.0) ]

    /// <summary>
    /// The dots of a line.
    /// </summary>
    /// <param name="left">Where it begins, in dots from the left.</param>
    /// <param name="top">In dots from the top.</param>
    /// <param name="right">Where it ends, in dots from the left.</param>
    /// <param name="foot">In dots from the top.</param>
    /// <returns>The dots.</returns>
    let private stippled (left, top) (right, foot) =
        let steps = max (abs (right - left)) (abs (foot - top)) |> ceil |> max 1.0 |> int

        [ 0..steps ]
        |> List.map (fun step ->
            let share = float step / float steps
            int (floor (left + (right - left) * share)), int (floor (top + (foot - top) * share)))

    /// <summary>
    /// The lines and the edges of a drawing in the raised dots of Braille, of which a character holds two across and four down. Everything else of the drawing is left out.
    /// </summary>
    /// <param name="figures">The drawing, whose places are counted in dots.</param>
    /// <returns>Each character with its column, its row and its colour, which is that of the last thing drawn there.</returns>
    /// <example><code>16.0 |> Dome.behind (28.0, 26.0) |> Dome.ground |> Dome.dotted</code></example>
    let dotted figures =
        let around corners =
            match corners with
            | [] -> []
            | first :: rest -> List.zip corners (rest @ [ first ]) |> List.collect (fun (start, finish) -> stippled start finish)

        figures
        |> List.collect (fun figure ->
            match figure with
            | Line(start, finish, _, shade, _) -> stippled start finish |> List.map (fun dot -> dot, shade)
            | Sheet(corners, _, shade, _)
            | Glazing(corners, shade) -> around corners |> List.map (fun dot -> dot, shade)
            | Halo _
            | Circle _
            | Slip _ -> [])
        |> List.filter (fun ((across, down), _) -> across >= 0 && down >= 0)
        |> List.groupBy (fun ((across, down), _) -> across / 2, down / 4)
        |> List.map (fun ((column, row), dots) ->
            let raised =
                dots
                |> List.map (fun ((across, down), _) ->
                    match across % 2, down % 4 with
                    | 0, 3 -> 0x40
                    | _, 3 -> 0x80
                    | side, place -> 1 <<< (3 * side + place))
                |> List.fold (|||) 0

            column, row, string (char (0x2800 + raised)), dots |> List.last |> snd)
