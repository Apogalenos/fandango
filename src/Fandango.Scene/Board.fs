namespace Fandango.Scene

open Fandango.Kernel

/// <summary>
/// One thing a part strikes, in beats from the start of the song.
/// </summary>
type Strike =
    {
        /// The part.
        Part: string
        /// The beat it begins.
        Begins: float
        /// How long it lasts, in beats.
        Lasts: float
        /// The key, or nothing for a hit without a pitch.
        Key: int option
    }

/// <summary>
/// One written sign of the script, a note or a hit, and one time it sounds.
/// </summary>
type Sung =
    {
        /// The character of the script it starts at, from nought.
        At: int
        /// How many characters it takes.
        Length: int
        /// The part it belongs to.
        Voice: string
        /// The beat it is struck.
        Struck: float
        /// How long it is held, in beats.
        Held: float
    }

/// <summary>
/// A stretch of the script that stands for a section of the song, and one time the section is played.
/// </summary>
type Stretch =
    {
        /// The character of the script it starts at, from nought.
        Written: int
        /// How many characters it takes.
        Reach: int
        /// The beat the section begins.
        Enters: float
        /// How long the section lasts, in beats.
        Stays: float
    }

/// <summary>
/// What the sound goes to, as Fonia was granted it by the system.
/// </summary>
type Output =
    {
        /// The channels, each in its place. None, when there is no output.
        Channels: Mark list
        /// The frames a second.
        Rate: int
        /// The bits of one sample.
        Bits: int
        /// Whether a sample is a floating-point number.
        Floating: bool
        /// The bits a second of all the channels. Nought, when that is not known.
        Speed: int64
        /// The name of the device. Empty, when the system gives none.
        Device: string
        /// The audio chip, or how the device is connected. Empty, when neither is known.
        Hardware: string
    }

/// <summary>
/// How loud one channel is, as Fonia measures it.
/// </summary>
type Loudness =
    {
        /// The level now, as a share of the decibels shown, from nought to one.
        Share: float
        /// The highest level of late, as a share too: it stays for a second and then falls.
        Held: float
        /// The highest level of the last second, in decibels under full scale.
        Peak: float
    }

/// <summary>
/// Whether the song is sounding.
/// </summary>
type Transport =
    | Stopped
    | Starting
    | Playing

/// <summary>
/// One bar of colour in a lane. Every figure is a share, from nought to one, of the lane.
/// </summary>
type Block =
    {
        /// Where it begins, from the left.
        From: float
        /// Where it ends, from the left.
        Until: float
        /// How high it sits, from the bottom.
        Height: float
        /// How brightly it shines, from nought to one. Nought, while it does not sound.
        Glow: float
        /// How far it has come into view, from nought to one.
        Seen: float
        /// The name of its note. Empty, for a hit without a pitch.
        Called: string
    }

/// <summary>
/// One part and what it plays in the bars shown.
/// </summary>
type Lane =
    {
        /// The part.
        Name: string
        /// How far it has come into view, from nought to one.
        Entered: float
        /// What it strikes in the bars shown, in the order it strikes.
        Blocks: Block list
    }

/// <summary>
/// A stretch of the script whose section is playing, or was a moment ago.
/// </summary>
type Passing =
    {
        /// The character of the script it starts at, from nought.
        FirstSign: int
        /// How many characters it takes.
        Signs: int
        /// How far through the section the song is, from nought to one.
        Gone: float
        /// How strongly it is seen, from nought to one: it comes with the first beat of the section and goes with the first beat of the next.
        Strength: float
    }

/// <summary>
/// A sign of the script that is sounding.
/// </summary>
type Lit =
    {
        /// The character of the script it starts at, from nought.
        From: int
        /// How many characters it takes.
        Count: int
        /// The place of its lane, from nought.
        Lane: int
        /// How brightly it shines, from nought to one.
        Shine: float
    }

/// <summary>
/// A part that has a place about the listener, still or moving. Every time is in beats.
/// </summary>
type Standing =
    {
        /// The name of the part.
        Who: string
        /// The beat it is first heard.
        FirstBeat: float
        /// The beat it is last heard.
        LastBeat: float
        /// Where it is heard from.
        Way: Way
    }

/// <summary>
/// Where a part is heard from at a moment, as a face draws it: the listener is nought, and one is the circle of the loudspeakers.
/// </summary>
type Mover =
    {
        /// The place of its lane, from nought.
        Lane: int
        /// How far to the right.
        Rightwards: float
        /// How far in front.
        Forwards: float
        /// How far above the ears, negative below.
        Upwards: float
        /// How strongly it is seen, from nought to one: strongest as a note begins.
        Shine: float
        /// Where it was a little earlier, the latest first: to the right, in front and above. None, while it stays where it is.
        Trail: (float * float * float) list
    }

/// <summary>
/// The direction the room is seen from.
/// </summary>
type Look =
    {
        /// How far from above it is seen, as an angle: nought at the height of the ears, a right angle from straight above.
        Slope: float
        /// How far the room is turned to the left, as an angle.
        Veer: float
    }

/// <summary>
/// Where a point of the room is on a page. One is the width of the circle of the loudspeakers from its middle.
/// </summary>
type Sight =
    {
        /// How far to the right of the listener.
        Across: float
        /// How far above the listener on the page.
        Up: float
        /// How large a thing there is drawn: one for the listener, more for what is nearer to the eye.
        Near: float
    }

/// <summary>
/// How many voices sound, beside how many this machine can sound.
/// </summary>
type Dial =
    {
        /// How many sound.
        Sounding: int
        /// How many can, or nothing while that is not measured yet.
        Possible: int option
        /// How far the needle stands across its scale, from nought to one.
        Swing: float
    }

/// <summary>
/// What is known of a song when a board is asked for.
/// </summary>
type Told =
    {
        /// The name of the song.
        Title: string
        /// Whether it is sounding.
        State: Transport
        /// The tempo, in beats a minute.
        Speed: float
        /// The output, or nothing while the system has not answered.
        Speakers: Output option
        /// What there is to say.
        Message: string
        /// The parts, in the order of their lanes.
        Parts: string list
        /// What the whole song strikes.
        Strikes: Strike list
        /// The signs of the script and when they sound.
        Sung: Sung list
        /// The stretches of the script that stand for sections, and when those are played.
        Stretches: Stretch list
        /// The parts that have a place.
        Placed: Standing list
        /// The seconds since the parts shown came into view.
        Age: float
        /// The seconds since the song was opened.
        Since: float
        /// How far across the bars the playhead still is on its way back after a stop.
        Return: float
        /// How much of the song is ready to be heard, from nought to one, once it is asked for.
        Readied: float
        /// How loud each channel is, in their order. None, while nothing is measured.
        Measured: Loudness list
        /// The voices.
        Counted: Dial
    }

/// <summary>
/// Everything a face shows beside the script. The window and the text version draw this and add nothing to it.
/// </summary>
type Board =
    {
        /// The song.
        Song: string
        /// Whether it is sounding.
        Transport: Transport
        /// The bar of the playhead, the first being one.
        Bar: int
        /// How many bars the song has. Nought, while that is not known.
        Bars: int
        /// The beat inside the bar, the first being one.
        Beat: int
        /// The tempo, in beats a minute. Nought, while that is not known.
        Tempo: float
        /// Where the playhead stands, as a share of the bars shown.
        Head: float
        /// The first bar shown, counted from one.
        First: int
        /// How strongly the beat is felt: one as it falls, nought by the next. Nought, while nothing sounds.
        Pulse: float
        /// The signs of the script that sound.
        Lit: Lit list
        /// The stretches of the script whose sections are playing, the one that began last being the last.
        Passing: Passing list
        /// How far the script of a song just opened has come into view, from nought to one.
        Opened: float
        /// The parts, in the order the script names them.
        Lanes: Lane list
        /// The output, or nothing while the system has not answered.
        Output: Output option
        /// How loud each channel is, in their order. None, while nothing is measured.
        Loud: Loudness list
        /// The voices.
        Voices: Dial
        /// How far each round that a strike sent out from the loudspeakers has gone, from nought to one, the newest first.
        Rounds: float list
        /// The parts heard from a place of their own, in the order of their lanes. None, while nothing sounds.
        Movers: Mover list
        /// How much of the song is ready, from nought to one, while it is waited for.
        Loading: float option
        /// How far round the sign that something is being done has turned, from nought to one.
        Turn: float
        /// The last thing there is to say, or an empty text.
        Said: string
    }

module Board =

    let beatsInBar = 4

    let barsShown = 2

    let private shown = float (beatsInBar * barsShown)

    let roomTitle = "Positional sound"

    let polyphonyTitle = "Polyphony"

    let voicesUnit = "Voices"

    let nothingPlayed = "Choose a song, or write one and press Play."

    /// <summary>
    /// How much nearer than it is something is drawn.
    /// </summary>
    /// <param name="metres">How far away it is, a metre or more.</param>
    /// <returns>What its distance is multiplied by.</returns>
    let private nearer metres = (1.0 + 0.6 * (1.0 - 1.0 / metres)) / metres

    /// <summary>
    /// How far a spot is from the listener.
    /// </summary>
    /// <param name="spot">The spot.</param>
    /// <returns>The metres.</returns>
    /// <example><code>{ Right = 3.0; Front = 4.0; Above = 0.0 } |> Board.away</code></example>
    let away spot = sqrt (spot.Right * spot.Right + spot.Front * spot.Front + spot.Above * spot.Above)

    /// <summary>
    /// Where a spot is drawn: what is further than a metre is brought in along its own direction, so that it stays beside the circle.
    /// </summary>
    /// <param name="spot">The spot.</param>
    /// <returns>How far to the right, how far in front and how far above.</returns>
    /// <example><code>{ Right = 0.0; Front = 5.0; Above = 0.0 } |> Board.drawn</code></example>
    let drawn spot =
        let nearer = away spot |> max 1.0 |> nearer
        spot.Right * nearer, spot.Front * nearer, spot.Above * nearer

    let behind = { Slope = 20.0 * System.Math.PI / 180.0; Veer = 32.0 * System.Math.PI / 180.0 }

    let overhead = { Slope = System.Math.PI / 2.0; Veer = 0.0 }

    let private eye = 5.0

    /// <summary>
    /// The room turned to the left.
    /// </summary>
    /// <param name="turn">How far, as an angle.</param>
    /// <param name="right">How far to the right of the listener something is.</param>
    /// <param name="front">How far in front.</param>
    /// <returns>How far to the right of the drawing it is, and how far away.</returns>
    let private turnedBy turn (right, front) =
        right * cos turn - front * sin turn, right * sin turn + front * cos turn

    /// <summary>
    /// The room turned to the left by thirty-two degrees, as it is drawn, at which no two loudspeakers of a standard layout cover each other: the listener looks to the far left.
    /// </summary>
    /// <param name="right">How far to the right of the listener something is.</param>
    /// <param name="front">How far in front.</param>
    /// <returns>How far to the right of the drawing it is, and how far away.</returns>
    /// <example><code>(0.0, 1.0) |> Board.turned</code></example>
    let turned (right, front) = (right, front) |> turnedBy behind.Veer

    /// <summary>
    /// Where a point of the room is seen from some direction.
    /// </summary>
    /// <param name="look">The direction.</param>
    /// <param name="right">How far to the right of the listener the point is.</param>
    /// <param name="front">How far in front.</param>
    /// <param name="above">How far above the ears.</param>
    /// <returns>Where it is on the page, and how large.</returns>
    /// <example><code>(0.5, 0.5, 0.7) |> Board.seenFrom Board.overhead</code></example>
    let seenFrom look (right, front, above) =
        let across, away = (right, front) |> turnedBy look.Veer
        let near = eye / (eye + away * cos look.Slope - above * sin look.Slope)

        { Across = across * near
          Up = (away * sin look.Slope + above * cos look.Slope) * near
          Near = near }

    /// <summary>
    /// Where a point of the room is seen, from the right behind the listener and a little from above: the front is far to the left, what is behind the listener is near, and what is overhead stands clear of the circle.
    /// </summary>
    /// <param name="right">How far to the right of the listener it is.</param>
    /// <param name="front">How far in front.</param>
    /// <param name="above">How far above the ears.</param>
    /// <returns>Where it is on the page, and how large.</returns>
    /// <example><code>(0.5, 0.5, 0.7) |> Board.seen</code></example>
    let seen (right, front, above) = (right, front, above) |> seenFrom behind

    /// <summary>
    /// Where the shadow of a spot is drawn, on the floor at the height of the ears.
    /// </summary>
    /// <param name="spot">The spot.</param>
    /// <returns>How far to the right, how far in front and how far above, which is nought.</returns>
    /// <example><code>{ Right = 0.0; Front = 1.0; Above = 2.0 } |> Board.shadow</code></example>
    let shadow spot =
        let right, front, _ = drawn spot
        right, front, 0.0

    /// <summary>
    /// The point of the floor that is seen at a place of the page: the way back of <c>seenFrom</c>.
    /// </summary>
    /// <param name="look">The direction it is seen from.</param>
    /// <param name="across">How far to the right of the listener on the page.</param>
    /// <param name="up">How far above the listener on the page.</param>
    /// <returns>How far to the right and how far in front it is drawn.</returns>
    /// <remarks>A place of the page above the horizon shows no floor. A far point under it is given.</remarks>
    let private floored look (across, up) =
        let high, wide = sin look.Slope, cos look.Slope
        let away = up * eye / (eye * high - up * wide |> max (0.2 * eye * high))
        let aside = across * (eye + away * wide) / eye
        aside * cos look.Veer + away * sin look.Veer, away * cos look.Veer - aside * sin look.Veer

    /// <summary>
    /// The value between two others at which something grows past nought, found by halving.
    /// </summary>
    /// <param name="grown">Gives what grows.</param>
    /// <param name="low">The lower value.</param>
    /// <param name="high">The upper value.</param>
    /// <returns>The value, or the end nearest to it when there is none between them.</returns>
    let private crossing grown low high =
        [ 1..60 ]
        |> List.fold
            (fun (low, high) _ ->
                let middle = (low + high) / 2.0

                match grown middle > 0.0 with
                | true -> low, middle
                | false -> middle, high)
            (low, high)
        |> snd

    /// <summary>
    /// The spot at some height whose shadow is seen at a place of the page.
    /// </summary>
    /// <param name="look">The direction the room is seen from.</param>
    /// <param name="furthest">The furthest it may be from the listener, in metres, and no less than its height.</param>
    /// <param name="above">Its height above the ears, in metres.</param>
    /// <param name="across">How far to the right of the listener on the page.</param>
    /// <param name="up">How far above the listener on the page.</param>
    /// <returns>The spot. What is further is brought in to the furthest there is.</returns>
    /// <remarks>The shadow leads and not the spot itself, for two spots at one height, one near and one far, can be seen at the same place of the page.</remarks>
    /// <example><code>(0.3, 0.2) |> Board.pointed Board.behind 10.0 0.0</code></example>
    let pointed look furthest above (across, up) =
        let right, front = (across, up) |> floored look
        let wanted = sqrt (right * right + front * front)
        let far over = over * nearer (sqrt (over * over + above * above) |> max 1.0)
        let over = crossing (fun over -> far over - wanted) 0.0 (furthest * furthest - above * above |> max 0.0 |> sqrt)
        let share = over / max 1e-9 wanted
        { Right = right * share; Front = front * share; Above = above }

    /// <summary>
    /// A spot lifted, or lowered, until it is seen at a height of the page.
    /// </summary>
    /// <param name="look">The direction the room is seen from, which must not be straight above.</param>
    /// <param name="furthest">The furthest it may be from the listener, in metres.</param>
    /// <param name="up">How far above the listener on the page.</param>
    /// <param name="spot">The spot.</param>
    /// <returns>The spot, over the same place of the floor.</returns>
    /// <example><code>{ Right = 1.0; Front = 0.0; Above = 0.0 } |> Board.lifted Board.behind 10.0 0.9</code></example>
    let lifted look furthest up spot =
        let most = furthest * furthest - spot.Right * spot.Right - spot.Front * spot.Front |> max 0.0 |> sqrt
        { spot with Above = crossing (fun above -> ({ spot with Above = above } |> drawn |> seenFrom look).Up - up) -most most }

    /// <summary>
    /// The outline of the dome over the listener as it is seen from some direction: half a ball that stands on the circle of the ears, with the loudspeakers overhead on it.
    /// </summary>
    /// <param name="look">The direction.</param>
    /// <returns>The points of the outline, in their order round it.</returns>
    /// <remarks>In each direction of the page the outline has the point of the dome that is furthest that way.</remarks>
    /// <example><code>Board.overhead |> Board.domeFrom</code></example>
    let domeFrom look =
        let points =
            List.allPairs [ 0..71 ] [ 0..18 ]
            |> List.map (fun (round, up) ->
                let round, up = float round * System.Math.PI / 36.0, float up * System.Math.PI / 36.0
                seenFrom look (cos up * sin round, cos up * cos round, sin up))

        [ 0..71 ]
        |> List.map (fun way ->
            let way = float way * System.Math.PI / 36.0
            points |> List.maxBy (fun point -> point.Across * sin way + point.Up * cos way))
        |> List.distinct

    let dome = domeFrom behind

    /// <summary>
    /// The parts heard from a place of their own at a beat.
    /// </summary>
    /// <param name="reached">The beat of the playhead.</param>
    /// <param name="told">What is known of the song.</param>
    /// <returns>The parts, in the order of their lanes. None, while nothing sounds.</returns>
    let private movers reached told =
        let mover placed lane =
            let at beat = placed.Way |> Way.at beat
            let spot = at reached
            let right, front, above = drawn spot

            let glow =
                told.Strikes
                |> List.filter (fun strike -> strike.Part = placed.Who && strike.Begins <= reached && strike.Begins + strike.Lasts + 1.0 > reached)
                |> List.fold (fun brightest strike -> reached |> Motion.glow strike.Begins strike.Lasts |> max brightest) 0.0

            { Lane = lane
              Rightwards = right
              Forwards = front
              Upwards = above
              Shine = 0.35 + 0.65 * glow
              Trail =
                [ 1..5 ]
                |> List.map (fun back -> reached - 0.2 * float back |> max placed.FirstBeat |> at)
                |> List.filter ((<>) spot)
                |> List.map drawn }

        match told.State with
        | Starting
        | Stopped -> []
        | Playing ->
            told.Placed
            |> List.filter (fun placed -> placed.FirstBeat <= reached && reached < placed.LastBeat)
            |> List.choose (fun placed -> told.Parts |> List.tryFindIndex ((=) placed.Who) |> Option.map (mover placed))
            |> List.sortBy _.Lane

    /// <summary>
    /// The name of a key, as a script has it.
    /// </summary>
    /// <param name="key">The key, sixty for middle c.</param>
    /// <returns>The name, a black key as a sharp note.</returns>
    let private called key =
        let names = [ "c"; "cs"; "d"; "ds"; "e"; "f"; "fs"; "g"; "gs"; "a"; "as"; "b" ]
        $"{names[key % 12]}{key / 12 - 1}"

    /// <summary>
    /// The lane of one part over the bars shown.
    /// </summary>
    /// <param name="origin">The first beat shown.</param>
    /// <param name="reached">The beat of the playhead.</param>
    /// <param name="told">What is known of the song.</param>
    /// <param name="index">The place of the lane, from nought.</param>
    /// <param name="part">The part.</param>
    /// <returns>The lane.</returns>
    let private lane origin reached told index part =
        let own = told.Strikes |> List.filter (fun strike -> strike.Part = part)
        let keys = own |> List.choose _.Key

        let height =
            match keys with
            | [] -> fun _ -> 0.5
            | _ ->
                let lowest, highest = List.min keys, List.max keys

                fun key ->
                    match key, highest - lowest with
                    | Some sounding, reach when reach > 0 -> float (sounding - lowest) / float reach
                    | Some _, _
                    | None, _ -> 0.5

        let share at = (at - origin) / shown |> max 0.0 |> min 1.0

        let seen from =
            let opening = told.Age |> Motion.eased (0.06 * float (min index 12) + 0.45 * from) 0.4

            match origin > 0.0 with
            | true -> reached - origin |> Motion.eased (0.35 * from) 0.5 |> min opening
            | false -> opening

        let glow strike =
            match told.State with
            | Playing -> reached |> Motion.glow strike.Begins strike.Lasts
            | Starting
            | Stopped -> 0.0

        { Name = part
          Entered = told.Age |> Motion.arrived index
          Blocks =
            own
            |> List.filter (fun strike -> strike.Begins < origin + shown && strike.Begins + strike.Lasts > origin)
            |> List.sortBy _.Begins
            |> List.map (fun strike ->
                { From = share strike.Begins
                  Until = share (strike.Begins + strike.Lasts)
                  Height = height strike.Key
                  Glow = glow strike
                  Seen = seen (share strike.Begins)
                  Called = strike.Key |> Option.map called |> Option.defaultValue "" }) }

    /// <summary>
    /// The notes a lane sounds now.
    /// </summary>
    /// <param name="lane">The lane.</param>
    /// <returns>Their names, each once, or an empty text.</returns>
    /// <example><code>lane |> Board.sounded</code></example>
    let sounded lane =
        lane.Blocks |> List.filter (fun block -> block.Glow > 0.0) |> List.map _.Called |> List.distinct |> String.concat " "

    /// <summary>
    /// The signs of the script that shine at a beat, one for each place however often it is struck.
    /// </summary>
    /// <param name="reached">The beat.</param>
    /// <param name="told">What is known of the song.</param>
    /// <returns>The signs, in the order of the script.</returns>
    let private lit reached told =
        match told.State with
        | Starting
        | Stopped -> []
        | Playing ->
            told.Sung
            |> List.choose (fun sung ->
                match reached |> Motion.glow sung.Struck sung.Held with
                | 0.0 -> None
                | shine ->
                    told.Parts
                    |> List.tryFindIndex (fun part -> part = sung.Voice)
                    |> Option.map (fun lane ->
                        { From = sung.At; Count = sung.Length; Lane = lane; Shine = shine }))
            |> List.groupBy _.From
            |> List.map (fun (_, same) -> same |> List.maxBy _.Shine)
            |> List.sortBy _.From

    /// <summary>
    /// The stretches of the script whose sections are playing at a beat. As one section gives way to the next, both are there for a beat.
    /// </summary>
    /// <param name="reached">The beat.</param>
    /// <param name="told">What is known of the song.</param>
    /// <returns>The stretches, the one that began last being the last.</returns>
    let private passing reached told =
        match told.State with
        | Starting
        | Stopped -> []
        | Playing ->
            told.Stretches
            |> List.filter (fun stretch -> reached >= stretch.Enters && reached < stretch.Enters + stretch.Stays + 1.0)
            |> List.sortBy _.Enters
            |> List.map (fun stretch ->
                { FirstSign = stretch.Written
                  Signs = stretch.Reach
                  Gone = (reached - stretch.Enters) / stretch.Stays |> min 1.0
                  Strength =
                    (reached |> Motion.eased stretch.Enters 1.0)
                    * (1.0 - (reached |> Motion.eased (stretch.Enters + stretch.Stays) 1.0)) })

    /// <summary>
    /// What a face shows at one beat of a song. The bars turn like a page: the playhead crosses them, then the next follow.
    /// </summary>
    /// <param name="told">What is known of the song.</param>
    /// <param name="beat">The beat reached. Past the end of the song, the end is shown.</param>
    /// <returns>The board.</returns>
    /// <remarks>Everything that moves is worked out here from the beat and the age, so both faces move alike.</remarks>
    /// <example><code>0.0 |> Board.at told</code></example>
    let at told beat =
        let ends = told.Strikes |> List.fold (fun last strike -> max last (strike.Begins + strike.Lasts)) 0.0

        let reached =
            match ends > 0.0 with
            | true -> beat |> min (ends - 0.000001) |> max 0.0
            | false -> 0.0

        let origin = floor (reached / shown) * shown
        let whole = int (floor reached)

        { Song = told.Title
          Transport = told.State
          Bar = whole / beatsInBar + 1
          Bars = int (ceil (ends / float beatsInBar - 0.000001))
          Beat = whole % beatsInBar + 1
          Tempo = told.Speed
          Head = (reached - origin) / shown |> max told.Return
          First = int origin / beatsInBar + 1
          Pulse =
            match told.State with
            | Playing -> 1.0 - Motion.eased (floor reached) 1.0 reached
            | Starting
            | Stopped -> 0.0
          Lit = lit reached told
          Passing = passing reached told
          Opened = told.Since |> Motion.eased 0.0 0.7
          Lanes = told.Parts |> List.mapi (lane origin reached told)
          Output = told.Speakers
          Voices = told.Counted
          Loud =
            match told.State with
            | Playing -> told.Measured
            | Starting
            | Stopped -> []
          Rounds =
            match told.State with
            | Playing ->
                told.Strikes
                |> List.map (fun strike -> reached - strike.Begins)
                |> List.filter (fun gone -> gone >= 0.0 && gone < 1.0)
                |> List.distinct
                |> List.sort
            | Starting
            | Stopped -> []
          Movers = movers reached told
          Loading =
            match told.State with
            | Starting -> Some told.Readied
            | Playing
            | Stopped -> None
          Turn = told.Since - floor told.Since
          Said =
            match told.State, told.Message, told.Readied > 0.0 with
            | Starting, "", false -> "Reading the song"
            | Starting, "", true -> "Making the sounds of its instruments"
            | _, message, _ -> message }

    /// <summary>
    /// Whether the song is sounding, in a word.
    /// </summary>
    /// <param name="board">The board.</param>
    /// <returns>The word.</returns>
    /// <example><code>board |> Board.state</code></example>
    let state board =
        match board.Transport with
        | Stopped -> "Stopped"
        | Starting -> "Loading"
        | Playing -> "Playing"

    /// <summary>
    /// How much of the song is ready, in figures.
    /// </summary>
    /// <param name="board">The board.</param>
    /// <returns>The figures. Empty, while no song is waited for.</returns>
    /// <example><code>board |> Board.loaded</code></example>
    let loaded board =
        board.Loading
        |> Option.map (fun share -> $"{int (100.0 * share)}%%")
        |> Option.defaultValue ""

    /// <summary>
    /// Where the song stands: the bar, the beat and the tempo, as far as they are known.
    /// </summary>
    /// <param name="board">The board.</param>
    /// <returns>The sentence. Empty, while no song is known.</returns>
    /// <example><code>board |> Board.position</code></example>
    let position board =
        let bar =
            match board.Bars with
            | 0 -> []
            | bars -> [ $"Bar {board.Bar} of {bars}"; $"Beat {board.Beat}" ]

        let tempo =
            match board.Tempo > 0.0 with
            | true -> [ string (round board.Tempo) + " bpm" ]
            | false -> []

        bar @ tempo |> String.concat "   "

    /// <summary>
    /// The name of a channel, by where it stands about the listener.
    /// </summary>
    /// <param name="mark">The channel.</param>
    /// <returns>The name. A channel without a place has its number.</returns>
    /// <example><code>{ Channel = 0; Where = Low } |> Board.channel</code></example>
    let channel mark =
        match mark.Where with
        | Low -> "Low"
        | Unstated -> $"Channel {mark.Channel + 1}"
        | At(right, front, lift) ->
            let place =
                match right < -0.1, right > 0.1, front > 0.15, front < -0.15 with
                | false, false, _, false -> "Centre"
                | false, false, _, true -> "Rear centre"
                | true, _, true, _ -> "Front left"
                | true, _, _, true -> "Rear left"
                | true, _, false, false -> "Side left"
                | false, true, true, _ -> "Front right"
                | false, true, _, true -> "Rear right"
                | false, true, false, false -> "Side right"

            match lift > 0.25 with
            | true -> "High " + place.ToLowerInvariant()
            | false -> place

    let noOutput = "No audio output was found."

    /// <summary>
    /// The format the output takes: its frequency, its samples and the bits a second of all its channels.
    /// </summary>
    /// <param name="output">The output.</param>
    /// <returns>The sentence.</returns>
    /// <example><code>{ Channels = []; Rate = 48000; Bits = 32; Floating = true } |> Board.format</code></example>
    let format output =
        let tenths = output.Rate / 100

        let frequency =
            match tenths % 10 with
            | 0 -> $"{tenths / 10} kHz"
            | rest -> $"{tenths / 10}.{rest} kHz"

        let sample =
            match output.Floating with
            | true -> $"{output.Bits}-bit float"
            | false -> $"{output.Bits}-bit"

        let speed =
            match output.Speed with
            | 0L -> []
            | bits -> [ $"{bits / 1000L} kbit/s" ]

        frequency :: sample :: speed |> String.concat "   "

    /// <summary>
    /// What the sound goes to: the device and its chip, as far as the system names them.
    /// </summary>
    /// <param name="output">The output.</param>
    /// <returns>The words. Empty, when the system names neither.</returns>
    /// <example><code>output |> Board.device</code></example>
    let device output =
        [ output.Device; output.Hardware ] |> List.filter ((<>) "") |> String.concat "   "

    let private quietest = -60.0

    /// <summary>
    /// A level as a share of the decibels shown.
    /// </summary>
    /// <param name="level">The level, in decibels under full scale.</param>
    /// <returns>The share: nought at 60 dB under full scale and below it, one at full scale and above.</returns>
    /// <example><code>-30.0 |> Board.share</code></example>
    let share level = 1.0 - level / quietest |> max 0.0 |> min 1.0

    /// <summary>
    /// How loud the channel of a mark is.
    /// </summary>
    /// <param name="board">The board.</param>
    /// <param name="mark">The channel.</param>
    /// <returns>Its loudness, or nothing while it is not measured.</returns>
    /// <example><code>{ Channel = 0; Where = Low } |> Board.loudness board</code></example>
    let loudness board mark = board.Loud |> List.tryItem mark.Channel

    /// <summary>
    /// Where a level that was the highest stands some time later.
    /// </summary>
    /// <param name="gone">The seconds since it was measured.</param>
    /// <param name="share">The level, as a share.</param>
    /// <returns>The share: the same for a second, and then falling, down to nought.</returns>
    /// <example><code>0.8 |> Board.fallen 1.5</code></example>
    let fallen gone share = share - 0.7 * max 0.0 (gone - 1.0) |> max 0.0

    /// <summary>
    /// The bar of a level, as a row of cells.
    /// </summary>
    /// <param name="cells">How many cells the bar has.</param>
    /// <param name="loud">How loud the channel is.</param>
    /// <returns>How many cells shine from the left, and the cell the highest level of late stands on, if it stands on one.</returns>
    /// <example><code>{ Share = 0.5; Held = 0.75; Peak = -15.0 } |> Board.metered 20</code></example>
    let metered cells loud =
        let reached share = share * float cells |> round |> int |> min cells

        match reached loud.Held with
        | 0 -> reached loud.Share, None
        | held -> reached loud.Share, Some(held - 1)

    let warm = share -12.0

    let hot = share -3.0

    /// <summary>
    /// Where in the room the sound is, by how loud the loudspeakers about the listener are.
    /// </summary>
    /// <param name="board">The board.</param>
    /// <returns>How far to the right, to the front and above it is, each from minus one to one, and how loud it is as a share. Nothing, while no loudspeaker with a place is heard.</returns>
    /// <remarks>Every loudspeaker draws the sound towards itself by the power of its level. The same level on all of them leaves it with the listener.</remarks>
    /// <example><code>board |> Board.gathered</code></example>
    let gathered board =
        let pulls =
            board.Output
            |> Option.map _.Channels
            |> Option.defaultValue []
            |> List.choose (fun mark ->
                match mark.Where, loudness board mark with
                | At(right, front, above), Some loud when loud.Share > 0.0 -> Some((right, front, above), loud.Share, 10.0 ** ((1.0 - loud.Share) * quietest / 10.0))
                | At _, _
                | Low, _
                | Unstated, _ -> None)

        match pulls |> List.sumBy (fun (_, _, power) -> power) with
        | 0.0 -> None
        | whole ->
            Some(
                (pulls |> List.sumBy (fun ((right, _, _), _, power) -> right * power / whole),
                 pulls |> List.sumBy (fun ((_, front, _), _, power) -> front * power / whole),
                 pulls |> List.sumBy (fun ((_, _, above), _, power) -> above * power / whole)),
                pulls |> List.map (fun (_, share, _) -> share) |> List.max
            )

    /// <summary>
    /// Where a number of voices stands on the scale of their dial.
    /// </summary>
    /// <param name="possible">How many can sound.</param>
    /// <param name="sounding">The number.</param>
    /// <returns>From nought at the left end to one at the right end.</returns>
    /// <remarks>The scale is wide at its low end, where songs are, and narrow at its high end.</remarks>
    /// <example><code>25 |> Board.swung 100</code></example>
    let swung possible sounding =
        float sounding / float (max 1 possible) |> max 0.0 |> min 1.0 |> sqrt

    let strained = swung 100 75

    /// <summary>
    /// The numbers written along the scale of the voices.
    /// </summary>
    /// <param name="dial">The dial.</param>
    /// <returns>Each number and where it stands, none closer to the one before it than its letters need. Only nought, while it is not known how many can sound.</returns>
    /// <example><code>{ Sounding = 0; Possible = Some 200; Swing = 0.0 } |> Board.marks</code></example>
    let marks dial =
        let possible = dial.Possible |> Option.defaultValue 0

        [ 10; 20; 50; 100; 200; 500; 1000; 2000; 5000 ]
        |> List.filter (fun mark -> mark <= possible)
        |> List.map (fun mark -> mark, swung possible mark)
        |> List.fold
            (fun written (mark, place) ->
                match written with
                | (_, last) :: _ when place - last < 0.15 -> written
                | _ -> (mark, place) :: written)
            [ 0, 0.0 ]
        |> List.rev

    /// <summary>
    /// The voices in words.
    /// </summary>
    /// <param name="dial">The dial.</param>
    /// <returns>How many sound, of how many.</returns>
    /// <example><code>{ Sounding = 12; Possible = Some 200; Swing = 0.2 } |> Board.voices</code></example>
    let voices dial =
        match dial.Possible with
        | None -> "measuring"
        | Some possible -> $"{dial.Sounding} of {possible}"

    /// <summary>
    /// The peak of a channel in words.
    /// </summary>
    /// <param name="loud">How loud it is.</param>
    /// <returns>The decibels under full scale.</returns>
    /// <example><code>{ Share = 0.8; Held = 0.8; Peak = -12.0 } |> Board.peak</code></example>
    let peak loud =
        match loud.Peak <= -119.5 with
        | true -> "-∞ dB"
        | false -> $"{int (round loud.Peak)} dB"

    /// <summary>
    /// The levels of an output with more channels than can be named, in as many bars as there are places for: when the places are fewer than the channels, neighbours share a bar, which shows the loudest of them.
    /// </summary>
    /// <param name="places">How many bars there is room for.</param>
    /// <param name="board">The board.</param>
    /// <returns>How many channels each bar stands for, and the level of each bar, or nothing while it is not measured.</returns>
    /// <example><code>board |> Board.crowded 40</code></example>
    let crowded places board =
        let channels = board.Output |> Option.map _.Channels |> Option.defaultValue []
        let room = max 1 places
        let each = (List.length channels + room - 1) / room |> max 1

        let loudest marks =
            marks
            |> List.choose (loudness board)
            |> List.fold
                (fun most loud ->
                    match most with
                    | None -> Some loud
                    | Some known ->
                        Some
                            { Share = max known.Share loud.Share
                              Held = max known.Held loud.Held
                              Peak = max known.Peak loud.Peak })
                None

        each, channels |> List.chunkBySize each |> List.map loudest

    /// <summary>
    /// How many channels there are and how loud the loudest is, for an output with more channels than can be named.
    /// </summary>
    /// <param name="each">How many channels a bar stands for.</param>
    /// <param name="board">The board.</param>
    /// <returns>The sentence.</returns>
    /// <example><code>board |> Board.crowd 1</code></example>
    let crowd each board =
        let count = board.Output |> Option.map (_.Channels >> List.length) |> Option.defaultValue 0

        let loudest =
            match board |> crowded 1 |> snd with
            | [ Some loud ] -> [ $"loudest {peak loud}" ]
            | _ -> []

        let shared =
            match each with
            | 1 -> []
            | _ -> [ $"{each} to a bar" ]

        [ $"{count} channels" ] @ loudest @ shared |> String.concat "   "
