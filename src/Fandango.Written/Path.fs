namespace Fandango

open System
open Fonia
open Fonia.Music
open Fandango.Kernel

/// <summary>
/// A way through places, counted from the moment the music that takes it begins, or every fault found in making it.
/// </summary>
type Path = private Path of Result<Voyage, FlowRefusal list>

module Place =

    let left = { Right = -1.0; Front = 0.0; Above = 0.0 }

    let right = { Right = 1.0; Front = 0.0; Above = 0.0 }

    let near = { Right = 0.0; Front = 1.0; Above = 0.0 }

    let far = { Right = 0.0; Front = 5.0; Above = 0.0 }

    let behind = { Right = 0.0; Front = -1.0; Above = 0.0 }

    let behindAbove = { Right = 0.0; Front = -0.8; Above = 0.6 }

    /// <summary>
    /// A place in a direction and at a distance.
    /// </summary>
    /// <param name="direction">The direction, clockwise as on a clock seen from above: 0 is in front, 90 to the right, 180 behind, 270 to the left.</param>
    /// <param name="distance">How far away it is.</param>
    /// <returns>The place, at the height of the ears.</returns>
    /// <remarks>A sound is at its loudest from one metre and nearer.</remarks>
    /// <example><code>". x . x" |> Hits.on sound |> Part.at (Place.at 60.0&lt;degree&gt; 2.5&lt;metre&gt;)</code></example>
    let at direction distance =
        let turned = Units.degreesOf direction * Math.PI / 180.0
        let metres = Units.metresOf distance

        { Right = metres * sin turned
          Front = metres * cos turned
          Above = 0.0 }

    /// <summary>
    /// A place higher up.
    /// </summary>
    /// <param name="height">How much higher, negative for lower.</param>
    /// <param name="place">The place.</param>
    /// <returns>The place, as far away over the floor as it was.</returns>
    /// <example><code>Place.at 200.0&lt;degree&gt; 1.5&lt;metre&gt; |> Place.raised 1.0&lt;metre&gt;</code></example>
    let raised height place = { place with Above = place.Above + Units.metresOf height }

    /// <summary>
    /// The faults of the places a verb is given.
    /// </summary>
    /// <param name="verb">The verb.</param>
    /// <param name="places">The places.</param>
    /// <returns>A fault when one of them is not within a kilometre of the listener.</returns>
    let internal unusable verb places =
        let within metres = Double.IsFinite metres && abs metres <= 1000.0

        match places |> List.forall (fun place -> within place.Right && within place.Front && within place.Above) with
        | true -> []
        | false -> [ PlaceNotUsable verb ]

module Path =

    /// <summary>
    /// A stretch of a way, or every fault of what it is made from.
    /// </summary>
    /// <param name="verb">The verb.</param>
    /// <param name="places">The places it is given.</param>
    /// <param name="bars">The bars it is given.</param>
    /// <param name="make">Makes the stretch from its length in beats.</param>
    /// <returns>The stretch, or its faults.</returns>
    let private stretch verb places bars make =
        let count = Units.barsOf bars

        let short =
            match count < 1 with
            | true -> [ LastsNoBar(verb, count) ]
            | false -> []

        match Place.unusable verb places @ short with
        | [] -> Ok(make (Time.ofBars (Time.ofInt count)))
        | faults -> Error faults

    /// <summary>
    /// A way changed inside its repetition, so that what goes on for ever still does.
    /// </summary>
    /// <param name="change">Changes the voyage.</param>
    /// <param name="path">The way.</param>
    /// <returns>The changed way, or the faults it had.</returns>
    let private changed change path =
        let (Path found) = path

        found
        |> Result.map (fun voyage ->
            match voyage with
            | Repeating inner -> Repeating(change inner)
            | Staying _
            | Crossing _
            | Turning _
            | Following _
            | Felt _
            | Reversed _ -> change voyage)
        |> Path

    /// <summary>
    /// A straight way from one place to another over a number of bars. The music stays where it ends.
    /// </summary>
    /// <param name="start">The place it begins at.</param>
    /// <param name="finish">The place it ends at.</param>
    /// <param name="bars">The bars it takes.</param>
    /// <returns>The way, or its faults.</returns>
    /// <example><code>Path.line Place.far Place.near 16&lt;bar&gt;</code></example>
    let line start finish bars =
        stretch "Path.line" [ start; finish ] bars (fun beats -> Crossing(start, finish, beats)) |> Path

    /// <summary>
    /// A way round the listener, again and again, clockwise as seen from above.
    /// </summary>
    /// <param name="start">The place it begins at, which says how far away it goes round and how high.</param>
    /// <param name="bars">The bars one round takes.</param>
    /// <returns>The way, or its faults.</returns>
    /// <example><code>Path.round (Place.at 90.0&lt;degree&gt; 3.0&lt;metre&gt;) 8&lt;bar&gt;</code></example>
    let round start bars =
        stretch "Path.round" [ start ] bars (fun beats -> Repeating(Turning({ Right = 0.0; Front = 0.0; Above = 0.0 }, start, beats))) |> Path

    /// <summary>
    /// A way that goes on, straight from where it ended to another place.
    /// </summary>
    /// <param name="place">The next place.</param>
    /// <param name="bars">The bars it takes to get there.</param>
    /// <param name="path">The way so far. Of one that goes on for ever, one round is taken.</param>
    /// <returns>The longer way, or every fault of both.</returns>
    /// <example><code>Path.line Place.far Place.left 4&lt;bar&gt; |> Path.thenTo Place.near 1&lt;bar&gt;</code></example>
    let thenTo place bars path =
        let (Path before) = path

        match before, stretch "Path.thenTo" [ place ] bars id with
        | Ok voyage, Ok beats ->
            let once =
                match voyage with
                | Repeating inner -> inner
                | Staying _
                | Crossing _
                | Turning _
                | Following _
                | Felt _
                | Reversed _ -> voyage

            Path(Ok(Following(once, Crossing(once |> Voyage.at (Voyage.lasting once), place, beats))))
        | Error faults, Ok _
        | Ok _, Error faults -> Path(Error faults)
        | Error faults, Error more -> Path(Error(faults @ more))

    /// <summary>
    /// A way that begins again each time it ends.
    /// </summary>
    /// <param name="path">The way.</param>
    /// <returns>The way, for ever.</returns>
    /// <remarks>It jumps from its last place to its first, unless they are the same.</remarks>
    /// <example><code>Path.line Place.left Place.right 1&lt;bar&gt; |> Path.thenTo Place.left 1&lt;bar&gt; |> Path.again</code></example>
    let again path =
        let (Path found) = path |> changed id

        found
        |> Result.map (fun voyage ->
            match voyage with
            | Repeating _ -> voyage
            | Staying _
            | Crossing _
            | Turning _
            | Following _
            | Felt _
            | Reversed _ -> Repeating voyage)
        |> Path

    /// <summary>
    /// A way taken from its end to its start.
    /// </summary>
    /// <param name="path">The way.</param>
    /// <returns>The way through the same places, the last one first.</returns>
    /// <example><code>Path.round Place.left 2&lt;bar&gt; |> Path.backwards</code></example>
    let backwards path = path |> changed Reversed

    /// <summary>
    /// A way that starts gently and stops gently.
    /// </summary>
    /// <param name="path">The way so far, taken as one movement.</param>
    /// <returns>The way through the same places in the same time.</returns>
    /// <example><code>Path.line Place.far Place.near 4&lt;bar&gt; |> Path.smoothly</code></example>
    let smoothly path = path |> changed (fun voyage -> Felt(Smooth, voyage))

    /// <summary>
    /// A way that starts slowly and goes faster and faster.
    /// </summary>
    /// <param name="path">The way so far, taken as one movement.</param>
    /// <returns>The way through the same places in the same time.</returns>
    /// <example><code>Path.line Place.far Place.near 4&lt;bar&gt; |> Path.speedingUp</code></example>
    let speedingUp path = path |> changed (fun voyage -> Felt(SpeedingUp, voyage))

    /// <summary>
    /// A way that starts fast and goes slower and slower.
    /// </summary>
    /// <param name="path">The way so far, taken as one movement.</param>
    /// <returns>The way through the same places in the same time.</returns>
    /// <example><code>Path.line Place.far Place.near 4&lt;bar&gt; |> Path.slowingDown</code></example>
    let slowingDown path = path |> changed (fun voyage -> Felt(SlowingDown, voyage))

    /// <summary>
    /// A way that goes past its end, comes back and settles there.
    /// </summary>
    /// <param name="path">The way so far, taken as one movement.</param>
    /// <returns>The way, over in the same time.</returns>
    /// <example><code>Path.line Place.far Place.near 4&lt;bar&gt; |> Path.bouncing</code></example>
    let bouncing path = path |> changed (fun voyage -> Felt(Bouncing, voyage))

    /// <summary>
    /// The voyage a way is, or its faults.
    /// </summary>
    /// <param name="path">The way.</param>
    /// <returns>The voyage, or every fault.</returns>
    let internal voyage path =
        let (Path found) = path
        found
