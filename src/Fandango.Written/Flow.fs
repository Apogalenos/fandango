namespace Fandango

open System
open Fonia
open Fonia.Music
open Fandango.Kernel

/// <summary>
/// Why a movement cannot be played: each case names the verb and what was refused.
/// </summary>
type FlowRefusal =
    | LastsNoBar of verb: string * given: int
    | DoesNotRise of from: float * until: float
    | DoesNotFall of from: float * until: float
    | ValueNotUsable of verb: string * given: float
    | PlaceNotUsable of verb: string
    | NoPlaces of verb: string

/// <summary>
/// One leg of a movement: a value kept, or a straight move from one value to another over a number of bars.
/// </summary>
type Leg<[<Measure>] 'u> =
    | Kept of float<'u>
    | Moved of from: float<'u> * until: float<'u> * bars: int

/// <summary>
/// A movement of one control over bars, counted from the moment the music that carries it begins; its last value stays. Or every fault found in making it.
/// </summary>
type Sweep<[<Measure>] 'u> = private Sweep of Result<Leg<'u> list, FlowRefusal list>

module Flow =

    /// <summary>
    /// The faults of a leg's values and of its length.
    /// </summary>
    /// <param name="verb">The verb that makes the leg.</param>
    /// <param name="values">The values it was given, without their unit.</param>
    /// <param name="bars">The bars it was given.</param>
    /// <returns>A fault for each value that is not a finite number, and one for a length below one bar.</returns>
    let private unusable verb values bars =
        let values = values |> List.filter (Double.IsFinite >> not) |> List.map (fun value -> ValueNotUsable(verb, value))

        match bars < 1 with
        | true -> values @ [ LastsNoBar(verb, bars) ]
        | false -> values

    /// <summary>
    /// Legs as a movement, or as the faults found in them.
    /// </summary>
    /// <param name="faults">The faults found.</param>
    /// <param name="legs">The legs, in order.</param>
    /// <returns>The movement.</returns>
    let private made faults legs =
        match faults with
        | [] -> Sweep(Ok legs)
        | _ -> Sweep(Error faults)

    /// <summary>
    /// The fault of a move that should go up and does not.
    /// </summary>
    /// <param name="from">The value it starts at.</param>
    /// <param name="until">The value it ends at.</param>
    /// <returns>The fault, or nothing; a value that is not a number has a fault of its own.</returns>
    let private notRising from until =
        match from >= until with
        | true -> [ DoesNotRise(from, until) ]
        | false -> []

    /// <summary>
    /// The fault of a move that should go down and does not.
    /// </summary>
    /// <param name="from">The value it starts at.</param>
    /// <param name="until">The value it ends at.</param>
    /// <returns>The fault, or nothing; a value that is not a number has a fault of its own.</returns>
    let private notFalling from until =
        match from <= until with
        | true -> [ DoesNotFall(from, until) ]
        | false -> []

    /// <summary>
    /// A control that climbs evenly from one value to a higher one over a number of bars, then stays there.
    /// </summary>
    /// <param name="from">The value it starts at.</param>
    /// <param name="until">The value it reaches.</param>
    /// <param name="bars">The bars it takes.</param>
    /// <returns>The movement, or its faults: a value that is not a finite number, less than one bar, or a move that does not climb.</returns>
    /// <example><code>16&lt;bar&gt; |> Flow.rise 350.0&lt;Hz&gt; 2000.0&lt;Hz&gt;</code></example>
    let rise from until bars =
        let count = Units.barsOf bars

        made
            (unusable "Flow.rise" [ float from; float until ] count @ notRising (float from) (float until))
            [ Moved(from, until, count) ]

    /// <summary>
    /// A control that comes down evenly from one value to a lower one over a number of bars, then stays there.
    /// </summary>
    /// <param name="from">The value it starts at.</param>
    /// <param name="until">The value it reaches.</param>
    /// <param name="bars">The bars it takes.</param>
    /// <returns>The movement, or its faults: a value that is not a finite number, less than one bar, or a move that does not come down.</returns>
    /// <example><code>4&lt;bar&gt; |> Flow.fall 2600.0&lt;Hz&gt; 250.0&lt;Hz&gt;</code></example>
    let fall from until bars =
        let count = Units.barsOf bars

        made
            (unusable "Flow.fall" [ float from; float until ] count @ notFalling (float from) (float until))
            [ Moved(from, until, count) ]

    /// <summary>
    /// A control kept at one value.
    /// </summary>
    /// <param name="value">The value.</param>
    /// <returns>The movement, or the fault of a value that is not a finite number.</returns>
    /// <example><code>240.0&lt;Hz&gt; |> Flow.hold</code></example>
    let hold value =
        made (unusable "Flow.hold" [ float value ] 1) [ Kept value ]

    /// <summary>
    /// The value a leg ends at.
    /// </summary>
    /// <param name="leg">The leg.</param>
    /// <returns>The value.</returns>
    let private ending leg =
        match leg with
        | Kept value -> value
        | Moved(_, until, _) -> until

    /// <summary>
    /// A movement that, once it has arrived, comes down evenly to a lower value over a number of bars, then stays there.
    /// </summary>
    /// <param name="until">The value it comes down to.</param>
    /// <param name="bars">The bars the way down takes.</param>
    /// <param name="sweep">The movement before it.</param>
    /// <returns>The longer movement, or every fault of both.</returns>
    /// <remarks>A value kept by <c>Flow.hold</c> has no length, so a fall after it begins at once.</remarks>
    /// <example><code>8&lt;bar&gt; |> Flow.rise 1800.0&lt;Hz&gt; 2700.0&lt;Hz&gt; |> Flow.thenFall 1040.0&lt;Hz&gt; 4&lt;bar&gt;</code></example>
    let thenFall until bars sweep =
        let (Sweep outcome) = sweep
        let count = Units.barsOf bars
        let own = unusable "Flow.thenFall" [ float until ] count

        match outcome with
        | Error faults -> Sweep(Error(faults @ own))
        | Ok legs ->
            let from = legs |> List.last |> ending
            made (own @ notFalling (float from) (float until)) (legs @ [ Moved(from, until, count) ])

    /// <summary>
    /// The beats a leg lasts.
    /// </summary>
    /// <param name="leg">The leg.</param>
    /// <returns>The beats, none for a value kept.</returns>
    let private beatsOf leg =
        match leg with
        | Kept _ -> Rational.zero
        | Moved(_, _, bars) -> Time.ofBars (Time.ofInt bars)

    /// <summary>
    /// A leg as what Fonia does to a control.
    /// </summary>
    /// <param name="port">The control.</param>
    /// <param name="leg">The leg.</param>
    /// <returns>The act.</returns>
    let private act port leg =
        match leg with
        | Kept value -> Steer.set port value
        | Moved(from, until, _) ->
            let (Rational.Fraction(beats, parts)) = beatsOf leg
            Steer.towards port (Fonia.Flow.between from until |> Fonia.Flow.lastingBeats (float beats / float parts * 1.0<beat>))

    /// <summary>
    /// A movement as acts on a control, each at its exact beat from the start of the music that carries it.
    /// </summary>
    /// <param name="port">The control.</param>
    /// <param name="sweep">The movement.</param>
    /// <returns>The beats and the acts in order, or every fault of the movement.</returns>
    let internal acts port sweep =
        let (Sweep outcome) = sweep

        outcome
        |> Result.map (fun legs ->
            let starts = legs |> List.scan (fun at leg -> Rational.add at (beatsOf leg)) Rational.zero
            List.zip (starts |> List.truncate (List.length legs)) (legs |> List.map (act port)))
