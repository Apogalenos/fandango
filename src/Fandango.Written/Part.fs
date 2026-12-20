namespace Fandango

open Fonia.Music
open Fandango.Kernel

/// <summary>
/// A part of a piece: music that repeats, or every fault found in making it. A part is a value, equal to another part made the same way.
/// </summary>
type Part = private Part of Result<Pattern<Strike>, PartFault list>

module Part =

    /// <summary>
    /// A part that can be played.
    /// </summary>
    /// <param name="pattern">The pattern it plays.</param>
    /// <returns>The part.</returns>
    let internal made pattern = Part(Ok pattern)

    /// <summary>
    /// A part that cannot be played.
    /// </summary>
    /// <param name="faults">Every fault found.</param>
    /// <returns>The part.</returns>
    let internal failed faults = Part(Error faults)

    /// <summary>
    /// Tells a part that can be played from one that has faults.
    /// </summary>
    /// <param name="part">The part.</param>
    /// <returns>Its pattern, or every fault it carries.</returns>
    /// <example><code>[ A3; E4 ] |> Notes.on sound |> function Part.Playable _ -> "plays" | Part.Faulty _ -> "faulty"</code></example>
    let (|Playable|Faulty|) part =
        let (Part outcome) = part

        match outcome with
        | Ok pattern -> Playable pattern
        | Error faults -> Faulty faults

    /// <summary>
    /// The patterns of parts joined, or every fault of all of them together.
    /// </summary>
    /// <param name="verb">The verb that joins them.</param>
    /// <param name="parts">The parts.</param>
    /// <returns>The patterns in order, or the faults of every part in order.</returns>
    let internal joined verb parts =
        let found =
            parts
            |> List.collect (fun part ->
                match part with
                | Faulty faults -> faults
                | Playable _ -> [])

        let patterns =
            parts
            |> List.choose (fun part ->
                match part with
                | Playable pattern -> Some pattern
                | Faulty _ -> None)

        match parts, found with
        | [], _ -> Error [ NothingToPlay verb ]
        | _, [] -> Ok patterns
        | _, _ -> Error found

    /// <summary>
    /// A kernel refusal as the fault of a verb.
    /// </summary>
    /// <param name="verb">The verb.</param>
    /// <param name="outcome">The kernel's answer.</param>
    /// <returns>The same answer with the fault named after the verb.</returns>
    let internal refused verb outcome =
        outcome |> Result.mapError (fun fault -> [ Refused(verb, fault) ])

    /// <summary>
    /// A part from an answer that is a pattern or faults.
    /// </summary>
    /// <param name="outcome">The answer.</param>
    /// <returns>The part.</returns>
    let internal ofResult outcome =
        match outcome with
        | Ok pattern -> made pattern
        | Error faults -> failed faults

    /// <summary>
    /// A part changed by a function, unless its own argument was refused; faults of the argument and of the part are kept together.
    /// </summary>
    /// <param name="own">The faults found in the verb's own arguments.</param>
    /// <param name="change">The change to make to a pattern that can be played.</param>
    /// <param name="part">The part.</param>
    /// <returns>The changed part, or a part with every fault.</returns>
    let internal guarded own change part =
        match own, part with
        | [], Playable pattern -> ofResult (change pattern)
        | [], Faulty faults -> failed faults
        | _, Playable _ -> failed own
        | _, Faulty faults -> failed (own @ faults)

    /// <summary>
    /// The fault of a bar count below one, as a list for the verbs to join.
    /// </summary>
    /// <param name="verb">The verb.</param>
    /// <param name="count">The count.</param>
    /// <returns>Nothing when the count is fine, otherwise the one fault.</returns>
    let internal barsFault verb count =
        match count < 1 with
        | true -> [ BarsBelowOne(verb, count) ]
        | false -> []

    /// <summary>
    /// How far a count of steps reaches, in beats, when a step is the part's own grid.
    /// </summary>
    /// <param name="verb">The verb.</param>
    /// <param name="steps">The count of steps.</param>
    /// <param name="pattern">The part's pattern.</param>
    /// <returns>The distance, or the fault when the part has no step to count in.</returns>
    let private reach verb steps pattern =
        match Pattern.grid pattern with
        | Some(Length.Duration step) -> Ok(Rational.multiply (Time.ofInt steps) step)
        | None -> Error [ NoStepToCountIn verb ]

    /// <summary>
    /// A part that starts at a bar, counted from one, and goes on from there without restarting its figure.
    /// </summary>
    /// <param name="bars">The bar it starts at; one changes nothing.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or a fault when the bar is below one.</returns>
    /// <example><code>[ A3; E4; C4; A4 ] |> Notes.on sound |> Part.from 4&lt;bar&gt;</code></example>
    let from bars part =
        let count = Units.barsOf bars

        part
        |> guarded (barsFault "Part.from" count) (fun pattern ->
            Ok(Pattern.gated (Time.ofBars (Time.ofInt (count - 1))) None pattern))

    /// <summary>
    /// A part moved later by beats, or earlier when negative; the figure goes on round the cycle, so nothing is lost.
    /// </summary>
    /// <param name="beats">The beats, to a millionth of a beat.</param>
    /// <param name="part">The part.</param>
    /// <returns>The moved part, or a fault when the beats cannot be used.</returns>
    /// <example><code>[ A3; E4; C4; A4 ] |> Notes.on sound |> Part.shift 0.5&lt;beat&gt;</code></example>
    let shift beats part =
        let given = Units.beatsOf beats

        match Units.exactBeats given with
        | None -> part |> guarded [ BeatsNotUsable given ] Ok
        | Some distance -> part |> guarded [] (fun pattern -> Pattern.shifted distance pattern |> refused "Part.shift")

    /// <summary>
    /// A part rotated inside its own cycle by steps of its own grid: what was at the start comes later and what runs off the end comes round to the start.
    /// </summary>
    /// <param name="steps">The steps to turn by.</param>
    /// <param name="part">The part.</param>
    /// <returns>The turned part, or a fault when the part has no step to count in.</returns>
    /// <example><code>sound |> Hits.evenly 5&lt;hit&gt; 16&lt;step&gt; |> Part.turn 2&lt;step&gt;</code></example>
    let turn steps part =
        let count = Units.stepsOf steps

        part
        |> guarded [] (fun pattern ->
            reach "Part.turn" count pattern
            |> Result.bind (fun distance ->
                Pattern.withinCycle (Pattern.turned distance) pattern |> refused "Part.turn"))

    /// <summary>
    /// A part that slips later by steps of its own grid at every given number of bars.
    /// </summary>
    /// <param name="steps">The steps it slips each time.</param>
    /// <param name="bars">The bars between one slip and the next.</param>
    /// <param name="part">The part.</param>
    /// <returns>The slipping part, or a fault when the bars are below one or the part has no step to count in.</returns>
    /// <example><code>[ A3; E4; C4; A4 ] |> Notes.on sound |> Part.slip 1&lt;step&gt; 4&lt;bar&gt;</code></example>
    let slip steps bars part =
        let count = Units.stepsOf steps
        let every = Units.barsOf bars

        part
        |> guarded (barsFault "Part.slip" every) (fun pattern ->
            reach "Part.slip" count pattern
            |> Result.bind (fun distance ->
                Pattern.slipped distance (Time.ofBars (Time.ofInt every)) pattern |> refused "Part.slip"))
