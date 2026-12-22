namespace Fandango

open Fonia.Music
open Fandango.Kernel
open Fandango.Reading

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
    /// The patterns of parts joined, or every fault of all of them together, a fault found in a part used more than once told once.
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
            |> List.distinct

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
    /// A part with one of its sound's controls moved over bars, counted from the start of the section the part sits in.
    /// </summary>
    /// <param name="port">The control, which the part's sound must have.</param>
    /// <param name="sweep">The movement, in the control's own unit.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part with the movement, or every fault of the movement and of the part.</returns>
    /// <remarks>A control steered again takes the later movement alone. A control the sound does not have is a fault when the song is rendered.</remarks>
    /// <example><code>[ A2; A2; C3; E3 ] |> Notes.on sound |> Part.steer Port.cutoff (Flow.rise 350.0&lt;Hz&gt; 2000.0&lt;Hz&gt; 4&lt;bar&gt;)</code></example>
    let steer port sweep part =
        match Flow.acts port sweep with
        | Ok acts -> part |> guarded [] (Pattern.steered acts >> Ok)
        | Error faults -> part |> guarded (faults |> List.map MovementRefused) Ok

    /// <summary>
    /// A part whose movements begin at a beat of a session, but for those already under way in the part it replaces.
    /// </summary>
    /// <param name="beat">The beat the part lands on.</param>
    /// <param name="before">The parts whose movements go on, none when the part is played afresh.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, with the same music.</returns>
    let internal begunAt beat before part =
        let playing =
            before
            |> List.choose (fun earlier ->
                match earlier with
                | Playable pattern -> Some pattern
                | Faulty _ -> None)

        part |> guarded [] (Pattern.begunAt beat playing >> Ok)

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

    /// <summary>
    /// The fault of a share in per cent that is not from nought to a hundred, as a list for the verbs to join.
    /// </summary>
    /// <param name="verb">The verb.</param>
    /// <param name="given">The share.</param>
    /// <returns>Nothing when the share is fine, otherwise the one fault.</returns>
    let private shareFault verb given =
        match Percent.make given with
        | Ok _ -> []
        | Error fault -> [ Refused(verb, fault) ]

    /// <summary>
    /// A part given a choice of groove or chance over its whole pattern.
    /// </summary>
    /// <param name="verb">The verb.</param>
    /// <param name="own">The faults found in the verb's own arguments.</param>
    /// <param name="choose">How the choice is made from the share.</param>
    /// <param name="given">The share in per cent.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part with the choice, or a part with every fault.</returns>
    let private chosenBy verb own choose given part =
        part
        |> guarded (shareFault verb given @ own) (fun pattern ->
            Percent.make given
            |> Result.bind (fun share -> Pattern.chosen (choose share) pattern)
            |> refused verb)

    /// <summary>
    /// A part whose even steps are swung: the steps between come later, so that the pair shares a bar in the given proportion.
    /// </summary>
    /// <param name="share">The share of the pair that the first step takes, in per cent; fifty is straight.</param>
    /// <param name="part">The part.</param>
    /// <returns>The swung part, or a fault when the share is not from nought to a hundred.</returns>
    /// <example><code>sound |> Hits.evenly 8&lt;hit&gt; 8&lt;step&gt; |> Part.swing 58&lt;pct&gt;</code></example>
    let swing share part =
        chosenBy "Part.swing" [] Swing (Units.pctOf share) part

    /// <summary>
    /// The sound of the first hit in one cycle of a part, read from the cycle's own events.
    /// </summary>
    /// <param name="cycle">The finite pattern one cycle holds.</param>
    /// <returns>The sound, or nothing when the cycle holds no hit.</returns>
    let private firstHit cycle =
        match Pattern.extent cycle with
        | Finite(Length.Duration size) ->
            Span.make Rational.zero size
            |> Result.toOption
            |> Option.bind (fun window ->
                Pattern.query (Seed 0UL) window cycle
                |> List.tryPick (fun event ->
                    match event.Value with
                    | Struck(sound, _) -> Some sound
                    | Sounded _
                    | Accented _ -> None))
        | Empty
        | Endless -> None

    /// <summary>
    /// A part whose silent steps sometimes hold a soft hit of the sound of the part's first hit, each decided by chance.
    /// </summary>
    /// <param name="share">The chance of a ghost in each silent step, in per cent.</param>
    /// <param name="part">The part, which must hold a hit.</param>
    /// <returns>The part with ghosts, or a fault when the share is out of range or the part has no hit to take the sound from.</returns>
    /// <example><code>sound |> Hits.evenly 4&lt;hit&gt; 16&lt;step&gt; |> Part.ghosts 25&lt;pct&gt;</code></example>
    let ghosts share part =
        let given = Units.pctOf share

        part
        |> guarded (shareFault "Part.ghosts" given) (fun pattern ->
            Percent.make given
            |> Result.bind (fun chance ->
                Pattern.withinCycle
                    (fun cycle ->
                        match firstHit cycle with
                        | Some sound -> Pattern.chosen (Ghosts(Struck(sound, Soft), chance)) cycle
                        | None -> Error NoCycleHere)
                    pattern)
            |> Result.mapError (fun fault ->
                match fault = NoCycleHere with
                | true -> [ GhostsNeedHits ]
                | false -> [ Refused("Part.ghosts", fault) ]))

    /// <summary>
    /// A part in which the event at one step of each round sounds only by chance.
    /// </summary>
    /// <param name="step">The step, counted from one in the part's own grid.</param>
    /// <param name="share">The chance that the event sounds, in per cent.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or a fault when the step is below one or the share is out of range.</returns>
    /// <example><code>sound |> Hits.evenly 16&lt;hit&gt; 16&lt;step&gt; |> Part.chanceAt 7&lt;step&gt; 40&lt;pct&gt;</code></example>
    let chanceAt step share part =
        let index = Units.stepsOf step

        let own =
            match index < 1 with
            | true -> [ Refused("Part.chanceAt", StepBelowOne index) ]
            | false -> []

        chosenBy "Part.chanceAt" own (fun chance -> ChanceAt(index, chance)) (Units.pctOf share) part

    /// <summary>
    /// A part in which a chosen note takes the strike of the one before it in its round.
    /// </summary>
    /// <param name="share">The chance that a note is changed, in per cent.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or a fault when the share is out of range.</returns>
    /// <example><code>[ A3; E4; C4; A4 ] |> Notes.on sound |> Part.mutate 10&lt;pct&gt;</code></example>
    let mutate share part =
        chosenBy "Part.mutate" [] Mutate (Units.pctOf share) part

    /// <summary>
    /// A part whose events are sometimes played a little early or late, each by a drawn number of milliseconds.
    /// </summary>
    /// <param name="time">The most an event moves either way, in milliseconds, up to a thousand.</param>
    /// <param name="share">The chance that an event moves, in per cent.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or a fault for each of the milliseconds and the share that is out of range.</returns>
    /// <example><code>sound |> Hits.evenly 4&lt;hit&gt; 4&lt;step&gt; |> Part.humanise 8&lt;ms&gt; 12&lt;pct&gt;</code></example>
    let humanise time share part =
        let milliseconds = Units.msOf time

        let own =
            match milliseconds < 0 || milliseconds > 1000 with
            | true -> [ NudgeOutOfRange milliseconds ]
            | false -> []

        chosenBy "Part.humanise" own (fun chance -> Humanise(milliseconds, chance)) (Units.pctOf share) part

    /// <summary>
    /// The results of a list in one result: the list when all are good, the first fault otherwise.
    /// </summary>
    /// <param name="results">The results.</param>
    /// <returns>The values together, or the first fault.</returns>
    let private allGood results =
        List.foldBack
            (fun result collected ->
                match result, collected with
                | Ok one, Ok rest -> Ok(one :: rest)
                | Error fault, _
                | _, Error fault -> Error fault)
            results
            (Ok [])

    /// <summary>
    /// One bar of a cycle, counted from one, as a pattern that starts at nought.
    /// </summary>
    /// <param name="number">The bar.</param>
    /// <param name="cycle">The finite pattern one cycle holds.</param>
    /// <returns>The bar, or the fault when the cycle does not reach that far.</returns>
    let private barOf number cycle =
        Length.make Time.beatsPerBar
        |> Result.bind (fun length -> Pattern.excerpt (Time.ofBars (Time.ofInt (number - 1))) length cycle)

    /// <summary>
    /// The bars of a part's cycle played in a stated order, each counted from one and a bar that is used twice sounding the same both times.
    /// </summary>
    /// <param name="bars">The bars in the order they are played.</param>
    /// <param name="part">The part, whose cycle holds the bars.</param>
    /// <returns>The part whose cycle is the bars in that order, or a fault for each bar below one or beyond the part, and one when the list is empty.</returns>
    /// <example><code>[ A3; E4 ] |> Notes.on sound |> Part.order [ 1&lt;bar&gt;; 1&lt;bar&gt; ]</code></example>
    let order bars part =
        let wanted = bars |> List.map Units.barsOf

        let own =
            match wanted with
            | [] -> [ NoBarsToOrder ]
            | _ -> wanted |> List.collect (barsFault "Part.order") |> List.distinct

        part
        |> guarded own (fun pattern ->
            let missing =
                wanted
                |> List.distinct
                |> List.filter (fun number -> Pattern.withinCycle (barOf number) pattern = Error ExcerptBeyond)
                |> List.map (fun number -> BarNotInPart("Part.order", number))

            match missing with
            | [] ->
                Pattern.withinCycle
                    (fun cycle -> wanted |> List.map (fun number -> barOf number cycle) |> allGood |> Result.map Pattern.inOrder)
                    pattern
                |> refused "Part.order"
            | _ -> Error missing)

    /// <summary>
    /// The strikes a cycle makes together at its first moment of sound, which a rhythm will strike in its own times.
    /// </summary>
    /// <param name="cycle">The finite pattern one cycle holds.</param>
    /// <returns>The strikes of the earliest onsets, or nothing when the cycle has no onset.</returns>
    let private strikesAtStart cycle =
        match Pattern.extent cycle with
        | Finite(Length.Duration size) ->
            Span.make Rational.zero size
            |> Result.toOption
            |> Option.map (fun window ->
                let onsets =
                    Pattern.query (Seed 0UL) window cycle
                    |> List.choose (fun event ->
                        match event with
                        | Pattern.Onset ->
                            let (Span.Bounds(start, _)) = event.Whole
                            Some(start, event.Value)
                        | _ -> None)

                let first = onsets |> List.map fst |> List.sortWith Rational.compare |> List.tryHead

                onsets
                |> List.filter (fun (start, _) -> Some start = first)
                |> List.map snd
                |> List.distinct)
            |> Option.defaultValue []
        | Empty
        | Endless -> []

    /// <summary>
    /// A part whose cycle is replaced by a rhythm: each hit of the rhythm strikes what the part strikes at its first moment of sound, and lasts as long as the hit.
    /// </summary>
    /// <param name="text">The text of hits, read as for Hits.on: one bar to each bar of the text.</param>
    /// <param name="part">The part, whose first moment of sound is taken: a chord gives all its notes.</param>
    /// <returns>The part struck on the rhythm, or every fault of the text, with the faults of the part, or a fault when the part has nothing to strike.</returns>
    /// <example><code>[ A4; C5; E5 ] |> Chord.on sound |> Part.rhythm ". . . x . . . ."</code></example>
    let rhythm text part =
        match Texts.hitLeaves "Part.rhythm" (fun bars -> Time.ofBars (Time.ofInt bars)) text with
        | Error found -> part |> guarded found Ok
        | Ok leaves ->
            part
            |> guarded [] (fun pattern ->
                Pattern.withinCycle
                    (fun cycle ->
                        match strikesAtStart cycle with
                        | [] -> Error NoCycleHere
                        | strikes ->
                            leaves
                            |> List.map (fun (subdivision, length) ->
                                match subdivision with
                                | Hit -> strikes |> List.map (fun strike -> Pattern.value strike length) |> Pattern.together
                                | Gap -> Pattern.rest length)
                            |> Pattern.inOrder
                            |> Ok)
                    pattern
                |> Result.mapError (fun fault ->
                    match fault = NoCycleHere with
                    | true -> [ NothingToStrike "Part.rhythm" ]
                    | false -> [ Refused("Part.rhythm", fault) ]))
