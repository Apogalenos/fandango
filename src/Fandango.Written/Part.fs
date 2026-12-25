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
    /// The steps of a text that was read, each with the beat it starts at, a bar of music to each bar of the text.
    /// </summary>
    /// <param name="bars">The bars read.</param>
    /// <returns>The beats of the whole text, and each step's beat and meaning in order.</returns>
    let private stepsOf bars =
        Time.ofBars (Time.ofInt (List.length bars)),
        bars
        |> List.mapi (fun number bar ->
            let step = Units.share (List.length bar.Steps)
            let start = Time.ofBars (Time.ofInt number)
            bar.Steps |> List.mapi (fun index read -> Rational.add start (Rational.multiply (Time.ofInt index) step), read.Reading))
        |> List.concat

    /// <summary>
    /// A part played in a manner written as a text.
    /// </summary>
    /// <param name="verb">The verb that asked, named in a fault.</param>
    /// <param name="read">What reading the text gave.</param>
    /// <param name="make">The manner, from the length of the text and its steps.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or every fault of the text and of the part.</returns>
    let private written verb read make part =
        match read with
        | Error faults -> part |> guarded (Texts.unreadable verb faults) Ok
        | Ok bars ->
            let beats, steps = stepsOf bars

            match Texts.lengthOf verb beats with
            | Error faults -> part |> guarded faults Ok
            | Ok round -> part |> guarded [] (Pattern.mannered (make round steps) >> Ok)

    /// <summary>
    /// A part whose notes and hits are each played as hard as a text says, a bar of the text to each bar of music, the whole repeating.
    /// </summary>
    /// <param name="text">The text: a whole number in per cent from 1 to 100 for each step, or a dot to leave the notes as they are; steps separated by blanks, bars by a vertical bar.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or every fault of the text, each with its bar, step, character and sentence.</returns>
    /// <remarks>A note takes the strength of the step it starts in. An instrument answers with its tone as well as its loudness; a sound takes the share of its own level. An accent and a ghost still count, above and below what is written. Strength given again replaces what was given before, but where it has a dot.</remarks>
    /// <example><code>"c4 e4 g4 c5" |> Notes.on sound |> Part.strength "55 45 60 90"</code></example>
    let strength text part =
        part |> written "Part.strength" (StrengthsReader.read text) (fun round steps -> Strengths(round, steps))

    /// <summary>
    /// The stretches for which a pedal is down, read from its steps: each press begins one, and a press, a dot or the end of the text ends it.
    /// </summary>
    /// <param name="beats">The beats of the whole text.</param>
    /// <param name="steps">The steps, each with its beat.</param>
    /// <returns>The stretches in order.</returns>
    let private stretchesOf beats steps =
        let ends = steps |> List.choose (fun (at, sign) -> match sign with Keep -> None | Press | Lift -> Some(at, sign))
        let before = steps |> List.map snd |> fun signs -> List.last signs :: signs
        let first = steps |> List.map snd |> List.head

        steps
        |> List.zip (List.truncate (List.length steps) before)
        |> List.choose (fun (earlier, (at, sign)) ->
            match sign with
            | Keep
            | Lift -> None
            | Press ->
                let up, next =
                    ends
                    |> List.tryFind (fun (later, _) -> Rational.compare later at > 0)
                    |> Option.defaultValue (beats, first)

                Some
                    { Down = at
                      Up = up
                      Changed = earlier <> Lift
                      Again = next = Press })

    /// <summary>
    /// A part played with the sustaining pedal, a bar of the text to each bar of music, the whole repeating.
    /// </summary>
    /// <param name="text">The text: x presses the pedal, ~ keeps it down, a dot lets it up; steps separated by blanks, bars by a vertical bar.</param>
    /// <param name="part">The part, played on an instrument that has a pedal: Fonia's two acoustic grand pianos.</param>
    /// <returns>The part, or every fault of the text, each with its bar, step, character and sentence.</returns>
    /// <remarks>Two presses in a row are played as a pianist plays them: the pedal comes up just after the new notes are struck and goes down again before they are let go, so that one harmony gives way to the next without a gap. Pedalling given again replaces what was given before.</remarks>
    /// <example><code>"c4 e4 g4 c5 | a3 c4 e4 a4" |> Notes.on Acoustic.acousticGrandPiano |> Part.pedal "x ~ ~ ~ | x ~ x ~"</code></example>
    let pedal text part =
        part |> written "Part.pedal" (PedalReader.read text) (fun round steps ->
            let (Length.Duration beats) = round
            Pedalling(round, stretchesOf beats steps))

    /// <summary>
    /// A part made louder or softer against the others.
    /// </summary>
    /// <param name="decibels">The change in decibels, from 60 below to 24 above; nought changes nothing.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or a fault when the change is out of range.</returns>
    /// <remarks>The tone stays the same, unlike with strength. A volume given again replaces the one given before.</remarks>
    /// <example><code>"a2 a2 c3 e3" |> Notes.on sound |> Part.volume 4.0&lt;dB&gt;</code></example>
    let volume decibels part =
        let given = Units.decibelsOf decibels

        let own =
            match given >= -60.0 && given <= 24.0 with
            | true -> []
            | false -> [ VolumeOutOfRange given ]

        part |> guarded own (Pattern.mannered (Volume given) >> Ok)

    /// <summary>
    /// A part whose notes stand somewhere, or the faults of the verb that said where.
    /// </summary>
    /// <param name="faults">The faults of the movement.</param>
    /// <param name="manner">Where the notes stand, or how they get there.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or every fault of the movement and of the part.</returns>
    let private moved faults manner part =
        part |> guarded (faults |> List.map MovementRefused) (Pattern.mannered manner >> Ok)

    /// <summary>
    /// A part heard from one place.
    /// </summary>
    /// <param name="place">The place.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or a fault when there is no such place.</returns>
    /// <remarks>
    /// A place is heard where a song is played live, in Fandango's window or its text version. A file written with Song.toWav has none.
    /// </remarks>
    /// <example><code>"a2 a2 c3 e3" |> Notes.on sound |> Part.at Place.left</code></example>
    let at place part =
        part |> moved (Place.unusable "Part.at" [ place ]) (Placement(Along(Staying place)))

    /// <summary>
    /// A part whose notes are heard from one place after another, in turn.
    /// </summary>
    /// <param name="places">The places. After the last comes the first.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or a fault when there is no place.</returns>
    /// <remarks>Notes struck together share a place. A sound jumps from place to place, unless Part.glide says how long it takes.</remarks>
    /// <example><code>"x x x x" |> Hits.on sound |> Part.placeEach [ Place.left; Place.right ]</code></example>
    let placeEach places part =
        let faults =
            match places with
            | [] -> [ NoPlaces "Part.placeEach" ]
            | _ -> places |> Place.unusable "Part.placeEach"

        part |> moved faults (Placement(InTurn places))

    /// <summary>
    /// A part that goes round the listener again and again, beginning in front and going to the right.
    /// </summary>
    /// <param name="bars">The bars that one round takes.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or a fault when a round takes less than a bar.</returns>
    /// <remarks>It passes in front at one metre and behind at a metre and a half.</remarks>
    /// <example><code>". x . x . x . x" |> Hits.on sound |> Part.circle 2&lt;bar&gt;</code></example>
    let circle bars part =
        let count = Units.barsOf bars
        let round = Turning({ Right = 0.0; Front = -0.25; Above = 0.0 }, Place.near, Time.ofBars (Time.ofInt count))

        part
        |> guarded (barsFault "Part.circle" count) (Pattern.mannered (Placement(Along(Repeating round))) >> Ok)

    /// <summary>
    /// A part that goes along a way, counted from the start of the section the part sits in.
    /// </summary>
    /// <param name="path">The way.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or every fault of the way and of the part.</returns>
    /// <example><code>"a2 a2 c3 e3" |> Notes.on sound |> Part.path (Path.line Place.far Place.near 16&lt;bar&gt;)</code></example>
    let path path part =
        match Path.voyage path with
        | Ok voyage -> part |> moved [] (Placement(Along voyage))
        | Error faults -> part |> guarded (faults |> List.map MovementRefused) Ok

    /// <summary>
    /// The faults of a length that a movement takes, and the length.
    /// </summary>
    /// <param name="least">Whether a number of beats is long enough.</param>
    /// <param name="beats">The length.</param>
    /// <returns>The length, or its fault.</returns>
    let private movingFor least beats =
        let given = Units.beatsOf beats

        match Units.exactBeats given with
        | Some exact when least given -> Ok exact
        | Some _
        | None -> Error [ BeatsNotUsable given ]

    /// <summary>
    /// A part that glides whenever its place changes: from note to note, from section to section, or because its line was changed while it plays.
    /// </summary>
    /// <param name="beats">How long the sound takes to get to its new place.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or a fault when the length is less than nought.</returns>
    /// <remarks>A part is known by its name in the song. Under a new name it begins at its new place.</remarks>
    /// <example><code>"x x x x" |> Hits.on sound |> Part.placeEach [ Place.left; Place.right ] |> Part.glide 0.5&lt;beat&gt;</code></example>
    let glide beats part =
        match beats |> movingFor (fun given -> given >= 0.0) with
        | Ok exact -> part |> moved [] (Gliding exact)
        | Error faults -> part |> guarded faults Ok

    /// <summary>
    /// A part whose every note flies by itself from one place to another.
    /// </summary>
    /// <param name="start">The place each note is struck at.</param>
    /// <param name="finish">The place it flies to.</param>
    /// <param name="beats">How long it flies.</param>
    /// <param name="part">The part.</param>
    /// <returns>The part, or its faults.</returns>
    /// <remarks>A note that is over before is heard on the first part of the flight only.</remarks>
    /// <example><code>"a5 . e5 c5" |> Notes.on sound |> Part.launch Place.near Place.far 1.0&lt;beat&gt;</code></example>
    let launch start finish beats part =
        match beats |> movingFor (fun given -> given > 0.0) with
        | Ok exact -> part |> moved (Place.unusable "Part.launch" [ start; finish ]) (Placement(EachAlong(Crossing(start, finish, exact))))
        | Error faults -> part |> guarded faults Ok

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
                Pattern.rearranged (Pattern.turned distance) pattern |> refused "Part.turn"))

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
    /// The first hit in one cycle of a part played softly, read from the cycle's own events.
    /// </summary>
    /// <param name="cycle">The finite pattern one cycle holds.</param>
    /// <returns>The soft hit, or nothing when the cycle holds no hit.</returns>
    let private softHit cycle =
        match Pattern.extent cycle with
        | Finite(Length.Duration size) ->
            Span.make Rational.zero size
            |> Result.toOption
            |> Option.bind (fun window ->
                Pattern.query (Seed 0UL) window cycle
                |> List.tryPick (fun event ->
                    match event.Value with
                    | Struck(sound, _) -> Some(Struck(sound, Soft))
                    | Beaten(musician, _) -> Some(Beaten(musician, Soft))
                    | Sounded _
                    | Accented _
                    | Performed _ -> None))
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
                        match softHit cycle with
                        | Some ghost -> Pattern.chosen (Ghosts(ghost, chance)) cycle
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
                Pattern.rearranged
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
