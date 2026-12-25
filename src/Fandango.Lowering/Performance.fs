namespace Fandango

open Fonia
open Fonia.Music
open Fandango.Kernel

/// <summary>
/// A note of an instrument's phrase, counted from the first note of the phrase.
/// </summary>
type internal Stroke =
    {
        /// The seconds from the start of the phrase.
        After: float<s>
        /// The seconds it is held.
        Lasting: float<s>
        /// The note.
        Pitch: Note
        /// How strongly it is played, from nought to one, or nothing for the instrument's own way.
        Force: float option
    }

/// <summary>
/// What one musician plays as one phrase, and every beat at which it is heard.
/// </summary>
type internal Planned =
    {
        /// The musician.
        Musician: Musician
        /// How many decibels louder than the instrument is by itself.
        Louder: float
        /// The notes.
        Strokes: Stroke list
        /// The seconds between which the pedal is down, counted as the notes are.
        Pedals: (float<s> * float<s>) list
        /// The beats the phrase starts at.
        Beats: float<beat> list
    }

module internal Performance =

    let private longestHeld = 60.0<s>

    let private latestNote = 600.0<s>

    let private hitPitch = Strikes.hitPitch

    let private accentLift = 0.25

    let private ghostShare = 0.45

    let private pedalLiftsAfter = 0.02

    let private pedalFallsAfter = 0.11

    /// <summary>
    /// How strongly a note is played, from what is written for it and its accent.
    /// </summary>
    /// <param name="written">The strength written, if any.</param>
    /// <param name="emphasis">Whether it is accented.</param>
    /// <returns>The strength from nought to one, or nothing for the instrument's own way.</returns>
    let private forceOf written emphasis =
        match written, emphasis with
        | None, Even -> None
        | None, Firm -> Some 0.95
        | Some share, Even -> Some share
        | Some share, Firm -> Some(min 1.0 (share + accentLift))

    /// <summary>
    /// The round of a figure that an event belongs to: the steps taken in the data down to the innermost round.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>The steps, outermost first.</returns>
    let private roundOf event =
        event.Identity.Path
        |> List.rev
        |> List.skipWhile (fun step ->
            match step with
            | Child _ -> true
            | Round _ -> false)

    /// <summary>
    /// The beat an event starts at.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>The beat.</returns>
    let private startOf event =
        let (Span.Bounds(start, _)) = event.Part
        start

    /// <summary>
    /// The beat an event ends at.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>The beat.</returns>
    let private stopOf event =
        let (Span.Bounds(_, stop)) = event.Part
        stop

    /// <summary>
    /// The first beat of some events.
    /// </summary>
    /// <param name="events">The events; at least one.</param>
    /// <returns>The beat.</returns>
    let private firstOf events = events |> List.map startOf |> List.sortWith Rational.compare |> List.head

    /// <summary>
    /// The beat by which some events have all ended.
    /// </summary>
    /// <param name="events">The events; at least one.</param>
    /// <returns>The beat.</returns>
    let private lastOf events = events |> List.map stopOf |> List.sortWith Rational.compare |> List.last

    /// <summary>
    /// The rounds one musician plays, with those that sound in the same stretch of time joined into one.
    /// </summary>
    /// <param name="rounds">The events of each round.</param>
    /// <returns>The events of each phrase, in the order the phrases begin.</returns>
    let private joined rounds =
        rounds
        |> List.map (fun round -> firstOf round, lastOf round, round)
        |> List.sortWith (fun (one, _, _) (other, _, _) -> Rational.compare one other)
        |> List.fold
            (fun phrases (starts, stops, round) ->
                match phrases with
                | (reached, events) :: before when Rational.compare starts reached < 0 -> (List.last (List.sortWith Rational.compare [ reached; stops ]), events @ round) :: before
                | _ -> (stops, round) :: phrases)
            []
        |> List.rev
        |> List.map snd

    /// <summary>
    /// The seconds the pedal is down during a phrase, each harmony giving way to the next as a pianist does it.
    /// </summary>
    /// <param name="bpm">The tempo in beats a minute.</param>
    /// <param name="origin">The beat the phrase is counted from.</param>
    /// <param name="earliest">The beats after it at which the first note is struck.</param>
    /// <param name="events">The events of the phrase.</param>
    /// <returns>The stretches in order, none before the first note, or the fault of a time too large to be a float.</returns>
    /// <remarks>A pedal already down when the phrase begins is down from its first note: what sounded before belongs to another phrase.</remarks>
    let private pedalled bpm origin earliest events =
        let until = lastOf events
        let after beat = Time.toFloat (Rational.subtract beat origin) |> Result.map (fun beats -> (beats - earliest) * 60.0 / bpm)

        events
        |> List.collect (Manners.pressed origin until)
        |> List.distinct
        |> List.map (fun found ->
            match after found.Presses, after found.Lifts with
            | Ok presses, Ok lifts ->
                let half = (lifts - presses) / 2.0

                let down =
                    match found.Repressed && presses > 0.0 with
                    | true -> presses + min half pedalFallsAfter
                    | false -> max 0.0 presses

                let up =
                    match found.Followed with
                    | true -> lifts + pedalLiftsAfter
                    | false -> lifts

                Ok(down * 1.0<s>, up * 1.0<s>)
            | Error fault, _
            | _, Error fault -> Error fault)
        |> List.foldBack (fun one rest -> Result.bind (fun found -> one |> Result.map (fun stretch -> stretch :: found)) rest)
        <| Ok []
        |> Result.map (List.filter (fun (down, up) -> up > down) >> List.sort)

    /// <summary>
    /// The notes of one phrase counted in seconds from its first note, its pedal, and the beat of that note.
    /// </summary>
    /// <param name="bpm">The tempo in beats a minute.</param>
    /// <param name="notes">Each event with its note and how strongly it is played; at least one.</param>
    /// <returns>The beat and the notes, or the fault of a time too large to be a float.</returns>
    /// <remarks>The notes are counted from each other in exact beats, so that the same round heard later is the same phrase to the bit.</remarks>
    let private counted bpm notes =
        let origin = notes |> List.map (fun (event, _, _) -> event) |> firstOf

        let measured =
            notes
            |> List.map (fun (event, note, force) ->
                match
                    Time.toFloat origin,
                    Time.toFloat (Rational.subtract (startOf event) origin),
                    Time.toFloat (Rational.subtract (stopOf event) (startOf event)),
                    Time.toFloat event.Nudge
                with
                | Ok first, Ok after, Ok lasting, Ok nudge ->
                    Ok(first, max -first (after + nudge / 1000.0 * bpm / 60.0), lasting, note, force)
                | Error fault, _, _, _
                | _, Error fault, _, _
                | _, _, Error fault, _
                | _, _, _, Error fault -> Error fault)

        List.foldBack (fun one rest -> Result.bind (fun found -> one |> Result.map (fun note -> note :: found)) rest) measured (Ok [])
        |> Result.bind (fun found ->
            let earliest = found |> List.map (fun (_, after, _, _, _) -> after) |> List.min
            let first = found |> List.map (fun (first, _, _, _, _) -> first) |> List.min
            let seconds beats = beats * 60.0 / bpm * 1.0<s>

            notes
            |> List.map (fun (event, _, _) -> event)
            |> pedalled bpm origin earliest
            |> Result.map (fun pedals ->
                (first + earliest) * 1.0<beat>,
                found
                |> List.map (fun (_, after, lasting, note, force) ->
                    { After = seconds (after - earliest)
                      Lasting = seconds lasting
                      Pitch = note
                      Force = force }),
                pedals))
        |> Result.mapError (fun _ -> TimeBeyondFloat)

    /// <summary>
    /// The phrases the instruments of some events play, each different phrase once with every beat it is heard at.
    /// </summary>
    /// <param name="bpm">The tempo in beats a minute.</param>
    /// <param name="events">The events that sound; those not played on an instrument are left out.</param>
    /// <returns>The phrases, or every fault.</returns>
    let planned bpm events =
        let phrases =
            events
            |> List.choose (fun event ->
                match event.Value with
                | Strike.Performed(musician, _, _) -> Some((musician, Manners.volume event), event)
                | Strike.Beaten _
                | Strike.Sounded _
                | Strike.Accented _
                | Strike.Struck _ -> None)
            |> List.groupBy fst
            |> List.collect (fun ((musician, louder), played) ->
                played
                |> List.map snd
                |> List.groupBy roundOf
                |> List.map snd
                |> joined
                |> List.map (fun phrase ->
                    phrase
                    |> List.choose (fun event ->
                        match event.Value with
                        | Strike.Performed(_, note, emphasis) -> Some(event, note, forceOf (Manners.strength event) emphasis)
                        | Strike.Beaten _
                        | Strike.Sounded _
                        | Strike.Accented _
                        | Strike.Struck _ -> None)
                    |> counted bpm
                    |> Result.map (fun (beat, strokes, pedals) -> (musician, louder, strokes, pedals), beat)))

        let steered =
            events
            |> List.choose (fun event ->
                match event.Value, event.Steerings with
                | (Strike.Performed(musician, _, _) | Strike.Beaten(musician, _)), _ :: _ -> Some(InstrumentNotSteered(Instrument.name musician.Plays))
                | _, _ -> None)

        let unpedalled =
            events
            |> List.choose (fun event ->
                match event.Value, Manners.isPedalled event with
                | (Strike.Sounded _ | Strike.Accented _ | Strike.Struck _ | Strike.Beaten _), true -> Some NoPedalToPress
                | _, _ -> None)

        let limits =
            phrases
            |> List.choose Result.toOption
            |> List.collect (fun ((musician, _, strokes, _), _) ->
                let name = Instrument.name musician.Plays
                let held = strokes |> List.map _.Lasting |> List.max
                let last = strokes |> List.map _.After |> List.max

                [ held > longestHeld, InstrumentHeldTooLong(name, held / 1.0<s>)
                  last > latestNote, InstrumentPhraseTooLong(name, last / 1.0<s>) ]
                |> List.choose (fun (broken, fault) ->
                    match broken with
                    | true -> Some fault
                    | false -> None))

        let unmeasured =
            phrases
            |> List.choose (fun outcome ->
                match outcome with
                | Error fault -> Some fault
                | Ok _ -> None)

        match List.distinct (steered @ unpedalled @ unmeasured @ limits) with
        | [] ->
            phrases
            |> List.choose Result.toOption
            |> List.groupBy fst
            |> List.map (fun ((musician, louder, strokes, pedals), places) ->
                { Musician = musician
                  Louder = louder
                  Pedals = pedals
                  Strokes = strokes
                  Beats = List.map snd places })
            |> Ok
        | faults -> Error faults

    /// <summary>
    /// A finished sound as one that a phrase can strike: heard whole, with a pitch it does not use.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound.</returns>
    /// <remarks>Fonia's phrase gives every hit a pitch and refuses a sound that has nowhere to put one; the pitch added here is multiplied by nought.</remarks>
    let strikeable sound =
        match Sound.origin sound, Sound.toPatch sound with
        | Origin.Lasting(_, seconds), Ok patch ->
            let unheard =
                Fonia.Synth.Synth.sineAt (Fonia.Synth.Synth.parameter Port.pitch.Name Port.pitch.Role 440.0)
                |> Fonia.Synth.Synth.gain 0.0

            patch
            |> Fonia.Synth.Synth.mix unheard
            |> Sound.ofPatch
            |> Synth.envelope
                { Attack = 0.0<s>
                  Decay = seconds
                  Sustain = 1.0
                  Release = 0.01<s> }
        | Origin.Lasting _, Error _
        | Origin.Oscillator _, _
        | Origin.Lifted _, _ -> sound

    /// <summary>
    /// The phrases the instruments of some events play, each computed once and placed at every beat it is heard at.
    /// </summary>
    /// <param name="gather">How the pieces of work are done and what they give put one after another, in their order.</param>
    /// <param name="bpm">The tempo in beats a minute.</param>
    /// <param name="events">The events that sound; those not played on an instrument are left out.</param>
    /// <returns>The phrases, each at its beat, or every fault.</returns>
    /// <remarks>No piece of work depends on another, so whoever calls from the edge of the library may do several at once.</remarks>
    let phrases gather bpm events =
        planned bpm events
        |> Result.map (
            List.map (fun plan () ->
                let whole =
                    plan.Pedals
                    |> List.fold (fun instrument (down, up) -> instrument |> Instrument.pedal down up) plan.Musician.Plays
                    |> Instrument.phrase (
                        plan.Strokes
                        |> List.map (fun stroke ->
                            let played = Played.at stroke.After stroke.Pitch stroke.Lasting

                            match stroke.Force with
                            | None -> played
                            | Some force -> Played.strength force played)
                    )
                    |> strikeable
                    |> Manners.louder plan.Louder

                plan.Beats |> List.map (fun beat -> beat, Phrase.hit whole hitPitch))
            >> gather
        )

    /// <summary>
    /// The hits on instruments among some events, each different hit made into a sound once.
    /// </summary>
    /// <param name="events">The events that sound; those that are not hits on an instrument are left out.</param>
    /// <returns>Each hit's sound with the events that strike it.</returns>
    /// <remarks>A ghost is played at a little under half the strength of a hit beside it.</remarks>
    let hits events =
        events
        |> List.choose (fun event ->
            match event.Value with
            | Strike.Beaten(musician, level) -> Some((musician, level, Manners.strength event, Manners.volume event), event)
            | Strike.Performed _
            | Strike.Sounded _
            | Strike.Accented _
            | Strike.Struck _ -> None)
        |> List.groupBy fst
        |> List.map (fun ((musician, level, written, louder), struck) ->
            let force =
                match written, level with
                | None, Normal -> None
                | None, Soft -> Some 0.3
                | Some share, Normal -> Some share
                | Some share, Soft -> Some(share * ghostShare)

            force
            |> Option.fold (fun instrument share -> instrument |> Instrument.strength share) musician.Plays
            |> Instrument.hit
            |> strikeable
            |> Manners.louder louder,
            List.map snd struck)
