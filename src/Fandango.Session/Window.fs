namespace Fandango.Session

open Fonia.Music
open Fandango.Kernel
open Fandango

module Window =

    /// <summary>
    /// The beats at which what a place sounds can change: where its plan, its gate or the set of the singled out changes.
    /// </summary>
    /// <param name="placement">The place's holdings.</param>
    /// <param name="session">The session.</param>
    /// <returns>The beats, ascending and each once.</returns>
    let private changesOf placement session =
        Timeline.beats placement.Plans @ Timeline.beats placement.Gates @ Timeline.beats session.Soloing
        |> List.distinct
        |> List.sortWith Rational.compare

    /// <summary>
    /// The part a place sounds at a beat, when it is heard at all.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <param name="placement">The place's holdings.</param>
    /// <param name="beat">The beat.</param>
    /// <param name="session">The session.</param>
    /// <returns>The part, or nothing when the place is silent, muted or not singled out while another is.</returns>
    let private heardAt slot placement beat session =
        let singled = Soloing.at beat session.Soloing

        match Placement.planAt beat placement, Placement.gateAt beat placement with
        | Plays part, Open when Set.isEmpty singled || Set.contains slot singled -> Some part
        | Plays _, _
        | Silent, _ -> None

    /// <summary>
    /// The stretches that a window falls into when a place changes inside it.
    /// </summary>
    /// <param name="from">The first beat of the window.</param>
    /// <param name="upTo">The beat the window ends at.</param>
    /// <param name="changes">The beats at which the place can change.</param>
    /// <returns>Pairs of the start and the end of each stretch, in order.</returns>
    let private stretches from upTo changes =
        let inside = changes |> List.filter (fun beat -> Beat.below from beat && Beat.below beat upTo)
        List.pairwise ([ from ] @ inside @ [ upTo ])

    /// <summary>
    /// The sample at which an event starts: its beat, moved by its nudge the way the offline lowering moves it.
    /// </summary>
    /// <param name="session">The session, whose pace at the beat turns milliseconds into beats.</param>
    /// <param name="clock">The clock.</param>
    /// <param name="beat">The beat the event is written at.</param>
    /// <param name="nudge">The nudge in exact milliseconds.</param>
    /// <returns>The sample, or the refusal of a beat beyond the clock; a start before nought is held at nought.</returns>
    /// <remarks>
    /// The nudge is read at the pace in force at the event's own beat, as the lowering reads it at the song's pace, and the moved beat is taken as the float the lowering takes, so that a part sounds at the sample the offline render gives it.
    /// </remarks>
    let private startSample session clock beat nudge =
        match nudge = Rational.zero with
        | true -> Clock.sampleOf beat clock
        | false ->
            let (Pace.Bpm bpm) = Timeline.at beat session.Tempos |> Option.defaultValue Pace.initial

            Time.toFloat beat
            |> Result.bind (fun at ->
                Time.toFloat nudge
                |> Result.map (fun milliseconds -> max 0.0 (at + milliseconds / 1000.0 * bpm / 60.0)))
            |> Result.toOption
            |> Option.bind Rational.ofFloat
            |> Option.map (fun moved -> Clock.sampleOf moved clock)
            |> Option.defaultValue (Error [ BeatBeyondFloat beat ])

    /// <summary>
    /// What one place sounds in one stretch in which nothing about the place changes.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <param name="placement">The place's holdings.</param>
    /// <param name="changes">Every beat at which the place can change.</param>
    /// <param name="clock">The clock.</param>
    /// <param name="session">The session.</param>
    /// <param name="start">The first beat of the stretch.</param>
    /// <param name="stop">The beat the stretch ends at.</param>
    /// <returns>The events that start in the stretch, or the refusal of a beat beyond the clock.</returns>
    let private inStretch slot placement changes clock session (start, stop) =
        match heardAt slot placement start session, Span.make start stop with
        | None, _ -> Ok []
        | Some _, Error _ -> Ok []
        | Some(Part.Faulty _), Ok _ -> Ok []
        | Some(Part.Playable pattern), Ok window ->
            Pattern.query session.Seed window pattern
            |> List.filter (fun event -> Pattern.``|Onset|_|`` event |> Option.isSome)
            |> List.map (fun event ->
                let (Span.Bounds(beat, finish)) = event.Whole

                let cut =
                    changes
                    |> List.tryFind (fun change -> Beat.below beat change)
                    |> Option.map (Beat.earlier finish)
                    |> Option.defaultValue finish

                startSample session clock beat event.Nudge
                |> Result.map (fun sample ->
                    { Slot = slot
                      Strike = event.Value
                      Beat = beat
                      Length = Rational.subtract cut beat
                      Sample = sample
                      Gain = Placement.gainAt beat placement
                      Steerings = event.Steerings
                      Manners = event.Manners })
                )
            |> Gather.all

    /// <summary>
    /// Every event that starts in a window, asked of the session without moving it.
    /// </summary>
    /// <param name="from">The first beat of the window.</param>
    /// <param name="upTo">The beat the window ends at, not included.</param>
    /// <param name="session">The session.</param>
    /// <returns>The events in order of beat, then of place name, then in the kernel's order; none for a window without length; or the refusal of a beat beyond the clock.</returns>
    /// <remarks>
    /// A note lasts as long as its whole, cut at the next beat at which its place's plan, gate or the singled out change, which is not the end of the window. Events come in order of beat so that two windows that touch give together what one window over both gives.
    /// </remarks>
    /// <example><code>Session.empty (Seed 0UL) |> Window.sounding Rational.zero (Rational.ofInteger 4I)</code></example>
    let sounding from upTo session =
        match Beat.below from upTo, Clock.make session.Tempos with
        | false, _ -> Ok []
        | true, Error faults -> Error faults
        | true, Ok clock ->
            session.Placements
            |> Map.toList
            |> List.map (fun (slot, placement) ->
                let changes = changesOf placement session

                stretches from upTo changes
                |> List.map (inStretch slot placement changes clock session)
                |> Gather.all
                |> Result.map List.concat)
            |> Gather.all
            |> Result.map (List.concat >> List.sortWith (fun first second -> Rational.compare first.Beat second.Beat))

    /// <summary>
    /// The events of the window from the position handed up to a beat, and the session with that beat handed.
    /// </summary>
    /// <param name="upTo">The beat the window ends at, not included.</param>
    /// <param name="session">The session.</param>
    /// <returns>The events and the session whose position handed is the beat, or the session unchanged and no events when the beat is not after the position handed; or the refusal.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Window.ahead (Rational.ofInteger 4I)</code></example>
    let ahead upTo session =
        match Beat.below session.Handed upTo with
        | false -> Ok(session, [])
        | true ->
            sounding session.Handed upTo session
            |> Result.map (fun events -> { session with Handed = upTo }, events)
