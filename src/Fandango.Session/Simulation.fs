namespace Fandango.Session

open Fonia.Music

/// <summary>
/// Something a simulated session had to tell the player.
/// </summary>
type Notice =
    | SendRefused of since: Rational * SinkFault
    | CommandRefused of given: Rational * Refusal list
    | StepRefused of Refusal list

/// <summary>
/// A command that the player gives when the sound reaches a beat.
/// </summary>
[<NoEquality; NoComparison>]
type Gesture =
    {
        /// The beat at which the player gives the command, as the player reads it.
        At: Rational
        /// The command.
        Does: Command
    }

/// <summary>
/// A session with a simulated player: what the sink received, in order, and what the player was told. All of it is a value.
/// </summary>
type Simulated =
    {
        /// The session.
        Session: Session
        /// The stretches the sink took, the newest first.
        Received: Handover list
        /// What the player was told, the newest first.
        Notices: Notice list
        /// The gestures not yet given, the earliest first.
        Waiting: Gesture list
    }

module Simulation =

    /// <summary>
    /// A simulated player about to begin.
    /// </summary>
    /// <param name="gestures">The gestures to give, in the order of their beats.</param>
    /// <param name="session">The session.</param>
    /// <returns>The simulated session with nothing received.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Simulation.start []</code></example>
    let start gestures session =
        { Session = session; Received = []; Notices = []; Waiting = gestures }

    /// <summary>
    /// Whether the sound has reached the beat of a gesture.
    /// </summary>
    /// <param name="heard">The samples heard.</param>
    /// <param name="session">The session whose clock is read.</param>
    /// <param name="gesture">The gesture.</param>
    /// <returns>True when the sample of the gesture's beat has been heard; false also when the clock cannot say.</returns>
    let private due heard session gesture =
        Clock.make session.Tempos
        |> Result.bind (Clock.sampleOf gesture.At)
        |> Result.map (fun sample -> sample <= heard)
        |> Result.defaultValue false

    /// <summary>
    /// The gestures that the sound has reached, given in order.
    /// </summary>
    /// <param name="heard">The samples heard.</param>
    /// <param name="simulated">The simulated session.</param>
    /// <returns>The simulated session after the gestures that were due.</returns>
    let rec private given heard simulated =
        match simulated.Waiting with
        | next :: later when due heard simulated.Session next ->
            let moved, reply = Session.apply next.At next.Does simulated.Session

            let notices =
                match reply with
                | Declined refusals -> CommandRefused(next.At, refusals) :: simulated.Notices
                | Landed _
                | Muting _
                | Spotting _
                | Levelling _
                | Retiming _ -> simulated.Notices

            given heard { simulated with Session = moved; Notices = notices; Waiting = later }
        | _ -> simulated

    /// <summary>
    /// The stretches that are due handed to the sink, one bar at a time, until the next is not due.
    /// </summary>
    /// <param name="policy">How far ahead to hand on.</param>
    /// <param name="sink">The sink.</param>
    /// <param name="heard">The samples heard.</param>
    /// <param name="simulated">The simulated session.</param>
    /// <returns>The simulated session after every due stretch was sent; a stretch the sink refused is lost and noted, and the next bar still goes.</returns>
    let rec private handed policy sink heard simulated =
        match Step.once policy heard simulated.Session with
        | Error refusals -> { simulated with Notices = StepRefused refusals :: simulated.Notices }
        | Ok(_, None) -> simulated
        | Ok(moved, Some handover) ->
            let next =
                match sink.Send handover with
                | Ok() -> { simulated with Session = moved; Received = handover :: simulated.Received }
                | Error fault ->
                    { simulated with
                        Session = moved
                        Notices = SendRefused(handover.Since, fault) :: simulated.Notices }

            handed policy sink heard next

    /// <summary>
    /// The simulated session after the sound has been heard up to a sample: the gestures that are due, then the stretches that are due.
    /// </summary>
    /// <param name="policy">How far ahead to hand on.</param>
    /// <param name="sink">The sink.</param>
    /// <param name="heard">The samples heard.</param>
    /// <param name="simulated">The simulated session.</param>
    /// <returns>The simulated session one step later.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Simulation.start [] |> Simulation.hear { Lead = 48000L } { Send = fun _ -> Ok() } 0L</code></example>
    let hear policy sink heard simulated =
        simulated |> given heard |> handed policy sink heard

    /// <summary>
    /// A whole run: the sound heard at each of the samples in turn.
    /// </summary>
    /// <param name="policy">How far ahead to hand on.</param>
    /// <param name="sink">The sink.</param>
    /// <param name="positions">The samples heard at each step, ascending.</param>
    /// <param name="simulated">The simulated session.</param>
    /// <returns>The simulated session after the last step.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Simulation.start [] |> Simulation.run { Lead = 48000L } { Send = fun _ -> Ok() } [ 0L; 512L ]</code></example>
    let run policy sink positions simulated =
        positions |> List.fold (fun held heard -> hear policy sink heard held) simulated
