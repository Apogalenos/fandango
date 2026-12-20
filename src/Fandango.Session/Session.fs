namespace Fandango.Session

open Fonia.Music
open Fandango.Kernel

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Session =

    /// <summary>
    /// A session in which nothing plays, at the first pace and the first beat.
    /// </summary>
    /// <param name="seed">The seed of the chance in the parts.</param>
    /// <returns>The empty session.</returns>
    /// <example><code>Session.empty (Seed 0UL)</code></example>
    let empty seed =
        { Seed = seed
          Tempos = [ { From = Rational.zero; Holds = Pace.initial } ]
          Placements = Map.empty
          Soloing = []
          Handed = Rational.zero
          Take = { Moments = [] } }

    /// <summary>
    /// A place's holdings changed, the place made silent first when it was never given anything.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <param name="change">The change of its holdings.</param>
    /// <param name="session">The session.</param>
    /// <returns>The session with the changed holdings.</returns>
    let private placed slot change session =
        let held = session.Placements |> Map.tryFind slot |> Option.defaultValue Placement.empty
        { session with Placements = session.Placements |> Map.add slot (change held) }

    /// <summary>
    /// A decision made effective in a session and recorded in its take, whatever the session's position.
    /// </summary>
    /// <param name="moment">The moment: what was decided, given when and landing where.</param>
    /// <param name="session">The session.</param>
    /// <returns>The session after the decision.</returns>
    /// <remarks>
    /// The position handed is not read: the landing was settled when the command was given, and a replay lands every moment where it landed.
    /// </remarks>
    /// <example><code>Session.empty (Seed 0UL) |> Session.land { Given = Rational.zero; Lands = Rational.zero; Applied = Retimed Pace.initial }</code></example>
    let land moment session =
        let landing = moment.Lands

        let moved =
            match moment.Applied with
            | Played(slot, part)
            | Changed(slot, part) -> session |> placed slot (Placement.entered landing (Plays part))
            | Onced(slot, part) ->
                let returning = Rational.add landing Time.beatsPerBar
                session |> placed slot (Placement.glanced landing returning (Plays part))
            | Stopped slot -> session |> placed slot (Placement.entered landing Silent)
            | Reverted slot ->
                session |> placed slot (fun held -> Placement.reverted landing held |> Option.defaultValue held)
            | Gated slot -> session |> placed slot (Placement.toggled landing)
            | Spotlit slot -> { session with Soloing = Soloing.toggled landing slot session.Soloing }
            | Levelled(slot, gain) -> session |> placed slot (Placement.levelled landing gain)
            | Retimed pace -> { session with Tempos = Timeline.set landing pace session.Tempos }
            | Committed pairs ->
                pairs
                |> List.fold (fun held (slot, part) -> held |> placed slot (Placement.entered landing (Plays part))) session

        { moved with Take = { Moments = moment :: moved.Take.Moments } }

    /// <summary>
    /// A command given in a session.
    /// </summary>
    /// <param name="now">The position the caller read, in beats.</param>
    /// <param name="command">The command.</param>
    /// <param name="session">The session.</param>
    /// <returns>The session after the command and the reply; when the command is refused the session is the one given, and the reply carries every fault.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Session.apply Rational.zero (Retempo 132.0)</code></example>
    let apply now command session =
        match Decide.command now session command with
        | Error refusals -> session, Declined refusals
        | Ok(moment, reply) -> land moment session, reply
