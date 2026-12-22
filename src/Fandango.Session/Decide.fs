namespace Fandango.Session

open System
open Fonia.Music
open Fandango
open Fandango.Kernel

module Decide =

    /// <summary>
    /// Two results as one, with the faults of both together when both are bad.
    /// </summary>
    /// <param name="first">The first result.</param>
    /// <param name="second">The second result.</param>
    /// <returns>Both values, or every fault of both in order.</returns>
    let private both first second =
        match first, second with
        | Ok one, Ok other -> Ok(one, other)
        | Error one, Error other -> Error(one @ other)
        | Error faults, Ok _ -> Error faults
        | Ok _, Error faults -> Error faults

    /// <summary>
    /// A part that may enter a place: one that can be played and has something in it.
    /// </summary>
    /// <param name="slot">The place it is meant for.</param>
    /// <param name="part">The part.</param>
    /// <returns>The same part, or every fault it carries.</returns>
    let private playable slot part =
        match part with
        | Part.Faulty faults -> Error [ PartFaulty(slot, faults) ]
        | Part.Playable pattern ->
            match Pattern.extent pattern with
            | Empty -> Error [ PartHasNothing slot ]
            | Finite _
            | Endless -> Ok part

    /// <summary>
    /// The plan that holds in a place at a beat.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <param name="beat">The beat.</param>
    /// <param name="session">The session.</param>
    /// <returns>The plan in force, silence for a place that was never given anything.</returns>
    let private planIn slot beat session =
        session.Placements
        |> Map.tryFind slot
        |> Option.map (Placement.planAt beat)
        |> Option.defaultValue Silent

    /// <summary>
    /// The bar line a gesture lands on, as a result that a command can join with its other results.
    /// </summary>
    /// <param name="now">The position read.</param>
    /// <param name="session">The session.</param>
    /// <returns>The bar line, or the refusal.</returns>
    let private onBar now session =
        Landing.bar now session.Handed |> Result.mapError List.singleton

    /// <summary>
    /// The beat a mute, a solo or a level lands on, as a result that a command can join with its other results.
    /// </summary>
    /// <param name="now">The position read.</param>
    /// <param name="session">The session.</param>
    /// <returns>The beat, or the refusal.</returns>
    let private onBeat now session =
        Landing.beat now session.Handed |> Result.mapError List.singleton

    /// <summary>
    /// The moment of a decision that lands somewhere, with the reply that tells where.
    /// </summary>
    /// <param name="now">The position read.</param>
    /// <param name="landing">The landing.</param>
    /// <param name="decision">The decision.</param>
    /// <param name="reply">The reply.</param>
    /// <returns>The moment and the reply.</returns>
    let private moment now landing decision reply =
        { Given = now; Lands = landing; Applied = decision }, reply

    /// <summary>
    /// A part put into a place by a function, decided in the plan that will hold at the landing.
    /// </summary>
    /// <param name="now">The position read.</param>
    /// <param name="session">The session.</param>
    /// <param name="slot">The place.</param>
    /// <param name="change">The function from the part now playing to the part that replaces it.</param>
    /// <param name="decide">The decision to make of the part that the function gave.</param>
    /// <returns>The moment and the reply, or every fault.</returns>
    let private changed now session slot change decide =
        onBar now session
        |> Result.bind (fun landing ->
            match planIn slot landing session with
            | Silent -> Error [ NothingPlaying slot ]
            | Plays part ->
                playable slot (change part)
                |> Result.map (fun made ->
                    moment now landing (decide (slot, Part.begunAt landing [ part ] made)) (Landed [ slot, landing ])))

    /// <summary>
    /// What a command decides in a session, without moving the session.
    /// </summary>
    /// <param name="now">The position the caller read, in beats.</param>
    /// <param name="session">The session.</param>
    /// <param name="command">The command.</param>
    /// <returns>The moment to record and the reply, or every fault found together.</returns>
    /// <example><code>Decide.command Rational.zero (Session.empty (Seed 0UL)) (Retempo 132.0)</code></example>
    let command now session command =
        match command with
        | Play(slot, part) ->
            both (onBar now session) (playable slot part)
            |> Result.map (fun (landing, made) -> moment now landing (Played(slot, Part.begunAt landing [] made)) (Landed [ slot, landing ]))
        | Stop slot ->
            onBar now session
            |> Result.bind (fun landing ->
                match planIn slot landing session with
                | Silent -> Error [ NothingPlaying slot ]
                | Plays _ -> Ok(moment now landing (Stopped slot) (Landed [ slot, landing ])))
        | Mute slot ->
            onBeat now session
            |> Result.map (fun landing ->
                let held = session.Placements |> Map.tryFind slot |> Option.defaultValue Placement.empty
                moment now landing (Gated slot) (Muting(slot, Placement.flipped landing held, landing)))
        | Solo slot ->
            onBeat now session
            |> Result.map (fun landing ->
                moment now landing (Spotlit slot) (Spotting(slot, Soloing.after landing slot session.Soloing, landing)))
        | Level(slot, gain) ->
            match Double.IsFinite(float gain) with
            | false -> Error [ LevelNotUsable(float gain) ]
            | true ->
                onBeat now session
                |> Result.map (fun landing -> moment now landing (Levelled(slot, gain)) (Levelling(slot, gain, landing)))
        | Change(slot, change) -> changed now session slot change Changed
        | Once(slot, change) -> changed now session slot change Onced
        | Undo slot ->
            onBar now session
            |> Result.bind (fun landing ->
                match session.Placements |> Map.tryFind slot |> Option.map _.Past with
                | None
                | Some [] -> Error [ NothingToUndo slot ]
                | Some(_ :: _) -> Ok(moment now landing (Reverted slot) (Landed [ slot, landing ])))
        | Retempo bpm ->
            both (onBar now session) (Pace.make bpm |> Result.mapError List.singleton)
            |> Result.map (fun (landing, pace) -> moment now landing (Retimed pace) (Retiming(pace, landing)))
        | Switch pairs ->
            let parts =
                pairs
                |> List.map (fun (slot, part) -> playable slot part |> Result.map (fun made -> slot, made))
                |> Gather.all

            let nothing =
                match pairs with
                | [] -> Error [ NothingToSwitch ]
                | _ :: _ -> Ok()

            both (onBar now session) (both nothing parts)
            |> Result.map (fun (landing, ((), made)) ->
                let begun = made |> List.map (fun (slot, part) -> slot, Part.begunAt landing [] part)
                moment now landing (Committed begun) (Landed(made |> List.map (fun (slot, _) -> slot, landing))))
