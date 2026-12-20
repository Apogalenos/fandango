module Fandango.Session.Tests.Scripts

open Fonia
open Fonia.Music
open Fandango.Kernel
open Fandango.Session
open Fandango.Session.Tests.Fixtures

let empty = Session.empty seed

/// <summary>
/// A session given a command at a position.
/// </summary>
/// <param name="now">The position as a fraction of a beat.</param>
/// <param name="command">The command.</param>
/// <param name="session">The session.</param>
/// <returns>The session after the command, and the reply.</returns>
let given now command session = Session.apply now command session

/// <summary>
/// A session moved by a script of commands, each at its own position, keeping the replies.
/// </summary>
/// <param name="script">The positions and the commands.</param>
/// <param name="session">The session to start from.</param>
/// <returns>The session at the end and every reply, in order.</returns>
let runFrom script session =
    script
    |> List.fold
        (fun (current, replies) (now, command) ->
            let moved, reply = Session.apply now command current
            moved, replies @ [ reply ])
        (session, [])

/// <summary>
/// A script of commands run on an empty session.
/// </summary>
/// <param name="script">The positions and the commands.</param>
/// <returns>The session at the end and every reply, in order.</returns>
let run script = runFrom script empty

/// <summary>
/// A session with the position handed set, for the tests that need events to have been handed already.
/// </summary>
/// <param name="beat">The beat handed.</param>
/// <param name="session">The session.</param>
/// <returns>The session with that beat handed.</returns>
let handedTo beat session = { session with Handed = beat }

/// <summary>
/// What a place holds in a session.
/// </summary>
/// <param name="place">The place.</param>
/// <param name="session">The session.</param>
/// <returns>The holdings, or the holdings of a place that was never given anything.</returns>
let held place session =
    session.Placements |> Map.tryFind place |> Option.defaultValue Placement.empty

