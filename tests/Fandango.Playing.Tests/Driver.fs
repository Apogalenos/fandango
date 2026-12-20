module Fandango.Playing.Tests.Driver

open Fonia.Music
open Fandango.Playing
open Fandango.Session

/// <summary>
/// A line a player types, and the sample the sound has reached when it is typed.
/// </summary>
[<NoEquality; NoComparison>]
type Line =
    {
        /// The samples heard when the line is typed.
        Sample: int64
        /// The line, run against the installed home.
        Does: unit -> Reply
    }

/// <summary>
/// What a simulated player did over a run: the stretches handed on, and what each line answered.
/// </summary>
type Played =
    {
        /// The stretches the sink took, oldest first.
        Received: Handover list
        /// What each line answered, in the order the lines were typed.
        Replies: Reply list
    }

/// <summary>
/// The home whose heard position is a fixed sample, over a cell.
/// </summary>
/// <param name="cell">The cell.</param>
/// <param name="sample">The samples heard.</param>
/// <returns>The home.</returns>
let homeAt cell sample =
    { Cell = cell; Heard = { Position = fun () -> sample } }

/// <summary>
/// A line run against the cell at the sample it was typed at.
/// </summary>
/// <param name="cell">The cell.</param>
/// <param name="line">The line.</param>
/// <returns>What the line answered.</returns>
let typed cell line =
    Home.install (homeAt cell line.Sample)
    line.Does()

/// <summary>
/// Every stretch that is due handed on, one bar at a time, the session kept in the cell.
/// </summary>
/// <param name="policy">How far ahead to hand on.</param>
/// <param name="cell">The cell.</param>
/// <param name="heard">The samples heard.</param>
/// <param name="received">The stretches handed so far.</param>
/// <returns>The stretches handed so far and those handed now.</returns>
let rec private handed policy cell heard received =
    match Step.once policy heard (cell.Read()) with
    | Error refusals -> failwith $"the step refused: {refusals}"
    | Ok(_, None) -> received
    | Ok(moved, Some handover) ->
        cell.Swap(fun _ -> moved, Landed []) |> ignore

        match Beat.below (cell.Read()).Handed handover.Until with
        | true -> failwith "the cell did not keep the step it was given"
        | false -> handed policy cell heard (received @ [ handover ])

/// <summary>
/// A run of lines against a cell over a clock that is a value: at each sample heard the lines that are due are typed, then the stretches that are due are handed on.
/// </summary>
/// <param name="policy">How far ahead to hand on.</param>
/// <param name="cell">The cell.</param>
/// <param name="lines">The lines, in the order of their samples.</param>
/// <param name="positions">The samples heard at each step, ascending.</param>
/// <returns>What was handed on and what the lines answered.</returns>
let stepped policy cell lines positions =
    positions
    |> List.fold
        (fun (waiting, played) heard ->
            let due, later = waiting |> List.partition (fun line -> line.Sample <= heard)
            let replies = due |> List.map (typed cell)
            later, { Received = handed policy cell heard played.Received; Replies = played.Replies @ replies })
        (lines, { Received = []; Replies = [] })
    |> snd
