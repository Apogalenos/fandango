namespace Fandango.Playing

open System.Threading
open Fandango.Session

module Atom =

    /// <summary>
    /// What a cell holds now.
    /// </summary>
    /// <param name="held">The cell.</param>
    /// <returns>The value held.</returns>
    /// <example><code>ref 1 |> Atom.read</code></example>
    let read (held: 'a ref) = Volatile.Read(&held.contents)

    /// <summary>
    /// A total function applied to what a cell holds and its result kept, atomically.
    /// </summary>
    /// <param name="change">The function: from what the cell held to what it holds next and what is answered.</param>
    /// <param name="held">The cell.</param>
    /// <returns>The answer of the attempt that was kept.</returns>
    /// <remarks>
    /// The function is applied again to the newer value when another swap got in between, so it must not have effects; only the attempt that was kept answers.
    /// </remarks>
    /// <example><code>ref 1 |> Atom.swap (fun now -> now + 1, "done")</code></example>
    [<TailCall>]
    let rec swap change (held: 'a ref) =
        let seen = Volatile.Read(&held.contents)
        let moved, answer = change seen

        match obj.ReferenceEquals(Interlocked.CompareExchange(&held.contents, moved, seen), seen) with
        | true -> answer
        | false -> swap change held

module Cells =

    /// <summary>
    /// The one cell that holds a session between two evaluations, behind the port of the session.
    /// </summary>
    /// <param name="session">The session it holds at first.</param>
    /// <returns>The cell: a way to read the session and a way to move it atomically.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Cells.make</code></example>
    let make session =
        let held = ref session

        { Read = fun () -> Atom.read held
          Swap = fun change -> Atom.swap change held }
