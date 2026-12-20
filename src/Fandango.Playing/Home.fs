namespace Fandango.Playing

open Fandango.Kernel
open Fandango.Session

/// <summary>
/// Where the verbs act: the cell that holds the session, and how far the sound has been heard, which is how a verb reads the beat it is given at.
/// </summary>
type Home =
    {
        /// The cell that holds the session.
        Cell: Cell
        /// How far the sound has been heard.
        Heard: Heard
    }

module Home =

    let private first =
        lazy (ref { Cell = Session.empty (Seed 0UL) |> Cells.make; Heard = { Position = fun () -> 0L } })

    /// <summary>
    /// The home the verbs act on now: an empty session in a cell of its own, heard up to nothing, until another is installed.
    /// </summary>
    /// <returns>The home.</returns>
    /// <example><code>Home.current ()</code></example>
    let current () = Atom.read first.Value

    /// <summary>
    /// Puts a home in place of the one in use: what a test, and later the binding to the player, does to make the verbs act on its own cell.
    /// </summary>
    /// <param name="home">The home to use from now on.</param>
    /// <example><code>{ Cell = Session.empty (Seed 0UL) |> Cells.make; Heard = { Position = fun () -> 0L } } |> Home.install</code></example>
    let install home = Atom.swap (fun _ -> home, ()) first.Value
