namespace Fandango.Host

open System
open System.IO
open Fandango.Scene

/// <summary>
/// Where the habits of the person at this computer are kept between two sessions.
/// </summary>
type Memory =
    {
        /// The habits kept so far.
        Recall: unit -> Habits
        /// Adds habits to those kept.
        Keep: Habits -> unit
    }

/// <summary>
/// What the guesses of one session are made from.
/// </summary>
type Pupil =
    {
        /// What the example songs and the person taught.
        Learnt: Learnt
        /// The habits of the script when it was last learnt from.
        Seen: Lazy<Habits>
    }

module Memory =

    /// <summary>
    /// A memory in a file of plain lines.
    /// </summary>
    /// <param name="path">The file. It need not be there yet.</param>
    /// <returns>The memory.</returns>
    /// <remarks>A file that cannot be read counts as empty, and one that cannot be written is left alone: the guesses then come from the example songs and the open script.</remarks>
    /// <example><code>Memory.inFile "habits.txt"</code></example>
    let inFile path =
        let recall () =
            try
                match File.Exists path with
                | true -> File.ReadAllLines path |> Array.toList |> Habits.ofLines
                | false -> Habits.none
            with
            | :? IOException
            | :? UnauthorizedAccessException -> Habits.none

        { Recall = recall
          Keep =
            fun habits ->
                try
                    match Path.GetDirectoryName(string path) with
                    | null
                    | "" -> ()
                    | folder -> Directory.CreateDirectory folder |> ignore

                    File.WriteAllLines(path, recall () |> Habits.adding 1 habits |> Habits.lines)
                with
                | :? IOException
                | :? UnauthorizedAccessException -> () }

    /// <summary>
    /// The memory of the person using this computer. It never leaves the computer.
    /// </summary>
    /// <returns>The memory.</returns>
    /// <example><code>(Memory.ofThisPerson ()).Recall()</code></example>
    let ofThisPerson () =
        Path.Combine(Environment.GetFolderPath Environment.SpecialFolder.LocalApplicationData, "Fandango", "habits.txt")
        |> inFile

module Pupil =

    let private taught = lazy (Lesson.songs |> Foresight.from)

    /// <summary>
    /// A pupil who knows the example songs and what a memory holds.
    /// </summary>
    /// <param name="memory">The memory.</param>
    /// <returns>The pupil.</returns>
    /// <example><code>Memory.ofThisPerson () |> Pupil.taughtBy</code></example>
    let taughtBy memory =
        { Learnt = taught.Value |> Foresight.knowing (memory.Recall())
          Seen = lazy Habits.none }

    /// <summary>
    /// The pupil when a script is opened that the person did not write.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="pupil">The pupil.</param>
    /// <returns>The pupil, to whom that script teaches nothing.</returns>
    /// <example><code>pupil |> Pupil.opened "let a = 1"</code></example>
    let opened text pupil =
        { pupil with
            Pupil.Seen = lazy (Habits.ofScript text) }

    /// <summary>
    /// The pupil once a script is played, and the habits it shows that the last one did not.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="pupil">The pupil.</param>
    /// <returns>The pupil and the new habits, which are worth keeping.</returns>
    /// <example><code>pupil |> Pupil.played "let a = 1"</code></example>
    let played text pupil =
        let habits = Habits.ofScript text
        let fresh = habits |> Habits.beyond (pupil.Seen.Force())

        { Learnt = pupil.Learnt |> Foresight.knowing fresh
          Seen = lazy habits },
        fresh
