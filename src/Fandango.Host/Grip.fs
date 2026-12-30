namespace Fandango.Host

/// <summary>
/// A volume or a place of the script that is open under the hand, and what is known of the notes it moves.
/// </summary>
type Grip<'held> =
    {
        /// What is held.
        Subject: 'held
        /// The script the notes were asked for with, or an empty text.
        Asked: string
        /// How many notes it moves, once the player has told.
        Notes: int option
    }

module Grip =

    /// <summary>
    /// Something taken in the hand, of whose notes nothing is known.
    /// </summary>
    /// <param name="held">What is held.</param>
    /// <returns>The grip.</returns>
    /// <example><code>fader |> Grip.on</code></example>
    let on held = { Subject = held; Asked = ""; Notes = None }

    /// <summary>
    /// What the player is to be asked before it can be heard as it moves.
    /// </summary>
    /// <param name="asked">The script that sounds, with what nobody writes in place of what is held.</param>
    /// <param name="grip">The grip.</param>
    /// <returns>The script to ask with, and the grip then. Nothing, when it was asked already: the notes are the same wherever the hand is.</returns>
    /// <example><code>grip |> Grip.asking "let bass = sound |> Part.volume -1.3203125&lt;dB&gt;"</code></example>
    let asking asked grip =
        match asked = grip.Asked with
        | true -> None
        | false -> Some(asked, { grip with Asked = asked })

    /// <summary>
    /// The grip once nothing sounds any more: the notes have to be asked for again.
    /// </summary>
    /// <param name="grip">The grip.</param>
    /// <returns>The grip.</returns>
    /// <example><code>grip |> Grip.silenced</code></example>
    let silenced grip = on grip.Subject

    /// <summary>
    /// What is held, when it is to be heard at once as it moves.
    /// </summary>
    /// <param name="grip">The grip.</param>
    /// <returns>What is held, or nothing when no note is known to move.</returns>
    /// <example><code>grip |> Grip.heard</code></example>
    let heard grip =
        grip.Notes |> Option.filter (fun notes -> notes > 0) |> Option.map (fun _ -> grip.Subject)

    /// <summary>
    /// The grip once another song begins to be heard: what was not found in the one before is asked for again.
    /// </summary>
    /// <param name="grip">The grip.</param>
    /// <returns>The grip.</returns>
    /// <example><code>grip |> Grip.renewed</code></example>
    let renewed grip =
        match heard grip with
        | Some _ -> grip
        | None -> silenced grip

    /// <summary>
    /// What is said under its name when it cannot be heard as it moves.
    /// </summary>
    /// <param name="sounding">Whether a song sounds.</param>
    /// <param name="grip">The grip.</param>
    /// <returns>The words, or an empty text.</returns>
    /// <example><code>grip |> Grip.said true</code></example>
    let said sounding grip =
        match sounding, grip.Notes with
        | true, Some 0 -> "Heard from the next bar"
        | true, None -> "Finding its notes"
        | true, Some _
        | false, _ -> ""
