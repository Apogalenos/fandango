namespace Fandango

open Fandango.Playing

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Part =

    /// <summary>
    /// A part played into a place of the band: it takes over from the next bar, and what was there is kept for an undo.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <param name="part">The part, made from typed notes or from a text.</param>
    /// <returns>What the session answered: the bar the part lands at, or every reason it was declined, a fault in the part first among them; a declined part changes nothing.</returns>
    /// <example><code>[ A3; E4; C4; A4 ] |> Notes.on sound |> Part.play Band.lead</code></example>
    let play slot part = Verbs.play (Home.current ()) slot part

    /// <summary>
    /// A place muted from the next beat, or let through again when it was muted.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <returns>What the session answered: the beat the gate changes at, or why not.</returns>
    /// <example><code>Band.hats |> Part.mute</code></example>
    let mute slot = Verbs.mute (Home.current ()) slot

    /// <summary>
    /// A place singled out from the next beat to be heard alone, or let back among the others when it was.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <returns>What the session answered: the beat it changes at, or why not.</returns>
    /// <example><code>Band.kick |> Part.solo</code></example>
    let solo slot = Verbs.solo (Home.current ()) slot

    /// <summary>
    /// A place's level set in decibels from the next beat.
    /// </summary>
    /// <param name="gain">The level in decibels.</param>
    /// <param name="slot">The place.</param>
    /// <returns>What the session answered: the beat the level changes at, or why not.</returns>
    /// <example><code>Band.bass |> Part.level -3.0&lt;dB&gt;</code></example>
    let level gain slot = Verbs.level (Home.current ()) gain slot

    /// <summary>
    /// A place made silent from the next bar.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <returns>What the session answered: the bar it stops at, or that nothing played there.</returns>
    /// <example><code>Band.kick |> Part.stop</code></example>
    let stop slot = Verbs.stop (Home.current ()) slot

    /// <summary>
    /// A part and the place it is meant for, for several to be committed together by Live.switch.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <param name="part">The part.</param>
    /// <returns>The place and the part as a pair.</returns>
    /// <example><code>part |> Part.into Band.bass</code></example>
    let into slot part = slot, part
