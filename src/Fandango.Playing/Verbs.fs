namespace Fandango.Playing

open Fonia
open Fandango
open Fandango.Session

module Verbs =

    /// <summary>
    /// A command given to the session in a home, at the beat the sound has reached.
    /// </summary>
    /// <param name="home">The home.</param>
    /// <param name="command">The command.</param>
    /// <returns>What the session answered: where each part lands, or every reason it was declined.</returns>
    /// <remarks>
    /// The beat is read from the home's heard position by the session's own clock, inside the swap, so that a command that waits for another is given at the beat the session it meets had.
    /// </remarks>
    /// <example><code>Verbs.give home (Retempo 132.0)</code></example>
    let give home command =
        home.Cell.Swap(fun session ->
            match Clock.make session.Tempos with
            | Error refusals -> session, Declined refusals
            | Ok clock -> Session.apply (Clock.beatAt (home.Heard.Position()) clock) command session)

    /// <summary>
    /// A part played into a place.
    /// </summary>
    /// <param name="home">The home.</param>
    /// <param name="slot">The place.</param>
    /// <param name="part">The part.</param>
    /// <returns>The session's answer.</returns>
    /// <example><code>Verbs.play home Band.bass part</code></example>
    let play home slot part = give home (Play(slot, part))

    /// <summary>
    /// A place muted, or let through again when it was muted.
    /// </summary>
    /// <param name="home">The home.</param>
    /// <param name="slot">The place.</param>
    /// <returns>The session's answer.</returns>
    /// <example><code>Verbs.mute home Band.hats</code></example>
    let mute home slot = give home (Mute slot)

    /// <summary>
    /// A place singled out to be heard alone, or let back among the others when it was.
    /// </summary>
    /// <param name="home">The home.</param>
    /// <param name="slot">The place.</param>
    /// <returns>The session's answer.</returns>
    /// <example><code>Verbs.solo home Band.kick</code></example>
    let solo home slot = give home (Solo slot)

    /// <summary>
    /// A place's level set.
    /// </summary>
    /// <param name="home">The home.</param>
    /// <param name="gain">The level in decibels.</param>
    /// <param name="slot">The place.</param>
    /// <returns>The session's answer.</returns>
    /// <example><code>Verbs.level home -3.0&lt;dB&gt; Band.bass</code></example>
    let level home gain slot = give home (Level(slot, gain))

    /// <summary>
    /// A place made silent.
    /// </summary>
    /// <param name="home">The home.</param>
    /// <param name="slot">The place.</param>
    /// <returns>The session's answer.</returns>
    /// <example><code>Verbs.stop home Band.kick</code></example>
    let stop home slot = give home (Stop slot)

    /// <summary>
    /// What a place plays changed by a change of music on paper, applied to what plays there when it lands.
    /// </summary>
    /// <param name="home">The home.</param>
    /// <param name="how">The change of a part.</param>
    /// <param name="slot">The place.</param>
    /// <returns>The session's answer.</returns>
    /// <example><code>Verbs.change home (Part.swing 58&lt;pct&gt;) Band.hats</code></example>
    let change home how slot = give home (Change(slot, how))

    /// <summary>
    /// A change of a part that lasts one bar from where it lands.
    /// </summary>
    /// <param name="home">The home.</param>
    /// <param name="how">The change of a part.</param>
    /// <param name="slot">The place.</param>
    /// <returns>The session's answer.</returns>
    /// <example><code>Verbs.once home (Part.turn 2&lt;step&gt;) Band.clap</code></example>
    let once home how slot = give home (Once(slot, how))

    /// <summary>
    /// A place's last decision taken back.
    /// </summary>
    /// <param name="home">The home.</param>
    /// <param name="slot">The place.</param>
    /// <returns>The session's answer.</returns>
    /// <example><code>Verbs.undo home Band.bass</code></example>
    let undo home slot = give home (Undo slot)

    /// <summary>
    /// The pace changed, in beats a minute.
    /// </summary>
    /// <param name="home">The home.</param>
    /// <param name="bpm">The beats a minute.</param>
    /// <returns>The session's answer.</returns>
    /// <example><code>Verbs.tempo home 132.0&lt;bpm&gt;</code></example>
    let tempo home bpm = give home (Retempo(bpm / 1.0<bpm>))

    /// <summary>
    /// Several parts committed together on one bar.
    /// </summary>
    /// <param name="home">The home.</param>
    /// <param name="parts">The parts, each with its place.</param>
    /// <returns>The session's answer.</returns>
    /// <example><code>Verbs.switch home [ Band.bass, part ]</code></example>
    let switch home parts = give home (Switch parts)
