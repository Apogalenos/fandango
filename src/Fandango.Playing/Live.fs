namespace Fandango

open Fandango.Playing

module Live =

    /// <summary>
    /// A change of music on paper applied to what a place is playing: it takes effect from the next bar, on the part in force there.
    /// </summary>
    /// <param name="how">The change, any function from a part to a part.</param>
    /// <param name="slot">The place.</param>
    /// <returns>What the session answered: the bar it lands at, or every reason it was declined; a change that makes a faulty part, or a place that plays nothing, changes nothing.</returns>
    /// <example><code>Band.hats |> Live.change (Part.swing 58&lt;pct&gt;)</code></example>
    let change how slot = Verbs.change (Home.current ()) how slot

    /// <summary>
    /// A change of music applied for one bar from where it lands, after which the place plays what it did.
    /// </summary>
    /// <param name="how">The change, any function from a part to a part.</param>
    /// <param name="slot">The place.</param>
    /// <returns>What the session answered: the bar it lands at, or every reason it was declined.</returns>
    /// <example><code>Band.clap |> Live.once (Part.turn 1&lt;step&gt;)</code></example>
    let once how slot = Verbs.once (Home.current ()) how slot

    /// <summary>
    /// The last decision about a place taken back from the next bar, while the clock goes on.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <returns>What the session answered: the bar it lands at, or that there was nothing to undo.</returns>
    /// <example><code>Band.bass |> Live.undo</code></example>
    let undo slot = Verbs.undo (Home.current ()) slot

    /// <summary>
    /// The pace changed from the next bar.
    /// </summary>
    /// <param name="bpm">The beats a minute.</param>
    /// <returns>What the session answered: the bar the pace changes at, or why not.</returns>
    /// <example><code>132.0&lt;bpm&gt; |> Live.tempo</code></example>
    let tempo bpm = Verbs.tempo (Home.current ()) bpm

    /// <summary>
    /// Several parts committed together on one bar, each into its place.
    /// </summary>
    /// <param name="parts">The parts, each made into its place by Part.into.</param>
    /// <returns>What the session answered: the bar they land at, or every reason they were declined.</returns>
    /// <example><code>[ part |> Part.into Band.bass; part |> Part.into Band.kick ] |> Live.switch</code></example>
    let switch parts = Verbs.switch (Home.current ()) parts
