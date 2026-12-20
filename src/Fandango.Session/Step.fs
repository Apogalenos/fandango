namespace Fandango.Session

open Fonia.Music
open Fandango.Kernel

/// <summary>
/// How far ahead of the sound the future is handed on.
/// </summary>
type Policy =
    {
        /// The samples ahead of what was heard at which the next bar is handed on.
        Lead: int64
    }

module Step =

    /// <summary>
    /// The first bar line after a beat.
    /// </summary>
    /// <param name="beat">The beat, not below nought.</param>
    /// <returns>The bar line that is after the beat, never the beat itself.</returns>
    /// <example><code>Step.nextBar Rational.zero</code></example>
    let nextBar beat =
        let (Rational.Fraction(beatsInBar, _)) = Time.beatsPerBar
        let upper = Beat.ceilingTo beatsInBar beat

        match upper = beat with
        | true -> Rational.add upper (Rational.ofInteger beatsInBar)
        | false -> upper

    /// <summary>
    /// One step of the future: when what was heard and the lead reach the start of the next unhanded stretch, that stretch up to the next bar line is handed on.
    /// </summary>
    /// <param name="policy">How far ahead to hand on.</param>
    /// <param name="heard">The samples heard so far.</param>
    /// <param name="session">The session.</param>
    /// <returns>The session with the stretch handed, and the stretch; or the session as it was and nothing; or the refusal of a beat beyond the clock.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Step.once { Lead = 48000L } 0L</code></example>
    let once policy heard session =
        Clock.make session.Tempos
        |> Result.bind (fun clock -> Clock.sampleOf session.Handed clock)
        |> Result.bind (fun startsAt ->
            match heard + policy.Lead >= startsAt with
            | false -> Ok(session, None)
            | true ->
                let until = nextBar session.Handed

                Window.ahead until session
                |> Result.map (fun (moved, events) ->
                    moved, Some { Since = session.Handed; Until = until; Events = events }))
