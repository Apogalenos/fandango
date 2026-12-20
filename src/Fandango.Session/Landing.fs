namespace Fandango.Session

open Fonia.Music
open Fandango.Kernel

module Landing =

    /// <summary>
    /// The first multiple of a size that is at or after both the position read and the beat handed, when neither is below nought.
    /// </summary>
    /// <param name="size">The size in beats, above nought.</param>
    /// <param name="now">The position the caller read.</param>
    /// <param name="handed">The beat up to which events have been handed.</param>
    /// <returns>The landing, or the refusal of a position below nought.</returns>
    let private ceilingAt size now handed =
        match Beat.below now Rational.zero, Beat.below handed Rational.zero with
        | true, _ -> Error(PositionBelowZero now)
        | _, true -> Error(PositionBelowZero handed)
        | false, false -> Ok(Beat.ceilingTo size (Beat.later now handed))

    /// <summary>
    /// The bar line at which a change of a part takes effect: the first one at or after both the position and the beat handed.
    /// </summary>
    /// <param name="now">The position the caller read.</param>
    /// <param name="handed">The beat up to which events have been handed.</param>
    /// <returns>The bar line in beats, or the refusal of a position below nought.</returns>
    /// <example><code>Landing.bar (Beat.ratio 11 2) Rational.zero</code></example>
    let bar now handed =
        let (Rational.Fraction(beatsInBar, _)) = Time.beatsPerBar
        ceilingAt beatsInBar now handed

    /// <summary>
    /// The beat at which a mute, a solo or a level takes effect: the first whole beat at or after both the position and the beat handed.
    /// </summary>
    /// <param name="now">The position the caller read.</param>
    /// <param name="handed">The beat up to which events have been handed.</param>
    /// <returns>The beat, or the refusal of a position below nought.</returns>
    /// <example><code>Landing.beat (Beat.ratio 11 2) Rational.zero</code></example>
    let beat now handed = ceilingAt 1I now handed
