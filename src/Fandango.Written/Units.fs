namespace Fandango

open System
open System.Numerics
open Fonia
open Fonia.Music
open Fandango.Kernel

[<Measure>]
type step

[<Measure>]
type hit

module internal Units =

    /// <summary>
    /// A number of steps as a plain whole number.
    /// </summary>
    /// <param name="steps">The steps.</param>
    /// <returns>The whole number.</returns>
    let stepsOf (steps: int<step>) = int steps

    /// <summary>
    /// A number of hits as a plain whole number.
    /// </summary>
    /// <param name="hits">The hits.</param>
    /// <returns>The whole number.</returns>
    let hitsOf (hits: int<hit>) = int hits

    /// <summary>
    /// A number of bars as a plain whole number.
    /// </summary>
    /// <param name="bars">The bars.</param>
    /// <returns>The whole number.</returns>
    let barsOf (bars: int<bar>) = int bars

    /// <summary>
    /// A number of beats as a plain float.
    /// </summary>
    /// <param name="beats">The beats.</param>
    /// <returns>The float.</returns>
    let beatsOf (beats: float<beat>) = float beats

    /// <summary>
    /// The beats of one step when a bar is shared into a count of equal steps.
    /// </summary>
    /// <param name="count">The count of steps.</param>
    /// <returns>The beats of one step; nought when the count is not above nought, which the callers refuse before.</returns>
    let share count =
        Rational.divide Time.beatsPerBar (Time.ofInt count) |> Option.defaultValue Rational.zero

    /// <summary>
    /// A float number of beats as an exact fraction, when it is written to a millionth of a beat.
    /// </summary>
    /// <param name="given">The float.</param>
    /// <returns>The fraction, or nothing when the float is not finite, is beyond a billion beats or has more than six decimal places.</returns>
    let exactBeats given =
        match Double.IsFinite given && abs given < 1.0e9 with
        | false -> None
        | true ->
            let scaled = decimal given * 1000000M

            match scaled = Decimal.Truncate scaled with
            | false -> None
            | true -> Rational.make (BigInteger scaled) 1000000I
