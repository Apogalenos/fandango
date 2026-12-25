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

[<Measure>]
type pct

[<Measure>]
type row

[<Measure>]
type semi

[<Measure>]
type ch

/// <summary>
/// A degree of a turn, as Fonia counts it.
/// </summary>
[<Measure>]
type degree = Fonia.Place.degree

/// <summary>
/// A metre, as Fonia counts it.
/// </summary>
[<Measure>]
type metre = Fonia.Place.metre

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
    /// A number of rows to a beat as a plain whole number.
    /// </summary>
    /// <param name="speed">The rows to a beat.</param>
    /// <returns>The whole number.</returns>
    let rowsOf (speed: int<row / beat>) = int speed

    /// <summary>
    /// A number of rows as a plain whole number.
    /// </summary>
    /// <param name="rows">The rows.</param>
    /// <returns>The whole number.</returns>
    let rowCountOf (rows: int<row>) = int rows

    /// <summary>
    /// A number of semitones as a plain whole number.
    /// </summary>
    /// <param name="distance">The semitones.</param>
    /// <returns>The whole number.</returns>
    let semitonesOf (distance: int<semi>) = int distance

    /// <summary>
    /// A direction as a plain number.
    /// </summary>
    /// <param name="direction">The direction.</param>
    /// <returns>The degrees.</returns>
    let degreesOf (direction: float<degree>) = float direction

    /// <summary>
    /// A distance as a plain number.
    /// </summary>
    /// <param name="distance">The distance.</param>
    /// <returns>The metres.</returns>
    let metresOf (distance: float<metre>) = float distance

    /// <summary>
    /// The number of a channel as a plain whole number.
    /// </summary>
    /// <param name="channel">The channel.</param>
    /// <returns>The whole number.</returns>
    let channelOf (channel: int<ch>) = int channel

    /// <summary>
    /// A share in per cent as a plain whole number.
    /// </summary>
    /// <param name="share">The share.</param>
    /// <returns>The whole number.</returns>
    let pctOf (share: int<pct>) = int share

    /// <summary>
    /// A number of milliseconds as a plain whole number.
    /// </summary>
    /// <param name="time">The milliseconds.</param>
    /// <returns>The whole number.</returns>
    let msOf (time: int<ms>) = int time

    /// <summary>
    /// A whole number as a number of bars, for handing to a function written by a user.
    /// </summary>
    /// <param name="number">The number, counted from one.</param>
    /// <returns>The bar.</returns>
    let barNumbered number = number * 1<bar>

    /// <summary>
    /// A number of whole beats as a plain whole number.
    /// </summary>
    /// <param name="beats">The beats.</param>
    /// <returns>The whole number.</returns>
    let wholeBeatsOf (beats: int<beat>) = int beats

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
    /// A number of decibels as a plain float.
    /// </summary>
    /// <param name="decibels">The decibels.</param>
    /// <returns>The float.</returns>
    let decibelsOf (decibels: float<Fonia.dB>) = float decibels

    /// <summary>
    /// The beats of one step when a stretch of beats is shared into a count of equal steps.
    /// </summary>
    /// <param name="total">The beats shared.</param>
    /// <param name="count">The count of steps.</param>
    /// <returns>The beats of one step; nought when the count is not above nought, which the callers refuse before.</returns>
    let sharing total count =
        Rational.divide total (Time.ofInt count) |> Option.defaultValue Rational.zero

    /// <summary>
    /// The beats of one step when a bar is shared into a count of equal steps.
    /// </summary>
    /// <param name="count">The count of steps.</param>
    /// <returns>The beats of one step; nought when the count is not above nought, which the callers refuse before.</returns>
    let share count = sharing Time.beatsPerBar count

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
