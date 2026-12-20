namespace Fandango.Kernel

open System.Numerics
open Fonia.Music

module internal Fractions =

    /// <summary>
    /// A fraction from two whole numbers whose denominator is known to be above nought.
    /// </summary>
    /// <param name="numerator">The numerator.</param>
    /// <param name="denominator">The denominator, above nought.</param>
    /// <returns>The fraction; a denominator of nought, which the callers exclude by their types, gives nought.</returns>
    let ofKnownRatio numerator denominator =
        Rational.make numerator denominator |> Option.defaultValue Rational.zero

    /// <summary>
    /// The greatest fraction that goes into both of two fractions a whole number of times.
    /// </summary>
    /// <param name="first">The first fraction.</param>
    /// <param name="second">The second fraction.</param>
    /// <returns>The greatest common divisor, not below nought.</returns>
    let gcd first second =
        let (Rational.Fraction(firstNumerator, firstDenominator)) = first
        let (Rational.Fraction(secondNumerator, secondDenominator)) = second

        ofKnownRatio
            (BigInteger.GreatestCommonDivisor(firstNumerator * secondDenominator, secondNumerator * firstDenominator))
            (firstDenominator * secondDenominator)

/// <summary>
/// A length of time in beats, always above zero.
/// </summary>
type Length = private Length of Rational

/// <summary>
/// A whole number of times, from one.
/// </summary>
type Count = private Count of int

/// <summary>
/// A share from nought to a hundred per cent.
/// </summary>
type Percent = private Percent of int

/// <summary>
/// The seed of a piece's chance: the same seed gives the same choices.
/// </summary>
type Seed = Seed of uint64

module Length =

    /// <summary>
    /// A length from a fraction of a beat.
    /// </summary>
    /// <param name="value">The fraction.</param>
    /// <returns>The length, or the fault when the fraction is not above nought.</returns>
    /// <example><code>Rational.ofInteger 3I |> Length.make</code></example>
    let make value =
        match Rational.compare value Rational.zero with
        | 1 -> Ok(Length value)
        | _ -> Error LengthNotAboveZero

    /// <summary>
    /// The fraction of a beat that a length is, to match on.
    /// </summary>
    /// <param name="value">The length.</param>
    /// <returns>The fraction.</returns>
    let (|Duration|) (Length value) = value

    /// <summary>
    /// The sum of two lengths.
    /// </summary>
    /// <param name="first">The first length.</param>
    /// <param name="second">The second length.</param>
    /// <returns>The length of both one after the other.</returns>
    let internal add first second =
        let (Length one) = first
        let (Length other) = second
        Length(Rational.add one other)

    /// <summary>
    /// A length repeated a count of times.
    /// </summary>
    /// <param name="count">The count.</param>
    /// <param name="length">The length.</param>
    /// <returns>The length of all the repeats.</returns>
    let internal repeated count length =
        let (Count times) = count
        let (Length one) = length
        Length(Rational.multiply (Rational.ofInteger (BigInteger(int64 times))) one)

    /// <summary>
    /// The longer of two lengths.
    /// </summary>
    /// <param name="first">The first length.</param>
    /// <param name="second">The second length.</param>
    /// <returns>The longer.</returns>
    let internal longer first second =
        let (Length one) = first
        let (Length other) = second

        match Rational.compare one other < 0 with
        | true -> second
        | false -> first

    /// <summary>
    /// The shorter of two lengths.
    /// </summary>
    /// <param name="first">The first length.</param>
    /// <param name="second">The second length.</param>
    /// <returns>The shorter.</returns>
    let internal shorter first second =
        let (Length one) = first
        let (Length other) = second

        match Rational.compare other one < 0 with
        | true -> second
        | false -> first

    /// <summary>
    /// The greatest length that goes into both of two lengths a whole number of times.
    /// </summary>
    /// <param name="first">The first length.</param>
    /// <param name="second">The second length.</param>
    /// <returns>The greatest common divisor, which is above nought since both are.</returns>
    let internal greatestCommon first second =
        let (Length one) = first
        let (Length other) = second
        Length(Fractions.gcd one other)

module Count =

    /// <summary>
    /// A count from a whole number.
    /// </summary>
    /// <param name="value">The whole number.</param>
    /// <returns>The count, or the fault when the number is below one.</returns>
    /// <example><code>Count.make 3</code></example>
    let make value =
        match value >= 1 with
        | true -> Ok(Count value)
        | false -> Error(CountBelowOne value)

    /// <summary>
    /// The whole number that a count is, to match on.
    /// </summary>
    /// <param name="value">The count.</param>
    /// <returns>The whole number.</returns>
    let (|Times|) (Count value) = value

module Percent =

    /// <summary>
    /// A share from a whole number of per cent.
    /// </summary>
    /// <param name="value">The whole number.</param>
    /// <returns>The share, or the fault when the number is outside nought to a hundred.</returns>
    /// <example><code>Percent.make 58</code></example>
    let make value =
        match value >= 0 && value <= 100 with
        | true -> Ok(Percent value)
        | false -> Error(PercentOutOfRange value)

    /// <summary>
    /// The whole number of per cent that a share is, to match on.
    /// </summary>
    /// <param name="value">The share.</param>
    /// <returns>The whole number.</returns>
    let (|Share|) (Percent value) = value
