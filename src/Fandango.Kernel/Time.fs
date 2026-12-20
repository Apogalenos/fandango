namespace Fandango.Kernel

open System.Numerics
open Fonia.Music

module Time =

    let beatsPerBar = Rational.ofInteger 4I

    let private floatLimit = BigInteger.Pow(2I, 53)

    /// <summary>
    /// A whole number as a fraction.
    /// </summary>
    /// <param name="value">The whole number.</param>
    /// <returns>The fraction.</returns>
    /// <example><code>Time.ofInt 3</code></example>
    let ofInt value = Rational.ofInteger (BigInteger(int64 value))

    /// <summary>
    /// The floor of a whole number's quotient by a whole number above nought, going down below zero.
    /// </summary>
    /// <param name="numerator">The dividend.</param>
    /// <param name="denominator">The divisor, above nought.</param>
    /// <returns>The greatest whole number not above the quotient.</returns>
    let private floorDivide numerator denominator =
        let quotient = numerator / denominator
        let remainder = numerator % denominator

        match sign remainder with
        | -1 -> quotient - 1I
        | _ -> quotient

    /// <summary>
    /// The floor of a fraction divided by a length.
    /// </summary>
    /// <param name="dividend">The fraction to divide.</param>
    /// <param name="divisor">The length to divide by.</param>
    /// <returns>The greatest whole number not above the quotient.</returns>
    /// <example><code>Length.make (Time.ofInt 2) |> Result.map (Time.floor (Time.ofInt 7))</code></example>
    let floor dividend (Length.Duration divisor) =
        let (Rational.Fraction(dividendNumerator, dividendDenominator)) = dividend
        let (Rational.Fraction(divisorNumerator, divisorDenominator)) = divisor
        floorDivide (dividendNumerator * divisorDenominator) (dividendDenominator * divisorNumerator)

    /// <summary>
    /// What is left of a fraction after the greatest whole number of lengths has been taken out of it.
    /// </summary>
    /// <param name="dividend">The fraction.</param>
    /// <param name="divisor">The length.</param>
    /// <returns>The remainder, from nought up to but not including the length.</returns>
    /// <example><code>Length.make (Time.ofInt 2) |> Result.map (Time.modulo (Time.ofInt 7))</code></example>
    let modulo dividend divisor =
        let (Length.Duration size) = divisor
        Rational.subtract dividend (Rational.multiply size (Rational.ofInteger (floor dividend divisor)))

    /// <summary>
    /// The greatest fraction that goes into both of two fractions a whole number of times.
    /// </summary>
    /// <param name="first">The first fraction.</param>
    /// <param name="second">The second fraction.</param>
    /// <returns>The greatest common divisor, not below nought.</returns>
    /// <example><code>Time.gcd (Time.ofInt 2) (Time.ofInt 3)</code></example>
    let gcd first second = Fractions.gcd first second

    /// <summary>
    /// A fraction as the float that is its numerator divided by its denominator.
    /// </summary>
    /// <param name="value">The fraction.</param>
    /// <returns>The float, or the fault when the numerator or the denominator is beyond two to the power fifty-three.</returns>
    /// <example><code>Time.ofInt 3 |> Time.toFloat</code></example>
    let toFloat value =
        let (Rational.Fraction(numerator, denominator)) = value

        match BigInteger.Abs numerator > floatLimit || denominator > floatLimit with
        | true -> Error BeyondExactFloat
        | false -> Ok(float numerator / float denominator)

    /// <summary>
    /// Bars as beats.
    /// </summary>
    /// <param name="bars">The number of bars.</param>
    /// <returns>The same time in beats.</returns>
    /// <example><code>Time.ofInt 3 |> Time.ofBars</code></example>
    let ofBars bars = Rational.multiply bars beatsPerBar

    /// <summary>
    /// The sum of two fractions.
    /// </summary>
    /// <param name="first">The first fraction.</param>
    /// <param name="second">The second fraction.</param>
    /// <returns>The sum.</returns>
    let internal plus first second = Rational.add first second

    /// <summary>
    /// The difference of two fractions.
    /// </summary>
    /// <param name="first">The fraction taken from.</param>
    /// <param name="second">The fraction taken away.</param>
    /// <returns>The difference.</returns>
    let internal minus first second = Rational.subtract first second

    /// <summary>
    /// The product of two fractions.
    /// </summary>
    /// <param name="first">The first fraction.</param>
    /// <param name="second">The second fraction.</param>
    /// <returns>The product.</returns>
    let internal times first second = Rational.multiply first second

    /// <summary>
    /// A fraction divided by a length, which is never nought.
    /// </summary>
    /// <param name="dividend">The fraction to divide.</param>
    /// <param name="divisor">The length to divide by.</param>
    /// <returns>The quotient.</returns>
    let internal over dividend (Length.Duration divisor) =
        let (Rational.Fraction(dividendNumerator, dividendDenominator)) = dividend
        let (Rational.Fraction(divisorNumerator, divisorDenominator)) = divisor
        Fractions.ofKnownRatio (dividendNumerator * divisorDenominator) (dividendDenominator * divisorNumerator)

    /// <summary>
    /// A fraction from a whole number over a count, which is never nought.
    /// </summary>
    /// <param name="numerator">The numerator.</param>
    /// <param name="denominator">The count that is the denominator.</param>
    /// <returns>The fraction.</returns>
    let internal ratio numerator (Count.Times denominator) = Fractions.ofKnownRatio (BigInteger(int64 numerator)) (BigInteger(int64 denominator))

    /// <summary>
    /// The opposite of a fraction.
    /// </summary>
    /// <param name="value">The fraction.</param>
    /// <returns>The fraction of the other sign.</returns>
    let internal negate value = Rational.subtract Rational.zero value

    /// <summary>
    /// Whether a fraction is before another.
    /// </summary>
    /// <param name="first">The first fraction.</param>
    /// <param name="second">The second fraction.</param>
    /// <returns>True when the first is below the second.</returns>
    let internal below first second = Rational.compare first second < 0

    /// <summary>
    /// Whether a fraction is not after another.
    /// </summary>
    /// <param name="first">The first fraction.</param>
    /// <param name="second">The second fraction.</param>
    /// <returns>True when the first is not above the second.</returns>
    let internal atMost first second = Rational.compare first second <= 0

    /// <summary>
    /// The earlier of two fractions.
    /// </summary>
    /// <param name="first">The first fraction.</param>
    /// <param name="second">The second fraction.</param>
    /// <returns>The lower.</returns>
    let internal earlier first second =
        match below second first with
        | true -> second
        | false -> first

    /// <summary>
    /// The later of two fractions.
    /// </summary>
    /// <param name="first">The first fraction.</param>
    /// <param name="second">The second fraction.</param>
    /// <returns>The higher.</returns>
    let internal later first second =
        match below first second with
        | true -> second
        | false -> first

    /// <summary>
    /// A fraction from a whole number over a whole number above nought.
    /// </summary>
    /// <param name="numerator">The numerator.</param>
    /// <param name="denominator">The denominator, above nought.</param>
    /// <returns>The fraction.</returns>
    let internal fraction numerator denominator =
        Fractions.ofKnownRatio (BigInteger(int64 numerator)) (BigInteger(int64 denominator))
