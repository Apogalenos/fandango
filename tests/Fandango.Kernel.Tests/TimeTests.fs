module Fandango.Kernel.Tests.TimeTests

open System.Numerics
open Xunit
open FsCheck
open FsCheck.FSharp
open Fonia.Music
open Fandango.Kernel
open Fandango.Kernel.Tests.Fixtures

[<Fact>]
/// <summary>
/// Seven halves over two is one and three quarters, whose floor is one.
/// </summary>
let ``the floor of seven halves over two is one`` () =
    Assert.Equal(1I, Time.floor (rat 7 2) (lengthOf 2 1))

[<Fact>]
/// <summary>
/// Minus a half over one is minus a half, whose floor is minus one: below zero the floor goes down, not towards zero.
/// </summary>
let ``the floor of minus a half over one is minus one`` () =
    Assert.Equal(-1I, Time.floor (rat -1 2) (lengthOf 1 1))

[<Fact>]
/// <summary>
/// A whole multiple has its own quotient as floor, in both signs.
/// </summary>
let ``the floor of an exact multiple is the quotient`` () =
    Assert.Equal(-3I, Time.floor (rat -6 1) (lengthOf 2 1))
    Assert.Equal(3I, Time.floor (rat 6 1) (lengthOf 2 1))
    Assert.Equal(0I, Time.floor (rat 0 1) (lengthOf 5 1))

[<Fact>]
/// <summary>
/// Minus a half modulo two is three halves, never negative.
/// </summary>
let ``minus a half modulo two is three halves`` () =
    Assert.Equal(rat 3 2, Time.modulo (rat -1 2) (lengthOf 2 1))

[<Fact>]
/// <summary>
/// A fraction modulo a fraction keeps the remainder inside the divisor.
/// </summary>
let ``seven thirds modulo two thirds is one third`` () =
    Assert.Equal(rat 1 3, Time.modulo (rat 7 3) (lengthOf 2 3))

[<Fact>]
/// <summary>
/// The greatest common divisor of two fractions is the greatest fraction that goes into both a whole number of times.
/// </summary>
let ``the gcd of a half and a third is a sixth`` () =
    Assert.Equal(rat 1 6, Time.gcd (rat 1 2) (rat 1 3))

[<Fact>]
/// <summary>
/// A fraction that goes into the other is the gcd.
/// </summary>
let ``the gcd of a quarter and three quarters is a quarter`` () =
    Assert.Equal(rat 1 4, Time.gcd (rat 1 4) (rat 3 4))

[<Fact>]
/// <summary>
/// Two coprime whole numbers have one as gcd.
/// </summary>
let ``the gcd of two and three is one`` () =
    Assert.Equal(whole 1, Time.gcd (whole 2) (whole 3))

[<Fact>]
/// <summary>
/// Nought goes into everything, so the gcd with nought is the other fraction.
/// </summary>
let ``the gcd with nought is the other fraction`` () =
    Assert.Equal(rat 2 3, Time.gcd (whole 0) (rat 2 3))
    Assert.Equal(whole 0, Time.gcd (whole 0) (whole 0))

[<Fact>]
/// <summary>
/// Four thirds as a float is the very float that four divided by three gives, bit for bit.
/// </summary>
let ``four thirds as a float has the bits of four over three`` () =
    Assert.Equal(Ok(System.BitConverter.DoubleToInt64Bits(4.0 / 3.0)), Time.toFloat (rat 4 3) |> Result.map System.BitConverter.DoubleToInt64Bits)

[<Fact>]
/// <summary>
/// A numerator or a denominator above two to the power fifty-three cannot be turned into a float without rounding, and is refused.
/// </summary>
let ``a fraction beyond two to the fifty-third is refused as a float`` () =
    let limit = BigInteger.Pow(2I, 53)
    let beyond = Rational.make (limit + 1I) 1I |> Option.defaultWith (fun () -> failwith "nought")
    let thin = Rational.make 1I (limit + 1I) |> Option.defaultWith (fun () -> failwith "nought")
    let atLimit = Rational.make limit 1I |> Option.defaultWith (fun () -> failwith "nought")
    Assert.Equal(Error BeyondExactFloat, Time.toFloat beyond)
    Assert.Equal(Error BeyondExactFloat, Time.toFloat thin)
    Assert.Equal(Ok(9007199254740992.0), Time.toFloat atLimit)

[<Fact>]
/// <summary>
/// Minus a half as a float is minus a half.
/// </summary>
let ``a negative fraction as a float keeps its sign`` () =
    Assert.Equal(Ok -0.5, Time.toFloat (rat -1 2))

[<Fact>]
/// <summary>
/// Three bars are twelve beats, and a bar is four beats.
/// </summary>
let ``three bars are twelve beats`` () =
    Assert.Equal(whole 12, Time.ofBars (whole 3))
    Assert.Equal(whole 4, Time.beatsPerBar)
    Assert.Equal(rat 6 1, Time.ofBars (rat 3 2))

[<Fact>]
/// <summary>
/// For fractions of either sign, the dividend is the quotient times the divisor plus a remainder from zero up to the divisor.
/// </summary>
let ``a dividend is the floor quotient times the divisor plus a remainder inside the divisor`` () =
    let fractions =
        gen {
            let! numerator = Gen.choose (-500, 500)
            let! denominator = Gen.choose (1, 40)
            return rat numerator denominator
        }

    let divisors =
        gen {
            let! numerator = Gen.choose (1, 60)
            let! denominator = Gen.choose (1, 40)
            return lengthOf numerator denominator
        }

    let holds (dividend, divisor) =
        let (Length.Duration size) = divisor
        let quotient = Time.floor dividend divisor
        let remainder = Time.modulo dividend divisor
        let rebuilt = Rational.add (Rational.multiply (Rational.ofInteger quotient) size) remainder
        rebuilt = dividend && Rational.compare remainder Rational.zero >= 0 && Rational.compare remainder size < 0

    Check.QuickThrowOnFailure(Prop.forAll (Arb.fromGen (Gen.zip fractions divisors)) holds)

[<Fact>]
/// <summary>
/// The gcd of two positive fractions goes into both a whole number of times, and is the greatest that does.
/// </summary>
let ``the gcd goes into both a whole number of times and nothing greater does`` () =
    let fractions =
        gen {
            let! numerator = Gen.choose (1, 200)
            let! denominator = Gen.choose (1, 40)
            return rat numerator denominator
        }

    let holds (first, second) =
        let divisor = Time.gcd first second
        let size = Length.make divisor |> good
        let firstTimes = Time.floor first size
        let secondTimes = Time.floor second size
        Time.modulo first size = Rational.zero
        && Time.modulo second size = Rational.zero
        && BigInteger.GreatestCommonDivisor(firstTimes, secondTimes) = 1I

    Check.QuickThrowOnFailure(Prop.forAll (Arb.fromGen (Gen.zip fractions fractions)) holds)
