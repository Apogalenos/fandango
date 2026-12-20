module Fandango.Kernel.Tests.SpanTests

open Xunit
open FsCheck
open FsCheck.FSharp
open Fandango.Kernel
open Fandango.Kernel.Tests.Fixtures

/// <summary>
/// The start and the stop of a span as pairs of numerator and denominator, to compare with what was written by hand.
/// </summary>
/// <param name="span">The span.</param>
/// <returns>The start and the stop, each as a fraction.</returns>
let private boundsOf span =
    let (Span.Bounds(start, stop)) = span
    start, stop

[<Fact>]
/// <summary>
/// One to three makes the span from one up to but not including three.
/// </summary>
let ``a span from one to three has those bounds`` () =
    Assert.Equal((whole 1, whole 3), boundsOf (wholeSpan 1 3))

[<Fact>]
/// <summary>
/// A span whose stop is before its start is refused with the one fault that names it.
/// </summary>
let ``a span from three to one is backwards`` () =
    Assert.Equal(Error SpanBackwards, Span.make (whole 3) (whole 1))

[<Fact>]
/// <summary>
/// A span of no length is allowed: it asks about no time at all.
/// </summary>
let ``a span from two to two is allowed`` () =
    Assert.Equal(Ok((whole 2, whole 2)), Span.make (whole 2) (whole 2) |> Result.map boundsOf)

[<Fact>]
/// <summary>
/// Two spans that overlap meet in the overlap.
/// </summary>
let ``zero to two meets one to three in one to two`` () =
    Assert.Equal(Some(wholeSpan 1 2), Span.intersect (wholeSpan 0 2) (wholeSpan 1 3))

[<Fact>]
/// <summary>
/// Spans that only touch share no time, since the stop is not included.
/// </summary>
let ``zero to one and one to two share nothing`` () =
    Assert.Equal(None, Span.intersect (wholeSpan 0 1) (wholeSpan 1 2))

[<Fact>]
/// <summary>
/// A span inside another meets it in itself.
/// </summary>
let ``zero to four meets one to two in one to two`` () =
    Assert.Equal(Some(wholeSpan 1 2), Span.intersect (wholeSpan 0 4) (wholeSpan 1 2))

[<Fact>]
/// <summary>
/// Spans far apart share nothing, and a span of no length shares nothing with anything.
/// </summary>
let ``spans apart and spans of no length share nothing`` () =
    Assert.Equal(None, Span.intersect (wholeSpan 0 1) (wholeSpan 5 6))
    Assert.Equal(None, Span.intersect (wholeSpan 2 2) (wholeSpan 0 4))
    Assert.Equal(None, Span.intersect (wholeSpan 2 2) (wholeSpan 2 2))

[<Fact>]
/// <summary>
/// Fractions are met as exactly as whole numbers are.
/// </summary>
let ``spans with fractional bounds meet exactly`` () =
    Assert.Equal(Some(spanOf (1, 3) (1, 2)), Span.intersect (spanOf (0, 1) (1, 2)) (spanOf (1, 3) (1, 1)))

[<Fact>]
/// <summary>
/// A length of nought or below is refused and a length above nought is made.
/// </summary>
let ``a length must be above zero`` () =
    Assert.Equal(Error LengthNotAboveZero, Length.make (whole 0))
    Assert.Equal(Error LengthNotAboveZero, Length.make (rat -1 2))
    Assert.Equal(Ok(rat 1 3), Length.make (rat 1 3) |> Result.map (fun (Length.Duration value) -> value))

[<Fact>]
/// <summary>
/// A count of nought is refused with the number given, and a count from one is made.
/// </summary>
let ``a count must be from one`` () =
    Assert.Equal(Error(CountBelowOne 0), Count.make 0)
    Assert.Equal(Error(CountBelowOne -3), Count.make -3)
    Assert.Equal(Ok 1, Count.make 1 |> Result.map (fun (Count.Times value) -> value))

[<Fact>]
/// <summary>
/// A percentage from nought to a hundred is made, the two ends included, and one outside is refused with the number given.
/// </summary>
let ``a percentage must be from nought to a hundred`` () =
    Assert.Equal(Error(PercentOutOfRange 101), Percent.make 101)
    Assert.Equal(Error(PercentOutOfRange -1), Percent.make -1)
    Assert.Equal(Ok 0, Percent.make 0 |> Result.map (fun (Percent.Share value) -> value))
    Assert.Equal(Ok 100, Percent.make 100 |> Result.map (fun (Percent.Share value) -> value))

[<Fact>]
/// <summary>
/// Two lengths made from equal fractions are equal, and two made from different fractions are not.
/// </summary>
let ``validated numbers keep equality`` () =
    Assert.Equal(lengthOf 2 4, lengthOf 1 2)
    Assert.NotEqual(lengthOf 1 2, lengthOf 1 3)
    Assert.Equal(wholeSpan 1 3, wholeSpan 1 3)
    Assert.Equal((wholeSpan 1 3).GetHashCode(), (wholeSpan 1 3).GetHashCode())

let private spans =
    gen {
        let! startNumerator = Gen.choose (-40, 40)
        let! startDenominator = Gen.choose (1, 12)
        let! growth = Gen.choose (1, 40)
        let! growthDenominator = Gen.choose (1, 12)
        return spanOf (startNumerator, startDenominator) (startNumerator * growthDenominator + growth * startDenominator, startDenominator * growthDenominator)
    }

[<Fact>]
/// <summary>
/// Meeting is the same whichever span comes first.
/// </summary>
let ``intersecting two spans commutes`` () =
    let holds (first, second) = Span.intersect first second = Span.intersect second first
    Check.QuickThrowOnFailure(Prop.forAll (Arb.fromGen (Gen.zip spans spans)) holds)

[<Fact>]
/// <summary>
/// A span that is not empty meets itself in itself.
/// </summary>
let ``intersecting a span with itself gives itself`` () =
    let holds span = Span.intersect span span = Some span
    Check.QuickThrowOnFailure(Prop.forAll (Arb.fromGen spans) holds)

[<Fact>]
/// <summary>
/// What two spans meet in lies inside both, and when it exists it is not empty.
/// </summary>
let ``the meeting of two spans lies inside both and is not empty`` () =
    let inside (Span.Bounds(outerStart, outerStop)) (Span.Bounds(innerStart, innerStop)) =
        Fonia.Music.Rational.compare outerStart innerStart <= 0 && Fonia.Music.Rational.compare innerStop outerStop <= 0

    let holds (first, second) =
        match Span.intersect first second with
        | None -> true
        | Some(Span.Bounds(start, stop) as met) ->
            inside first met && inside second met && Fonia.Music.Rational.compare start stop < 0

    Check.QuickThrowOnFailure(Prop.forAll (Arb.fromGen (Gen.zip spans spans)) holds)
