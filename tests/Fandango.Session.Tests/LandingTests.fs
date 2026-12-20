module Fandango.Session.Tests.LandingTests

open Xunit
open FsCheck
open FsCheck.FSharp
open Fonia.Music
open Fandango.Kernel
open Fandango.Session
open Fandango.Session.Tests.Fixtures

[<Theory>]
[<InlineData(11, 2, 4, 1, 8)>]
[<InlineData(4, 1, 4, 1, 4)>]
[<InlineData(4, 1, 8, 1, 8)>]
[<InlineData(0, 1, 0, 1, 0)>]
[<InlineData(31999, 1000, 0, 1, 32)>]
[<InlineData(11, 2, 9, 1, 12)>]
[<InlineData(1, 1000, 0, 1, 4)>]
[<InlineData(8, 1, 0, 1, 8)>]
[<InlineData(0, 1, 7, 2, 4)>]
/// <summary>
/// A change of a part takes effect on the first bar line at or after both the position read and the beat handed.
/// </summary>
let ``a bar lands on the first bar line at or after the position and the beat handed`` (nowTop, nowBottom, handedTop, handedBottom, expected) =
    agree (Ok(whole expected), Landing.bar (rat nowTop nowBottom) (rat handedTop handedBottom))

[<Theory>]
[<InlineData(11, 2, 0, 1, 6)>]
[<InlineData(6, 1, 0, 1, 6)>]
[<InlineData(11, 2, 7, 1, 7)>]
[<InlineData(0, 1, 0, 1, 0)>]
[<InlineData(1, 1000, 0, 1, 1)>]
[<InlineData(5, 1, 31, 4, 8)>]
/// <summary>
/// A mute, a solo or a level takes effect on the first whole beat at or after both the position read and the beat handed.
/// </summary>
let ``a beat lands on the first whole beat at or after the position and the beat handed`` (nowTop, nowBottom, handedTop, handedBottom, expected) =
    agree (Ok(whole expected), Landing.beat (rat nowTop nowBottom) (rat handedTop handedBottom))

[<Fact>]
/// <summary>
/// A position below nought is refused, and the refusal names it.
/// </summary>
let ``a negative position is refused by the landing`` () =
    agree (Error(PositionBelowZero(rat -1 2)), Landing.bar (rat -1 2) (whole 0))
    agree (Error(PositionBelowZero(rat -1 2)), Landing.beat (rat -1 2) (whole 0))

[<Fact>]
/// <summary>
/// A beat handed below nought is refused too.
/// </summary>
let ``a negative beat handed is refused by the landing`` () =
    agree (Error(PositionBelowZero(whole -4)), Landing.bar (whole 1) (whole -4))

[<Fact>]
/// <summary>
/// A bar of four beats is the kernel's one metre: the landing is a multiple of it.
/// </summary>
let ``the bar of the landing is the kernel's bar`` () =
    agree (Ok Time.beatsPerBar, Landing.bar (rat 1 1000) (whole 0))

[<Fact>]
/// <summary>
/// For any position and any beat handed, the landing is a bar line, is not before either, and is less than a bar after the later of the two.
/// </summary>
let ``for any position and beat handed the bar landing is the nearest bar line not before either`` () =
    let numbers = Gen.choose (0, 4000)

    Check.QuickThrowOnFailure(
        Prop.forAll (Arb.fromGen (Gen.zip numbers numbers)) (fun (now, handed) ->
            let later = Beat.later (rat now 100) (rat handed 100)

            match Landing.bar (rat now 100) (rat handed 100) with
            | Error _ -> false
            | Ok landing ->
                let (Rational.Fraction(top, bottom)) = landing
                bottom = 1I && top % 4I = 0I && Beat.atMost later landing && Beat.below landing (Rational.add later (whole 4)))
    )
