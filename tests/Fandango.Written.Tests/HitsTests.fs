module Fandango.Written.Tests.HitsTests

open Xunit
open Fonia
open Fandango
open Fandango.Written.Tests.Fixtures

[<Fact>]
/// <summary>
/// Three hits in eight steps fall on steps nought, three and six: at nought, three halves and three beats.
/// </summary>
let ``three hits in eight steps sound at nought, three halves and three`` () =
    agree ([ whole 0; rat 3 2; whole 3 ], pluck |> Hits.evenly 3<hit> 8<step> |> beatsOf 0 4)

[<Fact>]
/// <summary>
/// Five hits in sixteen steps fall on steps nought, four, seven, ten and thirteen.
/// </summary>
let ``five hits in sixteen steps sound where the rule puts them`` () =
    agree ([ whole 0; whole 1; rat 7 4; rat 5 2; rat 13 4 ], pluck |> Hits.evenly 5<hit> 16<step> |> beatsOf 0 4)

[<Fact>]
/// <summary>
/// Every step of four sounds when all four are hits.
/// </summary>
let ``four hits in four steps sound on every beat`` () =
    agree ([ 0..3 ] |> List.map whole, pluck |> Hits.evenly 4<hit> 4<step> |> beatsOf 0 4)

[<Fact>]
/// <summary>
/// No hits is silence, and silence is not a fault.
/// </summary>
let ``no hits in sixteen steps is silent`` () =
    agree ([], pluck |> Hits.evenly 0<hit> 16<step> |> beatsOf 0 8)

[<Fact>]
/// <summary>
/// More hits than steps is refused with both numbers.
/// </summary>
let ``more hits than steps is a fault`` () =
    agree ([ HitsOutOfRange(5, 4) ], faultsOf (pluck |> Hits.evenly 5<hit> 4<step>))

[<Fact>]
/// <summary>
/// Fewer than one step, or a negative number of hits, is refused.
/// </summary>
let ``fewer than one step and negative hits are faults`` () =
    agree ([ HitsOutOfRange(0, 0) ], faultsOf (pluck |> Hits.evenly 0<hit> 0<step>))
    agree ([ HitsOutOfRange(-1, 8) ], faultsOf (pluck |> Hits.evenly -1<hit> 8<step>))

[<Fact>]
/// <summary>
/// The hits of a bar are as many as asked, for every number of steps to fourteen and every number of hits up to it.
/// </summary>
let ``every pair of hits and steps gives that many hits to the bar`` () =
    for steps in 1..14 do
        for hits in 0..steps do
            agree (hits, pluck |> Hits.evenly (hits * 1<hit>) (steps * 1<step>) |> beatsOf 0 4 |> List.length)

[<Fact>]
/// <summary>
/// A hit is a strike with no pitch of its own.
/// </summary>
let ``a hit is struck on its sound`` () =
    agree ([ Struck(pluck, Normal) ], pluck |> Hits.evenly 1<hit> 4<step> |> onsetsOf 0 1 |> List.map fst)
