module Fandango.Written.Tests.PartVerbsTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Written.Tests.Fixtures

[<Fact>]
/// <summary>
/// Turning five hits in sixteen steps by two steps moves each two quarters later.
/// </summary>
let ``turning five hits by two steps moves them half a beat later`` () =
    let part = pluck |> Hits.evenly 5<hit> 16<step> |> Part.turn 2<step>
    agree ([ rat 1 2; rat 3 2; rat 9 4; whole 3; rat 15 4 ], beatsOf 0 4 part)

[<Fact>]
/// <summary>
/// Turning three hits in eight steps by one step moves each an eighth of a bar later.
/// </summary>
let ``turning three hits by one step moves them half a beat later`` () =
    let part = pluck |> Hits.evenly 3<hit> 8<step> |> Part.turn 1<step>
    agree ([ rat 1 2; whole 2; rat 7 2 ], beatsOf 0 4 part)

[<Fact>]
/// <summary>
/// Turning by as many steps as the bar has changes nothing.
/// </summary>
let ``turning by the whole bar changes nothing`` () =
    let hits = pluck |> Hits.evenly 5<hit> 16<step>
    agree (beatsOf 0 8 hits, beatsOf 0 8 (hits |> Part.turn 16<step>))

[<Fact>]
/// <summary>
/// From the fourth bar the four beats sound at twelve to fifteen, and nothing sounds before.
/// </summary>
let ``from the fourth bar the part starts at beat twelve`` () =
    let part = pluck |> Hits.evenly 4<hit> 4<step> |> Part.from 4<bar>
    agree ([ 12..19 ] |> List.map whole, beatsOf 0 20 part)

[<Fact>]
/// <summary>
/// From the first bar changes nothing.
/// </summary>
let ``from the first bar changes nothing`` () =
    let hits = pluck |> Hits.evenly 3<hit> 8<step>
    agree (beatsOf 0 8 hits, beatsOf 0 8 (hits |> Part.from 1<bar>))

[<Fact>]
/// <summary>
/// There is no bar nought: counting is from one.
/// </summary>
let ``from the bar nought is a fault`` () =
    agree ([ BarsBelowOne("Part.from", 0) ], faultsOf (pluck |> Hits.evenly 4<hit> 4<step> |> Part.from 0<bar>))

[<Fact>]
/// <summary>
/// Shifted half a beat, four notes sound half a beat late.
/// </summary>
let ``shifting by half a beat moves the notes half a beat later`` () =
    let part = fourNotes |> Notes.on pluck |> Part.shift 0.5<beat>
    agree ([ rat 1 2; rat 3 2; rat 5 2; rat 7 2 ], beatsOf 0 4 part)

[<Fact>]
/// <summary>
/// The first half beat holds the tail of the last note of the round before, which does not sound again.
/// </summary>
let ``the half beat before a shifted note holds a tail with no onset`` () =
    let part = fourNotes |> Notes.on pluck |> Part.shift 0.5<beat>
    let tail = eventsOf 0 1 part |> List.head
    agree (Sounded(pluck, A4), tail.Value)
    agree ([], onsetsOf 0 0 part)
    let silent =
        eventsOf 0 1 part
        |> List.filter (fun event ->
            match event with
            | Pattern.Onset -> false
            | _ -> true)

    agree (1, List.length silent)

[<Fact>]
/// <summary>
/// A shift that is not a finite number of beats to six places is refused.
/// </summary>
let ``shifting by nan or by a third of a beat is a fault`` () =
    match faultsOf (fourNotes |> Notes.on pluck |> Part.shift (nan * 1.0<beat>)) with
    | [ BeatsNotUsable given ] -> Assert.True(System.Double.IsNaN given)
    | other -> failwith $"{other}"
    agree ([ BeatsNotUsable(1.0 / 3.0) ], faultsOf (fourNotes |> Notes.on pluck |> Part.shift(1.0<beat> / 3.0)))

[<Fact>]
/// <summary>
/// A tenth of a beat is exact.
/// </summary>
let ``shifting by a tenth of a beat is exact`` () =
    agree ([ rat 1 10 ], fourNotes |> Notes.on pluck |> Part.shift 0.1<beat> |> beatsOf 0 1)

[<Fact>]
/// <summary>
/// Slipping by a step each four bars leaves the first sixteen beats as written and moves the next sixteen a beat later.
/// </summary>
let ``slipping a step every four bars moves the second four bars a beat later`` () =
    let part = fourNotes |> Notes.on pluck |> Part.slip 1<step> 4<bar>
    agree ([ 0..15 ] |> List.map whole, beatsOf 0 16 part)
    agree ([ 17..20 ] |> List.map whole, beatsOf 16 21 part |> List.filter (fun beat -> Rational.compare beat (whole 16) > 0))

[<Fact>]
/// <summary>
/// Slipping every no bars is refused.
/// </summary>
let ``slipping every nought bars is a fault`` () =
    agree ([ BarsBelowOne("Part.slip", 0) ], faultsOf (fourNotes |> Notes.on pluck |> Part.slip 1<step> 0<bar>))

[<Fact>]
/// <summary>
/// A verb on a part that is already faulty keeps the faults and adds its own.
/// </summary>
let ``a verb keeps the faults of the part and adds its own`` () =
    let faulty = [] |> Notes.on pluck |> Part.from 0<bar>
    agree ([ BarsBelowOne("Part.from", 0); NoNotes "Notes.on" ], faultsOf faulty)
