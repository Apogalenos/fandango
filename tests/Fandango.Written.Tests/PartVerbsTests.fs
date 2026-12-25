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

[<Fact>]
/// <summary>
/// Giving a part a place, a circle or a path moves none of its notes.
/// </summary>
let ``a part that moves about the listener keeps its rhythm`` () =
    let part = pluck |> Hits.evenly 5<hit> 16<step>
    let moved =
        [ Part.at Place.left
          Part.circle 2<bar>
          Part.path (Path.line Place.far Place.near 4<bar>)
          Part.placeEach [ Place.left; Place.right ] >> Part.glide 0.5<beat>
          Part.launch Place.near Place.far 1.0<beat> ]

    moved |> List.iter (fun move -> agree (beatsOf 0 8 part, beatsOf 0 8 (move part)))

[<Fact>]
/// <summary>
/// A round or a path of no bar is a fault that names the verb.
/// </summary>
let ``a circle or a path of no bar is a fault`` () =
    let part = pluck |> Hits.evenly 4<hit> 4<step>
    agree (1, part |> Part.circle 0<bar> |> faultsOf |> List.length)
    agree ([ MovementRefused(LastsNoBar("Path.line", 0)) ], part |> Part.path (Path.line Place.far Place.near 0<bar>) |> faultsOf)

/// <summary>
/// A place in centimetres, so that a sine that is nearly nought is nought.
/// </summary>
/// <param name="place">The place.</param>
/// <returns>How far to the right, in front and above.</returns>
let private centimetres place =
    let near metres = metres * 100.0 |> round |> int
    near place.Right, near place.Front, near place.Above

[<Fact>]
/// <summary>
/// Directions run clockwise from the front, a distance is in metres, and a place can be raised.
/// </summary>
let ``a place is a direction, a distance and a height`` () =
    let around = [ 0.0<degree>; 90.0<degree>; 180.0<degree>; 270.0<degree>; 450.0<degree> ] |> List.map (fun direction -> Place.at direction 2.5<metre> |> centimetres)
    agree ([ 0, 250, 0; 250, 0, 0; 0, -250, 0; -250, 0, 0; 250, 0, 0 ], around)
    agree ([ Place.near; Place.right; Place.behind; Place.left ] |> List.map centimetres, [ 0.0; 90.0; 180.0; 270.0 ] |> List.map (fun direction -> Place.at (direction * 1.0<degree>) 1.0<metre> |> centimetres))
    agree ((0, 100, 150), Place.near |> Place.raised 2.0<metre> |> Place.raised -0.5<metre> |> centimetres)

/// <summary>
/// The spots a way passes, each after a number of bars.
/// </summary>
/// <param name="bars">The bars.</param>
/// <param name="path">The way.</param>
/// <returns>The spots, in centimetres.</returns>
let private passed bars path =
    match Path.voyage path with
    | Ok voyage -> bars |> List.map (fun bar -> voyage |> Voyage.at (4.0 * bar) |> centimetres)
    | Error faults -> failwith $"{faults}"

[<Fact>]
/// <summary>
/// A way through several places reaches each at its bar, and begins again only when it is told to.
/// </summary>
let ``a way goes on from place to place and again`` () =
    let once = Path.line Place.far Place.left 4<bar> |> Path.thenTo (Place.at 180.0<degree> 1.0<metre>) 2<bar> |> Path.thenTo Place.near 1<bar>
    let places = [ 0, 500, 0; -100, 0, 0; 0, -100, 0; 0, 100, 0 ]
    agree (places @ [ 0, 100, 0 ], once |> passed [ 0.0; 4.0; 6.0; 7.0; 11.0 ])
    agree ([ 0, 500, 0; -100, 0, 0; 0, 500, 0; -100, 0, 0 ], once |> Path.again |> Path.again |> passed [ 0.0; 4.0; 7.0; 11.0 ])

[<Fact>]
/// <summary>
/// A round keeps its distance and goes clockwise, backwards the other way, and a feel leaves it going round.
/// </summary>
let ``a round goes clockwise at its own distance`` () =
    let round = Path.round (Place.at 90.0<degree> 3.0<metre>) 8<bar>
    agree ([ 300, 0, 0; 0, -300, 0; -300, 0, 0; 0, 300, 0; 300, 0, 0; 0, -300, 0 ], round |> passed [ 0.0; 2.0; 4.0; 6.0; 8.0; 82.0 ])
    agree ([ 300, 0, 0; 0, 300, 0; -300, 0, 0; 0, -300, 0; 300, 0, 0 ], round |> Path.backwards |> passed [ 0.0; 2.0; 4.0; 6.0; 8.0 ])
    agree ([ 300, 0, 0; -300, 0, 0; 300, 0, 0; -300, 0, 0 ], round |> Path.smoothly |> passed [ 0.0; 4.0; 8.0; 12.0 ])

[<Fact>]
/// <summary>
/// Of a round, a way that goes on takes one turn, and sets out from where that ended.
/// </summary>
let ``a round goes once before the way goes on`` () =
    agree ([ -100, 0, 0; 100, 0, 0; -100, 0, 0; 0, 500, 0; 0, 500, 0 ], Path.round Place.left 2<bar> |> Path.thenTo Place.far 2<bar> |> passed [ 0.0; 1.0; 2.0; 4.0; 9.0 ])

[<Fact>]
/// <summary>
/// Each feel is told apart half-way, and all end in the same place.
/// </summary>
let ``the feel of a way is chosen with a verb`` () =
    let straight = Path.line Place.far Place.near 4<bar>
    let felt = [ straight; Path.smoothly straight; Path.speedingUp straight; Path.slowingDown straight; Path.bouncing straight ]
    agree ([ 0, 100, 0 ], felt |> List.collect (passed [ 4.0 ]) |> List.distinct)
    agree ([ 0, 300, 0; 0, 300, 0; 0, 400, 0; 0, 200, 0 ], felt |> List.truncate 4 |> List.collect (passed [ 2.0 ]))

[<Fact>]
/// <summary>
/// Every fault of a movement names its verb: no bar, a place that is nowhere, no place at all, no time to fly in.
/// </summary>
let ``a movement that cannot be made is a fault`` () =
    let part = pluck |> Hits.evenly 4<hit> 4<step>
    let nowhere = Place.at 0.0<degree> (nan * 1.0<metre>)
    let faults change = part |> change |> faultsOf
    agree ([ MovementRefused(PlaceNotUsable "Part.at") ], faults (Part.at nowhere))
    agree ([ MovementRefused(PlaceNotUsable "Part.at") ], faults (Part.at (Place.at 0.0<degree> 1001.0<metre>)))
    agree ([ MovementRefused(NoPlaces "Part.placeEach") ], faults (Part.placeEach []))
    agree ([ MovementRefused(PlaceNotUsable "Part.placeEach") ], faults (Part.placeEach [ Place.left; nowhere ]))
    agree ([ BeatsNotUsable 0.0 ], faults (Part.launch Place.near Place.far 0.0<beat>))
    agree ([ BeatsNotUsable -1.0 ], faults (Part.glide -1.0<beat>))
    agree (beatsOf 0 8 part, part |> Part.glide 0.0<beat> |> beatsOf 0 8)

    agree (
        [ MovementRefused(LastsNoBar("Path.round", 0)); MovementRefused(PlaceNotUsable "Path.thenTo"); MovementRefused(LastsNoBar("Path.thenTo", -1)) ],
        faults (Part.path (Path.round Place.left 0<bar> |> Path.thenTo nowhere -1<bar> |> Path.again |> Path.smoothly))
    )
