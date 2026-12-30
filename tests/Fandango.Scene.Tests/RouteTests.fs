module Fandango.Scene.Tests.RouteTests

open Xunit
open Fandango
open Fandango.Scene
open Fandango.Kernel
open Fonia
open Fonia.Music

/// <summary>
/// The place written at the first of some words of a script.
/// </summary>
/// <param name="words">The words.</param>
/// <param name="script">The script.</param>
/// <returns>The place.</returns>
let private held words script =
    (string script).IndexOf(string words) |> Perch.at script |> Option.get

/// <summary>
/// Holds that a way is the voyage the stage is given, at every quarter of a beat.
/// </summary>
/// <param name="voyage">The voyage, built by hand.</param>
/// <param name="script">The script.</param>
let private travels voyage script =
    let found = script |> held "Place." |> Perch.route |> Option.bind Route.voyage |> Option.get

    for quarter in 0..80 do
        let beat = float quarter / 4.0
        Assert.Equal(voyage |> Voyage.at beat, found |> Voyage.at beat)

/// <summary>
/// The sound seen on a written way is where the stage puts it, at every beat.
/// </summary>
[<Fact>]
let ``a way is seen where it is heard`` () =
    let bars count = Time.ofBars (Time.ofInt count)
    let centre = { Right = 0.0; Front = 0.0; Above = 0.0 }
    "a |> Part.path (Path.line Place.far Place.near 2<bar>)" |> travels (Crossing(Place.far, Place.near, bars 2))
    "a |> Part.path (Path.round Place.right 4<bar>)" |> travels (Repeating(Turning(centre, Place.right, bars 4)))
    "a |> Part.path (Path.round Place.right 4<bar> |> Path.backwards)" |> travels (Repeating(Reversed(Turning(centre, Place.right, bars 4))))

    let side = Place.at 90.0<degree> 2.0<metre>
    let first = Crossing(Place.far, side, bars 1)

    "a |> Part.path (Path.line Place.far (Place.at 90.0<degree> 2.0<metre>) 1<bar>\n    |> Path.thenTo Place.left 2<bar>\n    |> Path.smoothly |> Path.again)"
    |> travels (Repeating(Voyage.Felt(Smooth, Following(first, Crossing(first |> Voyage.at 4.0, Place.left, bars 2)))))

    "a |> Part.launch Place.near Place.far 1.0<beat>" |> travels (Crossing(Place.near, Place.far, Time.ofInt 1))

/// <summary>
/// Places in turn are gone through one after the other and begin again, each a beat long, however short the glide is. From the left to the right a sound goes round in front, not through the head.
/// </summary>
[<Fact>]
let ``places in turn come round`` () =
    let voyage = "a |> Part.placeEach [ Place.left; Place.right ] |> Part.glide 0.5<beat>" |> held "Place." |> Perch.route |> Option.bind Route.voyage |> Option.get
    let at beat = voyage |> Voyage.at beat
    let near one other = abs (one.Right - other.Right) + abs (one.Front - other.Front) + abs (one.Above - other.Above) < 1e-9
    Assert.True(List.forall2 near [ Place.left; Place.near; Place.right; Place.right; Place.left ] (List.map at [ 0.0; 0.25; 0.5; 0.75; 1.75 ]))

/// <summary>
/// The other places of a way have numbers, by which they are taken into the hand, also after the one before them became longer in the script.
/// </summary>
[<Fact>]
let ``the places of a way are held one after the other`` () =
    let script = "a |> Part.path (Path.line Place.far Place.near 2<bar> |> Path.thenTo Place.left 1<bar>)"
    let first = held "Place.far" script
    Assert.Equal<(int * bool) list>([ 1, true; 2, false; 3, false ], Perch.stops first |> List.map (fun (number, _, own) -> number, own))
    let put, moved = first |> Perch.stepped false 5 0 0 |> Perch.kept script |> Option.get
    let script = script.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
    let last = moved |> Perch.hopped 3 script
    Assert.Equal("Place.left", last.Written)
    Assert.Equal("Place.near", (last |> Perch.hopped 2 script).Written)
    Assert.Equal(last, last |> Perch.hopped 9 script)

/// <summary>
/// A place that stands by itself is in no way, nor is one beside a way, nor one whose way has a place that is not written in figures.
/// </summary>
[<Fact>]
let ``a place by itself has no way`` () =
    for script, words in
        [ "a |> Part.at Place.left", "Place.left"
          "let w = Path.line Place.far Place.near 2<bar>\nlet b = a |> Part.at Place.left", "Place.left"
          "a |> Part.path (Path.line start Place.near 2<bar>)", "Place.near"
          "a |> Part.path (Path.line (up Place.far) Place.near 2<bar>)", "Place.near" ] do
        Assert.Equal(None, (held words script).Route)
