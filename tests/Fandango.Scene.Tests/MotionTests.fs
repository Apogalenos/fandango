module Fandango.Scene.Tests.MotionTests

open Xunit
open Fandango.Scene

/// <summary>
/// A movement never leaves its two ends and never goes back.
/// </summary>
[<Fact>]
let ``a movement rises from nought to one and stays`` () =
    let path = [ -1.0; 0.0; 0.1; 0.2; 0.3; 0.4; 9.0 ] |> List.map (Motion.eased 0.0 0.4)
    Assert.Equal<float list>([ 0.0; 0.0 ], List.take 2 path)
    Assert.Equal<float list>([ 1.0; 1.0 ], List.skip 5 path)
    Assert.Equal<float list>(List.sort path, path)
    Assert.Equal(0.875, Motion.eased 0.0 0.4 0.2)

/// <summary>
/// A note shines most as it is struck and is dark before it and well after it.
/// </summary>
[<Fact>]
let ``a note shines when it is struck and fades when it ends`` () =
    let glow = Motion.glow 4.0 1.0
    Assert.Equal<float list>([ 0.0; 1.0; 0.775; 0.55 ], [ 3.999; 4.0; 4.5; 5.0 ] |> List.map glow)
    Assert.True(glow 5.2 > 0.0 && glow 5.2 < glow 5.0)
    Assert.Equal(0.0, glow 5.4, 12)
    Assert.Equal(0.0, glow 50.0)

/// <summary>
/// Things that arrive one after another keep their order, and a long line does not keep anyone waiting.
/// </summary>
[<Fact>]
let ``things arrive one after another`` () =
    let arrived = [ 0; 1; 2 ] |> List.map (fun index -> 0.2 |> Motion.arrived index)
    Assert.Equal<float list>(List.sortDescending arrived, arrived)
    Assert.Equal(1.0, 1.2 |> Motion.arrived 500)

/// <summary>
/// A spring passes its aim once by about a sixth, comes back, and has settled after a second; before it is drawn it is where it was.
/// </summary>
[<Fact>]
let ``a spring passes its aim a little and settles`` () =
    let spring = Motion.resting |> Motion.drawn 1.0 1.0
    let places = [ 0..200 ] |> List.map (fun step -> spring |> Motion.sprung (1.0 + float step / 100.0) |> fst)
    Assert.Equal((0.0, 0.0), (List.head places, spring |> Motion.sprung 0.0 |> fst))
    Assert.InRange(List.max places, 1.1, 1.2)
    Assert.All(places |> List.skip 100, fun place -> Assert.InRange(place, 0.99, 1.01))

/// <summary>
/// A spring drawn again to the same place at any moment goes on as if it had not been.
/// </summary>
[<Fact>]
let ``a spring does not notice being drawn to the same place`` () =
    let spring = Motion.resting |> Motion.drawn 0.0 1.0

    for again in [ 0.0; 0.04; 0.1; 0.33 ] do
        let place, speed = spring |> Motion.sprung 0.5
        let after, faster = spring |> Motion.drawn again 1.0 |> Motion.sprung 0.5
        Assert.Equal(place, after, 12)
        Assert.Equal(speed, faster, 12)
