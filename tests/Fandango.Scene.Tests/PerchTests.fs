module Fandango.Scene.Tests.PerchTests

open Xunit
open Fandango.Scene
open Fandango.Kernel

/// <summary>
/// The place a script has at the character it marks with a caret sign.
/// </summary>
/// <param name="script">The script, with the sign in it.</param>
/// <returns>The place, or nothing.</returns>
let private found script =
    let script = string script
    Perch.at (script.Replace("‸", "")) (script.IndexOf '‸')

/// <summary>
/// The place of a script that has one.
/// </summary>
/// <param name="script">The script.</param>
/// <returns>The place.</returns>
let private only script =
    [ 0 .. String.length script ] |> List.tryPick (Perch.at script) |> Option.get

/// <summary>
/// A script once the hand has let go of a place.
/// </summary>
/// <param name="script">The script.</param>
/// <param name="perch">The place.</param>
/// <returns>The script.</returns>
let private written script perch =
    let script = string script

    match perch |> Perch.kept script with
    | Some(put, _) -> script.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
    | None -> script

/// <summary>
/// A place put at a spot by hand.
/// </summary>
/// <param name="right">How far to the right.</param>
/// <param name="front">How far in front.</param>
/// <param name="above">How high.</param>
/// <param name="perch">The place.</param>
/// <returns>The place.</returns>
let private put (right, front, above) perch =
    { perch with Stands = { Right = right; Front = front; Above = above }; View = FromBehind }

/// <summary>
/// The metres between two spots.
/// </summary>
/// <param name="one">The one.</param>
/// <param name="other">The other.</param>
/// <returns>The metres.</returns>
let private apart one other =
    Board.away { Right = one.Right - other.Right; Front = one.Front - other.Front; Above = one.Above - other.Above }

/// <summary>
/// Spots on the floor and at heights above and below it, near and far.
/// </summary>
/// <returns>The spots.</returns>
let private spots () =
    [ for above in [ 0.0; 0.3; 0.9; 1.0; 2.0; 5.0; -0.5; -2.0 ] do
          for metres in [ 0.2; 0.8; 1.0; 1.5; 4.0; 7.0 ] do
              for turn in 0.0 .. 30.0 .. 330.0 do
                  let turn = turn * System.Math.PI / 180.0
                  { Right = metres * sin turn; Front = metres * cos turn; Above = above } ]

/// <summary>
/// Where its shadow is seen on the page, and the height it has, lead back to the spot it was drawn for, from behind and from above.
/// </summary>
[<Fact>]
let ``a point there and back is the same point`` () =
    for look in [ Board.behind; Board.overhead ] do
        for spot in spots () do
            let point = spot |> Board.shadow |> Board.seenFrom look
            let back = (point.Across, point.Up) |> Board.pointed look 10.0 spot.Above
            Assert.True(apart spot back < 1e-6, $"{look} {spot} {back}")

/// <summary>
/// Lifted to where it is seen already, a sound stays.
/// </summary>
[<Fact>]
let ``a height there and back is the same height`` () =
    for spot in spots () do
        let point = spot |> Board.drawn |> Board.seen
        let back = { spot with Above = 0.0 } |> Board.lifted Board.behind 10.0 point.Up
        Assert.True(apart spot back < 1e-6, $"{spot} {back}")

/// <summary>
/// The hand can be anywhere on the page: the sound stays within its ten metres.
/// </summary>
[<Fact>]
let ``no place of the page leads a sound out of reach`` () =
    let perch = only "Part.at Place.left"

    for across in -8.0 .. 0.8 .. 8.0 do
        for up in -8.0 .. 0.8 .. 8.0 do
            for perch in [ perch; put (0.0, 0.0, 9.0) perch; Perch.turned perch ] do
                Assert.True((perch |> Perch.led (across, up)).Stands |> Board.away <= 10.1, $"{across} {up}")
                Assert.True((perch |> Perch.lifted up).Stands |> Board.away <= 10.1, $"{up}")

/// <summary>
/// A place is found by its name and by its figures, with its height, and the brackets about it belong to it.
/// </summary>
[<Fact>]
let ``a place is found where it is written`` () =
    let told script =
        found script |> Option.map (fun perch -> perch.Written, Perch.shown perch, perch.Title)

    Assert.Equal(Some("Place.left", "left", "bass · place"), told "let bass = tune |> Part.at Pla‸ce.left")
    Assert.Equal(Some("Place.behindAbove", "behindAbove", "place"), told "Part.placeEach [ Place.far; Place.behindAbove‸ ]")
    Assert.Equal(Some("(Place.at 45.0<degree> 1.5<metre>)", "45° · 1.5 m", "a · place"), told "let a = b |> Part.at (‸Place.at 45.0<degree> 1.5<metre>) |> Part.volume 1.0<dB>")

    Assert.Equal(
        Some("Place.at 200.0<degree> 1.5<metre>\n    |> Place.raised -1.25<metre>", "200° · 1.5 m · 1.25 m down", "spot · place"),
        told "let spot =\n    Place.at 200.0<degree> 1.5<metre>\n    |> Place.raised‸ -1.25<metre>"
    )

    Assert.Equal(Some("Place.near |> Place.raised 2.0<metre>", "near · 2.0 m up", "place"), told "f (‸Place.near |> Place.raised 2.0<metre> |> g)")

/// <summary>
/// What is not played, what is not in plain figures and what is raised a second time opens nothing.
/// </summary>
/// <param name="script">The script, with the sign where the hand is.</param>
[<Theory>]
[<InlineData("// Part.at Place.le‸ft")>]
[<InlineData("(* Part.at Place.le‸ft *)")>]
[<InlineData("let quiet = \"Place.le‸ft\"")>]
[<InlineData("Part.at (Place.a‸t turn 1.5<metre>)")>]
[<InlineData("Part.at My.Place.le‸ft")>]
[<InlineData("Part.at Place.le‸ftish")>]
[<InlineData("Place.le‸ft |> Place.raised 1.0<metre> |> Place.raised 1.0<metre>")>]
[<InlineData("(Place.le‸ft) |> Place.raised 1.0<metre>")>]
[<InlineData("Part.a‸t Place.left")>]
let ``where no place can be held nothing opens`` script = Assert.Equal(None, found script)

/// <summary>
/// The hand lets go near a name and the name is written; elsewhere the figures are, in brackets where the line needs them.
/// </summary>
[<Fact>]
let ``a place is written as a person would write it`` () =
    let at script spot = only script |> put spot |> written script
    let bass = "let bass = tune |> Part.at Place.left"
    Assert.Equal("let bass = tune |> Part.at Place.right", at bass (1.0, 0.0, 0.0))
    Assert.Equal("let bass = tune |> Part.at Place.behindAbove", at bass (0.0, -0.8, 0.6))
    Assert.Equal("let bass = tune |> Part.at (Place.at 90.0<degree> 2.0<metre>)", at bass (2.0, 0.0, 0.0))
    Assert.Equal("let bass = tune |> Part.at (Place.right |> Place.raised 0.5<metre>)", at bass (1.0, 0.0, 0.5))
    Assert.Equal("let bass = tune |> Part.at (Place.at 270.0<degree> 2.0<metre> |> Place.raised -0.25<metre>)", at bass (-2.0, 0.0, -0.25))
    Assert.Equal("[ Place.at 180.0<degree> 3.0<metre>; a ]", at "[ Place.left; a ]" (0.0, -3.0, 0.0))
    Assert.Equal("let spot = Place.at 180.0<degree> 3.0<metre>", at "let spot = Place.left" (0.0, -3.0, 0.0))
    Assert.Equal("Path.line Place.far (Place.at 180.0<degree> 3.0<metre>) 2<bar>", Perch.at "Path.line Place.far Place.near 2<bar>" 21 |> Option.get |> put (0.0, -3.0, 0.0) |> written "Path.line Place.far Place.near 2<bar>")
    Assert.Equal("Part.at(Place.right)", at "Part.at(Place.left)" (1.0, 0.0, 0.0))

/// <summary>
/// What the hand is on is what is heard and what is written: the figures read again are the same spot, wherever on the page it lets go.
/// </summary>
[<Fact>]
let ``what is written is where the hand left it`` () =
    let script = "tune |> Part.at Place.left"

    for perch in [ only script; only script |> put (0.0, 1.0, 1.35); only script |> Perch.turned ] do
        for across in -1.4 .. 0.23 .. 1.4 do
            for up in -0.9 .. 0.17 .. 0.9 do
                let led = perch |> Perch.led (across, up)
                Assert.True(apart led.Stands (led |> written script |> only).Stands < 1e-6, $"{led.Stands} {written script led}")
                let raised = led |> Perch.lifted up
                Assert.True(apart raised.Stands (raised |> written script |> only).Stands < 1e-6, $"{raised.Stands} {written script raised}")

/// <summary>
/// Led close to a name the sound goes to it, and a little further it does not.
/// </summary>
[<Fact>]
let ``a sound led near a name goes to it`` () =
    let perch = only "Part.at Place.near"

    let led (right, front) =
        let point = { Right = right; Front = front; Above = 0.0 } |> Board.drawn |> Board.seen
        perch |> Perch.led (point.Across, point.Up) |> Perch.shown

    Assert.Equal<string list>([ "left"; "far"; "270° · 1.2 m" ], [ -1.05, 0.03; 0.1, 5.3; -1.2, 0.0 ] |> List.map led)

/// <summary>
/// The keys move the sound over the floor and up and down, and never leave it stuck, near or far.
/// </summary>
[<Fact>]
let ``a place is moved with steps`` () =
    let near = only "Part.at Place.near"
    Assert.Equal("6° · 1.0 m", near |> Perch.stepped false 1 0 0 |> Perch.shown)
    Assert.Equal("near · 0.1 m up", near |> Perch.stepped false 0 0 1 |> Perch.shown)
    Assert.Equal("near · 0.02 m down", near |> Perch.stepped true 0 0 -1 |> Perch.shown)
    Assert.Equal("0° · 1.02 m", near |> Perch.stepped true 0 1 0 |> Perch.shown)

    for finely in [ true; false ] do
        for across, ahead, up in [ 1, 0, 0; -1, 0, 0; 0, 1, 0; 0, -1, 0; 0, 0, 1; 0, 0, -1 ] do
            for spot in [ 0.0, 0.0, 0.0; 0.0, 1.0, 0.0; 4.0, 4.0, 2.0; -3.0, 9.0, 0.0 ] do
                let start = near |> put spot
                let after = [ 1..5 ] |> List.scan (fun perch _ -> perch |> Perch.stepped finely across ahead up) start
                Assert.All(after |> List.pairwise, fun (before, next) -> Assert.True(before.Stands <> next.Stands || Board.away next.Stands > 9.8, $"{finely} {spot} {before.Stands}"))

    let edge = [ 1..200 ] |> List.fold (fun perch _ -> perch |> Perch.stepped false 0 1 0) near
    Assert.Equal("0° · 10.0 m", Perch.shown edge)

/// <summary>
/// A place that was not moved, or was put back, leaves the script as it was written, to the letter.
/// </summary>
/// <param name="script">The script.</param>
[<Theory>]
[<InlineData("Part.at (Place.at 45<degree>  1.50<metre>)")>]
[<InlineData("Part.at ( Place.left )")>]
[<InlineData("Part.at (Place.at -90.0<degree> 1.0<metre> |> Place.raised 0.0<metre>)")>]
let ``an untouched place leaves the script alone`` script =
    let perch = only script
    Assert.False(Perch.moved perch)
    Assert.Equal(None, perch |> Perch.kept script)
    let after, moved = perch |> put (0.0, -3.0, 0.0) |> fun moved -> written script moved, moved |> Perch.kept script |> Option.get |> snd
    Assert.Equal(script, moved |> Perch.putBack |> written after)
    Assert.Equal(None, perch |> put (0.0, -3.0, 0.0) |> Perch.kept ("let a = 1\n" + script))

/// <summary>
/// The notes are asked for with another place in place of the one held.
/// </summary>
[<Fact>]
let ``the notes of a place are asked for by another place`` () =
    let asked script = only script |> Perch.asking 211.0390625 7.3203125 script
    Assert.Equal("a |> Part.at (Place.at 211.0390625<degree> 7.3203125<metre>) |> b", asked "a |> Part.at Place.left |> b")
    Assert.Equal("[ (Place.at 211.0390625<degree> 7.3203125<metre>) ]", asked "[ Place.at 1.0<degree> 2.0<metre> |> Place.raised 1.0<metre> ]")

/// <summary>
/// One character is taken out, doubled or changed at a time: whatever is left, holding a place anywhere, moving it and writing it back never fails.
/// </summary>
[<Fact>]
let ``a damaged line never makes the place fail`` () =
    let line = "a |> Part.at (Place.at 45.0<degree> 1.5<metre> |> Place.raised 2.0<metre>)"

    for at in 0 .. line.Length - 1 do
        for damaged in [ line.Remove(at, 1); line.Insert(at, string line[at]); line.Remove(at, 1).Insert(at, "\""); line.Remove(at, 1).Insert(at, "9") ] do
            for place in 0..6 .. damaged.Length do
                match Perch.at damaged place with
                | None -> ()
                | Some perch ->
                    Assert.Equal(damaged, written damaged perch)
                    let moved = perch |> Perch.led (0.3, 0.2) |> Perch.stepped false 1 0 1 |> written damaged
                    Assert.NotEqual<string>(damaged, moved)

/// <summary>
/// A height on the scale beside the room gives itself back, near the ears and far from them, above and below.
/// </summary>
/// <param name="metres">The height.</param>
[<Theory>]
[<InlineData(0.0)>]
[<InlineData(0.5)>]
[<InlineData(1.0)>]
[<InlineData(2.0)>]
[<InlineData(5.0)>]
[<InlineData(-0.5)>]
[<InlineData(-3.0)>]
let ``a height of the scale and back is the same height`` metres =
    let slid = only "x |> Part.at Place.near" |> Perch.slid (Perch.tall metres)
    Assert.Equal(metres, slid.Stands.Above, 6)
    Assert.Equal(1.0, slid.Stands.Front, 6)

/// <summary>
/// The scale never lifts a sound further away than ten metres.
/// </summary>
[<Fact>]
let ``the scale stops at the furthest a sound can be`` () =
    let slid = only "x |> Part.at Place.far" |> Perch.slid 5.0
    Assert.InRange(Board.away slid.Stands, 9.9, 10.0 + 0.05)
