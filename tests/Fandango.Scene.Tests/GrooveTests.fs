module Fandango.Scene.Tests.GrooveTests

open Xunit
open Fandango.Scene

let private rattle = "let rattle = snare |> Hits.evenly 5<hit> 16<step> |> Part.turn 2<step> |> Part.strength \"35 60 :4\""

/// <summary>
/// The ring of a script.
/// </summary>
/// <param name="script">The script.</param>
/// <returns>The ring.</returns>
let private held script =
    (string script).IndexOf "evenly" |> Ring.at script |> Option.get

/// <summary>
/// The script once the hand lets go of a ring.
/// </summary>
/// <param name="script">The script.</param>
/// <param name="ring">The ring.</param>
/// <returns>The script.</returns>
let private written script ring =
    match ring |> Ring.kept script with
    | Some(put, _) -> (string script).Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
    | None -> string script

/// <summary>
/// The steps a ring strikes, counted from nought.
/// </summary>
/// <param name="ring">The ring.</param>
/// <returns>The steps.</returns>
let private struck ring =
    ring |> Ring.struck |> List.indexed |> List.filter snd |> List.map fst

/// <summary>
/// Five hits on sixteen steps fall where the rule of the even spread puts them, and turning makes each come later.
/// </summary>
[<Fact>]
let ``a ring shows the steps the part strikes`` () =
    let ring = held rattle
    Assert.Equal<int list>([ 2; 6; 9; 12; 15 ], struck ring)
    Assert.Equal<int list>([ 0; 4; 7; 10; 13 ], ring |> Ring.spun (Spin.Turn -2) |> struck)
    Assert.Equal<int list>([ 0; 1; 2 ], held "a |> Hits.evenly 3<hit> 3<step>" |> struck)
    Assert.Equal<int list>([], held "a |> Hits.evenly 0<hit> 8<step>" |> struck)

/// <summary>
/// Letting go writes the numbers and nothing else, and a turn is written only once there is one.
/// </summary>
[<Fact>]
let ``a ring is written back`` () =
    let plain = "let a = hat |> Hits.evenly 5<hit> 16<step> |> Part.volume -3.0<dB>"
    Assert.Equal("let a = hat |> Hits.evenly 5<hit> 16<step> |> Part.turn 3<step> |> Part.volume -3.0<dB>", held plain |> Ring.spun (Spin.Turn 3) |> written plain)
    Assert.Equal(plain, held plain |> written plain)
    Assert.Equal(rattle.Replace("5<hit> 16<step> |> Part.turn 2", "6<hit> 17<step> |> Part.turn 1"), held rattle |> Ring.spun (Spin.Hits 1) |> Ring.spun (Spin.Steps 1) |> Ring.spun (Spin.Turn -1) |> written rattle)
    Assert.Equal(rattle, held rattle |> Ring.spun (Spin.Hits 4) |> Ring.putBack |> written rattle)

/// <summary>
/// There are never more hits than steps, nor fewer than none.
/// </summary>
[<Fact>]
let ``a ring stays one that can be played`` () =
    let small = held "a |> Hits.evenly 3<hit> 4<step> |> Part.turn 3<step>"
    Assert.Equal(4, (small |> Ring.spun (Spin.Hits 9)).Hits)
    Assert.Equal(0, (small |> Ring.spun (Spin.Hits -9)).Hits)
    let least = small |> Ring.spun (Spin.Steps -9)
    Assert.Equal((1, 1, 0), (least.Hits, least.Count, least.Turn))
    Assert.False(least |> Ring.takes (Spin.Steps -1))

/// <summary>
/// The bar at some words of a script.
/// </summary>
/// <param name="words">The words.</param>
/// <param name="script">The script.</param>
/// <returns>The bar.</returns>
let private shaped words script =
    (string script).IndexOf(string words) |> Groove.at script

/// <summary>
/// Swung hits stand where the share puts them: at sixty per cent the second eighth comes at six tenths of its beat.
/// </summary>
[<Fact>]
let ``a bar shows the swing`` () =
    let groove = "let a = \"x x x x x x x x\" |> Hits.on hat |> Part.swing 60<pct>" |> shaped "swing" |> Option.get
    let beats = groove.Strokes |> List.map _.Beat

    for expected, beat in List.zip [ 0.0; 0.6; 1.0; 1.6; 2.0; 2.6; 3.0; 3.6 ] beats do
        Assert.Equal(expected, beat, 9)

/// <summary>
/// What is left to chance is shown by how likely it is, and is there even when a draw would leave it out.
/// </summary>
[<Fact>]
let ``a bar shows what is left to chance`` () =
    let groove = "let a = \"x x x x\" |> Hits.on hat |> Part.chanceAt 3<step> 40<pct>" |> shaped "chanceAt" |> Option.get
    Assert.Equal<float list>([ 1.0; 1.0; 0.4; 1.0 ], groove.Strokes |> List.map _.Likely)

    let haunted = "let a = \"x . x .\" |> Hits.on hat |> Part.ghosts 25<pct>" |> shaped "ghosts" |> Option.get
    Assert.Equal<bool list>([ false; true; false; true ], haunted.Strokes |> List.map _.Ghost)
    Assert.Equal<float list>([ 1.0; 0.25; 1.0; 0.25 ], haunted.Strokes |> List.map _.Likely)

/// <summary>
/// A part that takes another by its name is shown with the groove of both, and one that cannot be read is left alone.
/// </summary>
[<Fact>]
let ``a bar follows the names`` () =
    let script = "let a = \"x x x x x x x x\" |> Hits.on hat |> Part.swing 60<pct>\nlet b = a |> Part.humanise 10<ms> 50<pct>\nlet song = 120.0<bpm>"
    let groove = script |> shaped "humanise" |> Option.get
    Assert.Equal(0.6, (List.item 1 groove.Strokes).Beat, 9)
    Assert.Equal((0.02, 0.5), (groove.Loose, groove.Loosened))

    for script in
        [ "let b = made elsewhere |> Part.swing 60<pct>"
          "let b = page |> Tracker.channel 6<ch> |> Part.swing 60<pct>"
          "let b = b |> Part.swing 60<pct>"
          "let b = \"x x\" |> Hits.on hat |> Part.slip 1<step> 4<bar> |> Part.swing 60<pct>" ] do
        Assert.Equal(None, script |> shaped "swing")
