module Fandango.Scene.Tests.SuiteTests

open Xunit
open Fandango.Scene

let private song =
    "let play part =\n    match part with\n    | Verse -> [ kick; bass -9.0<dB>; pad ] |> Bars.together 8<bar>\n    | Break -> [ pad; bells ] |> Bars.together 4<bar>\n    | Storm -> [ kick; bells ]\n               |> Bars.together 16<bar>\n\nlet closing = Part.order [ 5<bar>; 6<bar> ]\n\nlet song = [ Verse; Break; Verse; Storm ] |> List.map play |> Song.inOrder 120.0<bpm>"

/// <summary>
/// The blocks at some words of a script.
/// </summary>
/// <param name="words">The words.</param>
/// <param name="script">The script.</param>
/// <returns>The blocks.</returns>
let private held words script =
    (string script).IndexOf(string words) + 1 |> Suite.at script

/// <summary>
/// The script once the hand lets go of the blocks.
/// </summary>
/// <param name="script">The script.</param>
/// <param name="suite">The blocks.</param>
/// <returns>The script.</returns>
let private written script suite =
    match suite |> Suite.kept script with
    | Some(put, _) -> (string script).Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
    | None -> string script

/// <summary>
/// The order of the sections knows how long each lasts and what else the song has.
/// </summary>
[<Fact>]
let ``the sections of a song are read`` () =
    let suite = song |> held "Break; V" |> Option.get
    Assert.Equal<(string * int option) list>([ "Verse", Some 8; "Break", Some 4; "Verse", Some 8; "Storm", Some 16 ], suite.Things |> List.map (fun block -> block.Says, block.Bars))
    Assert.Equal<string list>([ "Verse"; "Break"; "Storm" ], suite.Offers |> List.map fst)
    Assert.Equal("Break · bars 9 to 12", Suite.shown suite)
    Assert.Equal("4 sections · 36 bars", Suite.told suite)

    let named = "let one = [ a ] |> Bars.together 8<bar>\nlet song = [ one; one ] |> Song.inOrder 120.0<bpm>"
    Assert.Equal("2 sections · 16 bars", named |> held "one; one" |> Option.get |> Suite.told)

/// <summary>
/// Moving, doubling, taking away and putting in write the list and nothing else.
/// </summary>
[<Fact>]
let ``sections are moved by hand`` () =
    let suite = song |> held "Break; V" |> Option.get
    let order shove = suite |> Suite.shoved shove |> written song
    let given order = song.Replace("[ Verse; Break; Verse; Storm ]", order)
    Assert.Equal(given "[ Verse; Verse; Storm; Break ]", order (Shove.To 3))
    Assert.Equal(given "[ Verse; Break; Break; Verse; Storm ]", order Shove.Twice)
    Assert.Equal(given "[ Verse; Verse; Storm ]", order Shove.Away)
    Assert.Equal(given "[ Verse; Break; Storm; Verse; Storm ]", order (Shove.Add "Storm"))
    Assert.Equal(given "[ Verse; Storm; Verse; Storm ]", order (Shove.Turn 1))
    Assert.Equal(given "[ Verse; Verse; Verse; Storm ]", order (Shove.Turn -1))
    Assert.Equal(song, order (Shove.Hold 2))
    let put, now = suite |> Suite.shoved Shove.Away |> Suite.kept song |> Option.get
    let next = song.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
    Assert.Equal(song, now |> Suite.putBack |> written next)
    let alone = suite |> Suite.shoved Shove.Away |> Suite.shoved Shove.Away |> Suite.shoved Shove.Away
    Assert.False(alone |> Suite.takes Shove.Away)

/// <summary>
/// The parts of a section keep their volumes, and none is put in twice.
/// </summary>
[<Fact>]
let ``the parts of a section are taken away and put in`` () =
    let suite = song |> held "bass -9" |> Option.get
    Assert.Equal<string list>([ "kick"; "bass -9.0<dB>"; "pad"; "bells" ], suite.Offers |> List.map fst)
    Assert.Equal("Verse · parts together", suite.Title)
    Assert.Equal(song.Replace("kick; bass -9.0<dB>; pad", "kick; pad"), suite |> Suite.shoved Shove.Away |> written song)
    Assert.Equal(song.Replace("kick; bass -9.0<dB>; pad", "kick; bass -9.0<dB>; bells; pad"), suite |> Suite.shoved (Shove.Add "bells") |> written song)
    Assert.False(suite |> Suite.takes (Shove.Add "pad"))
    Assert.False(suite |> Suite.takes Shove.Twice)

/// <summary>
/// The bars of a part are put in another order.
/// </summary>
[<Fact>]
let ``the bars of a part are reordered`` () =
    let suite = song |> held "6<bar> ]" |> Option.get
    Assert.Equal("closing · order of its bars", suite.Title)
    Assert.Equal("Bar 2 plays bar 6", Suite.shown suite)
    Assert.Equal(song.Replace("[ 5<bar>; 6<bar> ]", "[ 6<bar>; 5<bar> ]"), suite |> Suite.shoved (Shove.To 0) |> written song)
    Assert.Equal(song.Replace("[ 5<bar>; 6<bar> ]", "[ 5<bar>; 7<bar> ]"), suite |> Suite.shoved (Shove.Turn 1) |> written song)

/// <summary>
/// The blocks fill the width, longer ones more of it, and even the shortest has room for a finger.
/// </summary>
[<Fact>]
let ``blocks are as wide as they last`` () =
    let spans = song |> held "Break; V" |> Option.get |> Suite.spans
    Assert.Equal(1.0, spans |> List.sumBy snd, 9)
    Assert.True(snd spans[3] > snd spans[0] && snd spans[0] > snd spans[1])
    Assert.True(snd spans[1] > 0.1)

/// <summary>
/// What cannot be read is left alone: a list that is worked out, one over several lines, a list of something else, a name nobody bound, a remark, and any damaged script.
/// </summary>
[<Fact>]
let ``a list that cannot be read is left alone`` () =
    for script in
        [ "let song = [ for n in 1..3 -> part n ] |> Song.inOrder 120.0<bpm>"
          "let song = [ Verse\n             Break ] |> List.map play |> Song.inOrder 120.0<bpm>"
          "let song = [ Verse; Break ] |> List.map elsewhere |> Song.inOrder 120.0<bpm>"
          "let places = [ Place.left; Place.right ]"
          "let a = [ one; ] |> Bars.together 8<bar>"
          "// [ one; two ] |> Bars.together 8<bar>"
          "let song = [ ] |> Song.inOrder 120.0<bpm>" ] do
        for character in 0 .. script.Length do
            Assert.Equal(None, character |> Suite.at script)

    for gone in 0 .. song.Length - 1 do
        let damaged = song.Remove(gone, 1)

        for character in [ gone; song.IndexOf "Break; V"; song.IndexOf "bass"; song.IndexOf "6<bar>" ] do
            character
            |> Suite.at damaged
            |> Option.iter (fun suite ->
                Assert.InRange(suite.Held, 0, List.length suite.Things - 1)
                Assert.Equal(None, suite |> Suite.kept damaged))
