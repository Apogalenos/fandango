module Fandango.Scene.Tests.RackTests

open Xunit
open Fandango.Scene

let private squelch =
    "// 9.0<dB>\nlet squelch =\n    Synth.saw Port.pitch\n    |> Filter.lowPassAt 800.0<Hz> (Q 9.0)\n    |> Synth.envelope { Envelope.pluck with Sustain = 0.8 }\n    |> Synth.level 0.3\n\nlet acid = \"a2 -3.0<dB>\" |> Notes.on squelch |> Part.swing 58<pct> |> Part.path (Path.round (Place.at 0.0<degree> 1.5<metre>) 4<bar>) |> Part.volume -9.0<dB>\nlet bare = hat\n"

/// <summary>
/// The numbers of a sound of the script.
/// </summary>
/// <param name="name">Its name.</param>
/// <returns>The numbers.</returns>
let private rackOf name =
    squelch.IndexOf($"let {name}") + 5 |> Rack.at squelch |> Option.get

/// <summary>
/// The script once the hand lets go.
/// </summary>
/// <param name="rack">The numbers.</param>
/// <returns>The script.</returns>
let private written rack =
    match rack |> Rack.kept squelch with
    | Some(put, _) -> squelch.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
    | None -> squelch

/// <summary>
/// A sound shows its own numbers over all its lines, and none of the next, of a remark or of a quoted text.
/// </summary>
[<Fact>]
let ``the name of a sound opens every number it has`` () =
    let said rack = rack.Dials |> List.map (fun (name, fader) -> name, fader.Written)
    Assert.Equal<(string * string) list>([ "cutoff", "800.0"; "Q", "9.0"; "sustain", "0.8"; "level", "0.3" ], rackOf "squelch" |> said)
    Assert.Equal<(string * string) list>([ "swing", "58"; "direction", "0.0"; "distance", "1.5"; "length", "4"; "volume", "-9.0" ], rackOf "acid" |> said)

/// <summary>
/// Only the place where a name is given opens anything, and only when there is a number.
/// </summary>
[<Fact>]
let ``a name without numbers opens nothing`` () =
    Assert.True((squelch.IndexOf "bare" |> Rack.at squelch).IsNone)
    Assert.True((squelch.IndexOf "on squelch" + 4 |> Rack.at squelch).IsNone)
    Assert.True((Rack.at "" 0).IsNone)
    Assert.True((Rack.at "(*\nlet a = b |> Part.volume -3.0<dB>\n*)" 8).IsNone)

/// <summary>
/// Several numbers changed one after the other are written together, and every other character stays.
/// </summary>
[<Fact>]
let ``what was turned is written, and nothing else`` () =
    let rack = rackOf "squelch"
    Assert.Equal(squelch, written rack)

    let turned =
        rack
        |> Rack.moved (Fader.pulled Fader.coarse 1.0)
        |> Rack.holding -1
        |> Rack.moved (Fader.stepped Fader.fine 5)

    Assert.Equal(squelch.Replace("800.0<Hz>", "20000.0<Hz>").Replace("level 0.3", "level 0.35"), written turned)
    Assert.Equal("level 0.35", Rack.shown turned)
    Assert.Equal(squelch, turned |> Rack.putBack |> written)

    let _, after = turned |> Rack.kept squelch |> Option.get
    Assert.True((after |> Rack.kept (written turned)).IsNone)
    Assert.True((after |> Rack.kept squelch).IsNone)
    Assert.Equal(squelch, after |> Rack.putBack |> Rack.kept (written turned) |> Option.map (fun (put, _) -> (written turned).Remove(put.Start, put.Gone).Insert(put.Start, put.Put)) |> Option.defaultValue "")

/// <summary>
/// Past the last number comes the first, and numbers called alike are told apart.
/// </summary>
[<Fact>]
let ``the hand goes from number to number`` () =
    let sweep = Rack.at "let sweep = Flow.rise 250.0<Hz> 3500.0<Hz> 16<bar> |> Flow.thenFall 250.0<Hz> 8<bar>" 4 |> Option.get
    Assert.Equal<string list>([ "rise"; "to"; "length"; "then fall"; "length 2" ], List.map fst sweep.Dials)
    Assert.Equal(4, (sweep |> Rack.holding -1).Held)
    Assert.Equal(0, (sweep |> Rack.holding 5).Held)

/// <summary>
/// A number is found again by its name after the script around it has changed, and one that no name leads back to has none.
/// </summary>
[<Fact>]
let ``a number is found again by its name`` () =
    let level = squelch.IndexOf "level 0.3" |> Fader.measured squelch |> Option.get
    Assert.Equal(Some "squelch · level", level |> Rack.named squelch)
    let moved = "let first = 1\n" + squelch.Replace("(Q 9.0)", "(Q 12.0)").Replace("level 0.3", "level 0.45")
    let found = "squelch · level" |> Rack.sought moved |> Option.get
    Assert.Equal("0.45", found.Written)
    Assert.Equal(moved.IndexOf "0.45", found.From)
    Assert.True(("squelch · volume" |> Rack.sought squelch).IsNone)
    Assert.True(("nobody" |> Rack.sought squelch).IsNone)
    let twice = "let a = b |> Part.volume -3.0<dB>\nlet a = c |> Part.volume -4.0<dB>"
    Assert.Equal(Some "a · volume", twice.IndexOf "-3.0" |> Fader.at twice |> Option.bind (Rack.named twice))
    Assert.Equal(None, twice.IndexOf "-4.0" |> Fader.at twice |> Option.bind (Rack.named twice))

/// <summary>
/// A script with one character gone, doubled or exchanged is read without a fault, at every place.
/// </summary>
[<Fact>]
let ``damaged text never throws`` () =
    let name = squelch.IndexOf "acid"

    for place in 0 .. squelch.Length - 1 do
        for damaged in [ squelch.Remove(place, 1); squelch.Insert(place, string squelch[place]); squelch.Remove(place, 1).Insert(place, "<") ] do
            for character in [ name; squelch.IndexOf "squelch" ] do
                match Rack.at damaged character with
                | Some rack ->
                    match rack |> Rack.moved (Fader.pulled Fader.coarse 0.0) |> Rack.kept damaged with
                    | Some(put, _) -> Assert.True(put.Start + put.Gone <= damaged.Length)
                    | None -> ()
                | None -> ()
