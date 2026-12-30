module Fandango.Scene.Tests.FaderTests

open Xunit
open Fandango.Scene

let private line = "let bass = \". a1 a1\" |> Notes.on Synths.tightBass |> Part.volume -7.0<dB>"

/// <summary>
/// The fader of the volume at the place a script marks with a caret sign.
/// </summary>
/// <param name="script">The script, with the sign ‸.</param>
/// <returns>The fader, or nothing.</returns>
let private found script =
    let script = string script
    Fader.at (script.Replace("‸", "")) (script.IndexOf '‸')

/// <summary>
/// The fader of a script that has one volume.
/// </summary>
/// <param name="script">The script.</param>
/// <returns>The fader.</returns>
let private only script =
    [ 0 .. String.length script ] |> List.tryPick (Fader.at script) |> Option.get

/// <summary>
/// The script once the hand lets go.
/// </summary>
/// <param name="script">The script.</param>
/// <param name="fader">The fader.</param>
/// <returns>The script.</returns>
let private written script fader =
    match fader |> Fader.kept script with
    | None -> script
    | Some(put, _) -> script.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)

/// <summary>
/// The fader opens on the number, on its sign and on its unit, and is named after the part it belongs to.
/// </summary>
[<Fact>]
let ``a volume is found wherever it is clicked`` () =
    let from = line.IndexOf "-7.0"

    for at in from .. from + 8 do
        let fader = Fader.at line at
        Assert.Equal(Some(from, "-7.0", -7.0, "bass · volume", "bass"), fader |> Option.map (fun fader -> fader.From, fader.Written, fader.Stands, fader.Title, fader.Part))

    Assert.Equal(None, Fader.at line (from - 1))
    Assert.Equal(None, Fader.at line (from + 9))
    Assert.Equal(8, line |> only |> Fader.length)

/// <summary>
/// What is not played has no fader, and neither has a number whose sign belongs to a sum.
/// </summary>
/// <param name="script">The script, with a caret sign.</param>
[<Theory>]
[<InlineData("// Part.volume -7‸.0<dB>")>]
[<InlineData("let a = \"-7‸.0<dB>\"")>]
[<InlineData("(* Part.volume -7‸.0<dB> *)")>]
[<InlineData("let a = 3.0<dB>--7‸.0<dB>")>]
[<InlineData("let a = Part.volume -7‸.0<Hz>")>]
[<InlineData("let a = Part.volume 90‸.0<dB>")>]
[<InlineData("let a = Part.volume -90‸.0<dB>")>]
[<InlineData("‸")>]
let ``where no volume is played there is no fader`` script = Assert.Equal(None, found script)

/// <summary>
/// A volume with no name before it is called after its verb.
/// </summary>
[<Fact>]
let ``a volume is named after what it is given to`` () =
    Assert.Equal(Some("volume", ""), found "tune |> Part.volume 3‸<dB>" |> Option.map (fun fader -> fader.Title, fader.Part))
    Assert.Equal(Some("loud", "loud"), found "let loud = 3‸<dB>" |> Option.map (fun fader -> fader.Title, fader.Part))

/// <summary>
/// The ends of the scale, nought, and what lies past the ends.
/// </summary>
[<Fact>]
let ``the scale goes from its least to its most`` () =
    Assert.Equal<float list>([ 0.0; 0.0; 0.74; 1.0; 1.0 ], [ -90.0; Fader.least; 0.0; Fader.most; 90.0 ] |> List.map Fader.share)
    Assert.Equal<float list>([ Fader.least; Fader.least; Fader.most; Fader.most ], [ -1.0; 0.0; 1.0; 2.0 ] |> List.map Fader.decibels)

/// <summary>
/// Every step of the scale has a place of its own, further along than the one before, that gives it back.
/// </summary>
[<Fact>]
let ``a volume and its place on the scale answer each other`` () =
    let steps = [ -600 .. 240 ] |> List.map (fun tenths -> float tenths / 10.0)
    Assert.All(steps, fun decibels -> Assert.Equal(decibels, decibels |> Fader.share |> Fader.decibels, 9))
    Assert.All(steps |> List.map Fader.share |> List.pairwise, fun (before, after) -> Assert.True(before < after))

/// <summary>
/// Pulled, a fader keeps to half decibels, or to tenths when it is moved finely.
/// </summary>
[<Fact>]
let ``a fader keeps to its steps`` () =
    let fader = only line
    Assert.Equal(-12.5, (fader |> Fader.pulled Fader.coarse (Fader.share -12.3)).Stands, 9)
    Assert.Equal(-12.3, (fader |> Fader.pulled Fader.fine (Fader.share -12.3)).Stands, 9)
    Assert.Equal(-6.5, (fader |> Fader.stepped Fader.coarse 1).Stands, 9)
    Assert.Equal(-7.1, (fader |> Fader.stepped Fader.fine -1).Stands, 9)
    Assert.Equal(Fader.most, (fader |> Fader.stepped Fader.coarse 1000).Stands)
    Assert.Equal(Fader.least, (fader |> Fader.stepped Fader.coarse -1000).Stands)

/// <summary>
/// Letting go writes the number and nothing else, wherever the hand stands.
/// </summary>
[<Fact>]
let ``only the number is written`` () =
    for tenths in -600 .. 240 do
        let stands = float tenths / 10.0
        let after = { only line with Stands = stands } |> written line
        Assert.Equal(stands, (only after).Stands)
        Assert.StartsWith("let bass = \". a1 a1\" |> Notes.on Synths.tightBass |> Part.volume ", after)
        Assert.EndsWith("<dB>", after)

/// <summary>
/// A fader that was not moved, or was put back, leaves the script as it was written, to the letter.
/// </summary>
[<Fact>]
let ``a volume put back is written as it was`` () =
    let script = "let a = tune |> Part.volume -7<dB>"
    let fader = only script
    Assert.Equal(None, fader |> Fader.kept script)
    let moved = { fader with Stands = 2.0 }
    let after = moved |> written script
    Assert.Equal("let a = tune |> Part.volume 2.0<dB>", after)
    let there = moved |> Fader.kept script |> Option.map snd |> Option.get
    Assert.Equal(script, there |> Fader.putBack |> written after)

/// <summary>
/// A script that says something else in that place by now is left alone.
/// </summary>
/// <param name="script">The script.</param>
[<Theory>]
[<InlineData("")>]
[<InlineData("let bass = 1")>]
[<InlineData("let bass = \". a1 a1\" |> Notes.on Synths.tightBass |> Part.volume -8.0<dB>")>]
let ``a script written in meanwhile is left alone`` script =
    Assert.Equal(None, { only line with Stands = 2.0 } |> Fader.kept script)

/// <summary>
/// The song asked for the notes of a volume differs from the script in that number alone, whatever the volume is moved to.
/// </summary>
[<Fact>]
let ``the notes of a volume are asked for with a number in its place`` () =
    let expected = line.Replace("-7.0", "-1.3203125")
    Assert.Equal(expected, only line |> Fader.asking -1.3203125 line)
    let after = { only line with Stands = 11.0 } |> written line
    Assert.Equal(expected, only after |> Fader.asking -1.3203125 after)

/// <summary>
/// The volume is shown with its sign.
/// </summary>
[<Fact>]
let ``a volume is shown with its sign and its unit`` () =
    Assert.Equal<string list>([ "−7.0 dB"; "0.0 dB"; "+3.5 dB" ], [ -7.0; -0.0; 3.5 ] |> List.map (fun stands -> { only line with Stands = stands } |> Fader.shown))

/// <summary>
/// One character is taken out, doubled or changed at a time: whatever is left, asking for a fader anywhere and writing it back never fails.
/// </summary>
[<Fact>]
let ``a damaged line never makes the fader fail`` () =
    for at in 0 .. line.Length - 1 do
        for damaged in [ line.Remove(at, 1); line.Insert(at, string line[at]); line.Remove(at, 1).Insert(at, "\""); line.Remove(at, 1).Insert(at, "9") ] do
            for place in 0 .. damaged.Length do
                match Fader.at damaged place with
                | None -> ()
                | Some fader -> Assert.Equal(damaged.Length, (fader |> Fader.asking fader.Stands damaged |> String.length) - (string fader.Stands).Length + fader.Written.Length)

/// <summary>
/// The fader of the number with a unit in a script that has one.
/// </summary>
/// <param name="script">The script.</param>
/// <returns>The fader.</returns>
let private measured script =
    [ 0 .. String.length script ] |> List.tryPick (Fader.measured script) |> Option.get

/// <summary>
/// The range of a number follows what it is given to: the same unit goes further in one place than in another.
/// </summary>
/// <param name="script">The script.</param>
/// <param name="title">What it is called.</param>
/// <param name="shown">What is shown.</param>
/// <param name="least">What is written at the lower end.</param>
/// <param name="most">What is written at the upper end.</param>
[<Theory>]
[<InlineData("let a = tune |> Flow.rise 900.0<Hz>", "a · rise", "900.0 Hz", "20.0", "20000.0")>]
[<InlineData("let a = wave |> Sound.tremolo 6.0<Hz>", "a · tremolo", "6.0 Hz", "0.05", "20.0")>]
[<InlineData("let a = { Attack = 0.002<s> }", "a · Attack", "2 ms", "0.0005", "2.0")>]
[<InlineData("let a = tune |> Sound.lasting 1.5<s>", "a · lasting", "1.5 s", "0.005", "10.0")>]
[<InlineData("let a = tune |> Part.swing 58<pct>", "a · swing", "58 %", "50", "80")>]
[<InlineData("let a = tune |> Part.mutate 10<pct>", "a · mutate", "10 %", "0", "100")>]
[<InlineData("let a = tune |> Part.humanise 8<ms>", "a · humanise", "8 ms", "0", "50")>]
[<InlineData("let a = tune |> Part.at (Place.at 45.0<degree>)", "a · at", "45.0°", "-360.0", "360.0")>]
[<InlineData("let a = Place.near |> Place.raised 2.0<metre>", "a · raised", "2.0 m", "0.1", "20.0")>]
[<InlineData("let a = tune |> Bars.together 16<bar>", "a · together", "16 bars", "1", "64")>]
[<InlineData("let a = tune |> Bars.together 1<bar>", "a · together", "1 bar", "1", "64")>]
[<InlineData("let a = tune |> Part.shift 0.75<beat>", "a · shift", "¾ beat", "0.125", "16.0")>]
[<InlineData("let a = page |> Tracker.rows 4<row/beat>", "a · rows", "4 rows a beat", "1", "16")>]
[<InlineData("let a = parts |> Song.inOrder 138.0<bpm>", "a · tempo", "138.0 bpm", "40.0", "240.0")>]
let ``a number has the range of its unit and of what it is given to`` script title shown least most =
    let fader = measured script
    Assert.Equal((title, shown), (fader.Title, Fader.shown fader))
    let number = fader.Written

    let writtenAt place =
        fader |> Fader.pulled Fader.coarse place |> written script

    Assert.Equal<string list>([ script.Replace(number + "<", least + "<"); script.Replace(number + "<", most + "<") ], [ 0.0; 1.0 ] |> List.map writtenAt)

/// <summary>
/// Hertz and seconds go by their ratio: the middle of the scale is as many times the least as the most is of the middle.
/// </summary>
[<Fact>]
let ``the middle of a scale of hertz is a ratio`` () =
    let fader = measured "let a = tune |> Flow.rise 900.0<Hz>"
    Assert.Equal(632.0, fader |> Fader.value 0.5, 0)
    Assert.Equal(632.0, (fader |> Fader.pulled Fader.fine 0.5).Stands)
    Assert.Equal(630.0, (fader |> Fader.pulled Fader.coarse 0.5).Stands)

/// <summary>
/// Every step of the keys moves a number, wherever it stands, until it is at the end.
/// </summary>
/// <param name="script">The script.</param>
[<Theory>]
[<InlineData("Flow.rise 20.0<Hz>")>]
[<InlineData("Part.humanise 1<ms>")>]
[<InlineData("Echo.after 1<ms>")>]
[<InlineData("Sound.lasting 0.005<s>")>]
[<InlineData("Place.raised 0.1<metre>")>]
[<InlineData("Part.shift 0.125<beat>")>]
[<InlineData("Bars.together 1<bar>")>]
[<InlineData("Song.inOrder 40.0<bpm>")>]
let ``no step of the keys is lost`` script =
    let up = List.unfold (fun fader -> let next = fader |> Fader.stepped Fader.fine 1 in if next = fader then None else Some(next, next)) (measured script)
    let top = List.last up
    Assert.Equal(1.0, top |> Fader.along top.Stands, 9)
    let down = List.unfold (fun fader -> let next = fader |> Fader.stepped Fader.fine -1 in if next = fader then None else Some(next, next)) top
    Assert.Equal(0.0, (List.last down |> Fader.along (List.last down).Stands), 9)

/// <summary>
/// A number of bars that the row of steps does not have is given a step of its own, and a fraction of a beat can be picked.
/// </summary>
[<Fact>]
let ``bars and beats go from one that can be picked to the next`` () =
    let bars = measured "Bars.together 14<bar>"
    Assert.Equal<float list>([ 12.0; 14.0; 16.0 ], [ -1; 0; 1 ] |> List.map (fun count -> (bars |> Fader.stepped Fader.coarse count).Stands))
    let beats = measured "Part.shift 0.5<beat>"
    Assert.Equal<string list>([ "¼ beat"; "½ beat"; "¾ beat"; "1 beat" ], [ -1; 0; 1 ] |> List.map (fun count -> beats |> Fader.stepped Fader.coarse count) |> fun some -> some @ [ List.last some |> Fader.stepped Fader.coarse 1 ] |> List.map Fader.shown)

/// <summary>
/// A beat tapped evenly gives its tempo from the second tap on, a tap that is a little off is evened out, and a pause begins anew.
/// </summary>
[<Fact>]
let ``a tempo is tapped`` () =
    let tempo = measured "Song.inOrder 138.0<bpm>"
    let tapped times = (times |> List.fold (fun fader time -> fader |> Fader.tapped time) tempo).Stands
    Assert.Equal(138.0, tapped [ 10.0 ])
    Assert.Equal(120.0, tapped [ 10.0; 10.5 ])
    Assert.Equal(120.0, tapped [ 10.0; 10.52; 11.0; 11.5; 12.0 ])
    Assert.Equal(120.0, tapped [ 10.0; 10.5; 13.0 ])
    Assert.Equal(100.0, tapped [ 10.0; 10.5; 13.0; 13.6 ])
    Assert.Equal(240.0, tapped [ 10.0; 10.01 ])
    let volume = only line
    Assert.Equal(volume, volume |> Fader.tapped 1.0 |> Fader.tapped 1.5)

/// <summary>
/// What is not played, what is part of a sum and what lies past the range has no fader. A volume keeps its own.
/// </summary>
/// <param name="script">The script.</param>
[<Theory>]
[<InlineData("// Part.swing 58<pct>")>]
[<InlineData("let a = \"58<pct>\"")>]
[<InlineData("Part.swing 20<pct>")>]
[<InlineData("Flow.rise 90000.0<Hz>")>]
[<InlineData("Part.volume -7.0<dB>")>]
[<InlineData("Part.swing 58<apple>")>]
[<InlineData("Part.swing 58")>]
let ``where no number can be moved there is no fader of one`` script =
    Assert.Equal<Fader list>([], [ 0 .. String.length script ] |> List.choose (Fader.measured script))

/// <summary>
/// One character is taken out, doubled or changed at a time: asking for a number, moving it and writing it never fails, and changes nothing but the number.
/// </summary>
[<Fact>]
let ``a damaged number never makes the fader fail`` () =
    let line = "let a = tune |> Part.shift 0.75<beat> |> Flow.rise 900.0<Hz>"

    for at in 0 .. line.Length - 1 do
        for damaged in [ line.Remove(at, 1); line.Insert(at, string line[at]); line.Remove(at, 1).Insert(at, "9") ] do
            for place in 0 .. damaged.Length do
                match Fader.measured damaged place with
                | None -> ()
                | Some fader ->
                    let after = fader |> Fader.stepped Fader.coarse 1 |> written damaged
                    Assert.StartsWith(damaged.Substring(0, fader.From), after)
                    Assert.EndsWith(damaged.Substring(fader.From + String.length fader.Written), after)
