module Fandango.Scene.Tests.CurveTests

open System
open Xunit
open Fandango.Scene
open Fonia
open Fonia.Primitives

let private pluck = "let a = saw |> Synth.envelope { Attack = 0.002<s>; Decay = 0.3<s>; Sustain = 0.25; Release = 0.03<s> }"

let private sweep = "let a = Flow.rise 500.0<Hz> 1900.0<Hz> 12<bar> |> Flow.thenFall 700.0<Hz> 4<bar>"

/// <summary>
/// The curve at some words of a script.
/// </summary>
/// <param name="words">The words.</param>
/// <param name="script">The script.</param>
/// <returns>The curve.</returns>
let private held words script =
    (string script).IndexOf(string words) |> Curve.at script |> Option.get

/// <summary>
/// The script once the hand lets go of a curve.
/// </summary>
/// <param name="script">The script.</param>
/// <param name="curve">The curve.</param>
/// <returns>The script.</returns>
let private written script curve =
    match curve |> Curve.kept script with
    | Some(put, _) -> (string script).Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
    | None -> string script

/// <summary>
/// The curve opens at the number that was clicked, with the point that number moves in the hand.
/// </summary>
[<Fact>]
let ``a number opens its curve at its own point`` () =
    Assert.Equal<int list>([ 0; 1; 1; 3 ], [ "0.002"; "0.3"; "0.25"; "0.03<" ] |> List.map (fun words -> (held words pluck).Held))
    Assert.Equal<int list>([ 0; 1; 1; 2; 2 ], [ "500.0"; "1900.0"; "12<"; "700.0"; "4<" ] |> List.map (fun words -> (held words sweep).Held))
    Assert.Equal("a · envelope", (held "0.3" pluck).Title)

/// <summary>
/// A curve with a number that is worked out elsewhere is left alone, and so is one in a remark.
/// </summary>
[<Fact>]
let ``what cannot be read is left alone`` () =
    for script in
        [ "{ Attack = 0.002<s>; Decay = decay; Sustain = 0.2; Release = 0.03<s> }"
          "saw |> Filter.lowPass Port.cutoff (Q resonance)"
          "Flow.rise low 1900.0<Hz> 12<bar>"
          "// Flow.rise 500.0<Hz> 1900.0<Hz> 12<bar>" ] do
        for character in 0 .. script.Length - 1 do
            Assert.Equal(None, script |> Curve.at <| character)

/// <summary>
/// The envelope that is drawn has the straight parts that Fonia is given for the same numbers, and fades on a line once the note is let go.
/// </summary>
[<Fact>]
let ``the envelope is the one Fonia plays`` () =
    let curve = held "0.3" pluck
    let level second = curve |> Curve.loud 1.0 second
    let near expected second = Assert.Equal(expected, level second, 9)

    for second, expected in [ 0.0, 0.0; 0.001, 0.5; 0.002, 1.0; 0.152, 0.625; 0.302, 0.25; 0.9, 0.25; 1.015, 0.125; 1.03, 0.0; 2.0, 0.0 ] do
        near expected second

/// <summary>
/// The filter that is drawn is Fonia's own: a click sent through it has the same strength at every frequency, to a tenth of a decibel.
/// </summary>
[<Fact>]
let ``the filter is the one Fonia plays`` () =
    let through cutoff sharp frequency =
        let rate = SampleRate.create 48000 |> Result.defaultWith (fun faults -> failwith $"{faults}")
        let gains = StateVariableFilter.gains rate cutoff sharp |> Result.defaultWith (fun faults -> failwith $"{faults}")
        let click = Array.init 24000 (fun sample -> float32 (max 0 (1 - sample)))
        let sounded = Array.zeroCreate 24000
        StateVariableFilter.fill LowPassOutput gains StateVariableFilter.initial (ReadOnlySpan click) (Span sounded) |> ignore
        let heard = sounded |> Array.map float |> List.ofArray
        let angle = 2.0 * Math.PI * frequency / 48000.0
        let real = heard |> List.mapi (fun index value -> value * cos (angle * float index)) |> List.sum
        let other = heard |> List.mapi (fun index value -> value * sin (angle * float index)) |> List.sum
        10.0 * Math.Log10(real * real + other * other)

    for cutoff, sharp in [ 1000.0, 9.0; 400.0, 0.7; 6000.0, 2.0 ] do
        for frequency in [ 100.0; 400.0; 1000.0; 3000.0; 9000.0 ] do
            Assert.Equal(through cutoff sharp frequency, frequency |> Curve.passed cutoff sharp, 1)

/// <summary>
/// A point that is led to where it stands says what the script says, and every point can be led.
/// </summary>
[<Fact>]
let ``a point is led across and up`` () =
    for script, words in [ pluck, "0.3"; sweep, "1900.0"; "saw |> Filter.lowPassAt 800.0<Hz> (Q 1.1)", "800.0" ] do
        let curve = held words script

        for point in 0 .. List.length (Curve.knobs curve) - 1 do
            let curve = curve |> Curve.holding point
            Assert.Equal(script, curve |> Curve.led Fader.fine (Curve.points curve |> List.item point) |> written script)

    let led = held "800.0" "saw |> Filter.lowPassAt 800.0<Hz> (Q 1.1)" |> Curve.led Fader.coarse (0.3333, 0.5)
    Assert.Equal("saw |> Filter.lowPassAt 200.0<Hz> (Q 1.0)", led |> written "saw |> Filter.lowPassAt 800.0<Hz> (Q 1.1)")

/// <summary>
/// A movement is never led where Fandango would refuse it: a rise stays a rise, and a fall a fall.
/// </summary>
[<Fact>]
let ``a rise stays a rise`` () =
    let curve = held "1900.0" sweep
    let low = curve |> Curve.led Fader.coarse (0.5, 0.0)
    Assert.Equal(1900.0, (List.item 1 low.Numbers).Stands)
    let high = curve |> Curve.led Fader.coarse (0.25, 0.8)
    Assert.Equal("let a = Flow.rise 500.0<Hz> 5000.0<Hz> 8<bar> |> Flow.thenFall 700.0<Hz> 4<bar>", high |> written sweep)

/// <summary>
/// Letting go writes all numbers in one, wherever their lengths change, and putting back writes them as they were.
/// </summary>
[<Fact>]
let ``a curve is one step to undo`` () =
    let curve = held "0.002" pluck |> Curve.stepped Fader.coarse 40 0 |> Curve.holding 1 |> Curve.stepped Fader.coarse -5 3
    let put, now = curve |> Curve.kept pluck |> Option.get
    let next = pluck.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
    Assert.NotEqual<string>(pluck, next)
    Assert.Equal(None, now |> Curve.kept next)
    Assert.Equal(pluck, now |> Curve.putBack |> written next)
