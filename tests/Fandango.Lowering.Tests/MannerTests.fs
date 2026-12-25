module Fandango.Lowering.Tests.MannerTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Oracle

let private piano = Acoustic.acousticGrandPiano

let private wood = Acoustic.marimba

/// <summary>
/// A note of a phrase written by hand.
/// </summary>
/// <param name="from">The seconds it starts at.</param>
/// <param name="pitch">The note.</param>
/// <param name="lasting">The seconds it is held.</param>
/// <returns>The note.</returns>
let private at from pitch lasting = Played.at (from * 1.0<s>) pitch (lasting * 1.0<s>)

/// <summary>
/// The samples of a recording, its two sides brought to one as Fonia does for a sound.
/// </summary>
/// <param name="recording">The recording.</param>
/// <returns>The samples.</returns>
let private oneSide recording =
    match Fonia.Wav.Recording.channels recording with
    | [| one |] -> one
    | channels -> Array.map2 (fun near far -> float32 ((float near + float far) / 2.0)) channels[0] channels[1]

/// <summary>
/// The samples of some parts together for one bar at 120 beats a minute.
/// </summary>
/// <param name="parts">The parts.</param>
/// <returns>The samples, or the faults.</returns>
let private rendered parts =
    [ parts |> Bars.together 1<bar> ]
    |> Song.inOrder 120.0<bpm>
    |> Lowered.song
    |> Result.map (fun phrase ->
        match Oracle.rendered 1.0<s> phrase with
        | Ok samples -> samples
        | Error fault -> failwith $"{fault}")

/// <summary>
/// The samples of one part that must play.
/// </summary>
/// <param name="part">The part.</param>
/// <returns>The samples.</returns>
let private heard part = rendered [ part ] |> Result.defaultWith (fun faults -> failwith $"{faults}")

/// <summary>
/// A part renders to samples made by hand, which are not silence, to the bit, and to silence after them.
/// </summary>
/// <param name="expected">The samples by hand.</param>
/// <param name="part">The part.</param>
let private equals expected part =
    let samples = heard part
    let laid = Array.init samples.Length (fun index -> expected |> Array.tryItem index |> Option.defaultValue 0.0f)
    Assert.True(expected |> Array.exists (fun sample -> abs sample > 0.01f))
    Assert.Equal(Ok(), Oracle.sameSamples laid samples |> Result.mapError (fun difference -> $"{difference}"))

/// <summary>
/// The loudest sample.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>Its size.</returns>
let private peak samples = samples |> Array.map (abs >> float) |> Array.max

[<Fact>]
/// <summary>
/// The strengths written are the strengths Fonia's instrument is given, an accent a quarter above and never above the most.
/// </summary>
let ``written strengths are the instrument's own to the bit`` () =
    let force share played = played |> Played.strength share

    let byHand =
        wood
        |> Instrument.recording [ at 0.0 A3 0.5 |> force 0.2; at 0.5 C4 0.5; at 1.0 E4 0.5 |> force 0.55; at 1.5 A4 0.5 |> force 1.0 ]
        |> oneSide

    "a3 c4 e4! a4!" |> Notes.on wood |> Part.strength "20 . 30 90" |> equals byHand

[<Fact>]
/// <summary>
/// The pedal goes down with the first note, and a change of it comes up just after the new note and down again a little later.
/// </summary>
let ``the written pedal is the piano's own to the bit`` () =
    let byHand =
        piano
        |> Instrument.pedal 0.0<s> 1.02<s>
        |> Instrument.pedal 1.11<s> 1.5<s>
        |> Instrument.recording [ at 0.0 C4 0.5; at 0.5 E4 0.5; at 1.0 A3 0.5; at 1.5 C4 0.5 ]
        |> oneSide

    let line = "c4 e4 a3 c4" |> Notes.on piano
    line |> Part.pedal "x ~ x ." |> equals byHand
    Assert.True(Oracle.sameSamples (heard line) (heard (line |> Part.pedal "x ~ x .")) |> Result.isError)

[<Fact>]
/// <summary>
/// Volume multiplies the samples of a part and leaves its tone alone, on an instrument and on a sound.
/// </summary>
let ``volume in decibels multiplies a part`` () =
    let tone = Synth.sine Port.pitch |> Synth.envelope Envelope.pluck |> Synth.level 0.1

    for part in [ "a3 e4" |> Notes.on wood; "a3 e4!" |> Notes.on tone; ". x" |> Hits.on tone; ". x" |> Hits.on Synths.snare ] do
        Assert.Equal(10.0 ** (-6.0 / 20.0), peak (heard (part |> Part.volume -6.0<dB>)) / peak (heard part), 4)

[<Fact>]
/// <summary>
/// A sound has no touch, so its strength is a share of its level.
/// </summary>
let ``the strength of a sound is a share of its level`` () =
    let tone = Synth.sine Port.pitch |> Synth.envelope Envelope.pluck |> Synth.level 0.1
    let line = "a3" |> Notes.on tone
    Assert.Equal(0.4, peak (heard (line |> Part.strength "40")) / peak (heard line), 4)

[<Fact>]
/// <summary>
/// A hit on an instrument is Fonia's own hit, at the strength written.
/// </summary>
let ``a hit on an instrument is its own hit to the bit`` () =
    let byHand share = Synths.snare |> Instrument.recording [ at 0.0 D2 0.15 |> Played.strength share ] |> oneSide
    let snare = "x" |> Hits.on Synths.snare
    snare |> equals (byHand 1.0)
    snare |> Part.strength "40" |> equals (byHand 0.4)

[<Fact>]
/// <summary>
/// A finished sound of a stated length, such as a drum made from a falling sine, has no pitch and is struck whole.
/// </summary>
let ``a finished sound of its own length is struck whole`` () =
    let falling = Fonia.Synth.Synth.sineAt (Fonia.Patch.Patch.envelope [ Fonia.Synth.Synth.exponential 0.0 0.1 150.0 -1.6; Fonia.Synth.Synth.straight 0.1 0.3 48.0 48.0 ])
    let drum = falling |> Sound.lasting 0.3<s>
    let faded = drum |> Synth.envelope { Attack = 0.0<s>; Decay = 0.25<s>; Sustain = 0.0; Release = 0.02<s> }
    let whole, shaped = heard ("x" |> Hits.on drum), heard ("x" |> Hits.on faded)
    Assert.Equal(1.0, peak whole, 2)
    Assert.True(peak whole[12000..14000] > 0.9)
    Assert.True(peak shaped > 0.5 && peak shaped[12100..] < 0.01)

[<Fact>]
/// <summary>
/// A pedal written for what has none is told, not left out in silence.
/// </summary>
let ``a pedal on a sound or a hit is a fault`` () =
    let tone = Synth.sine Port.pitch |> Synth.envelope Envelope.pluck
    Assert.Equal(Error [ NoPedalToPress ], rendered [ "a3" |> Notes.on tone |> Part.pedal "x" ] |> Result.map ignore)
    Assert.Equal(Error [ NoPedalToPress ], rendered [ "x" |> Hits.on Synths.snare |> Part.pedal "x" ] |> Result.map ignore)
