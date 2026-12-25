module Fandango.Offline.Tests.ReadmeExamplesTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Tracker

let private lead = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 3.0) |> Synth.envelope Envelope.pluck |> Synth.level 0.15

let private melody = [ A3; E4; C4; A4 ] |> Notes.on lead

/// <summary>
/// The README's first example, as it is written there, not run.
/// </summary>
let private aTune () =
    [ [ melody ] |> Bars.together 4<bar> ]
    |> Song.inOrder 120.0<bpm>
    |> Song.toWav "tune.wav"

let private bass = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 2.5) |> Synth.envelope { Envelope.pluck with Sustain = 0.8 } |> Synth.level 0.15
let private drum = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck |> Synth.level 0.15
let private bassline = [ A1; A1; C2; E2 ] |> Notes.on bass
let private chords = [ A3; C4; E4 ] |> Chord.on lead
let private kick = drum |> Hits.evenly 4<hit> 4<step>
let private hats = drum |> Hits.evenly 5<hit> 16<step> |> Part.turn 2<step>

/// <summary>
/// The README's second example, as it is written there, not run.
/// </summary>
let private aGroove () =
    [ [ bassline; chords; kick; hats ] |> Bars.together 4<bar> ]
    |> Song.inOrder 126.0<bpm>
    |> Song.toWav "groove.wav"

let private late = melody |> Part.from 3<bar>
let private offBeat = melody |> Part.shift 0.5<beat>
let private slipping = melody |> Part.slip 1<step> 4<bar>

/// <summary>
/// The README's third example, as it is written there, not run.
/// </summary>
let private aCanon () =
    [ [ melody; slipping ] |> Bars.together 16<bar> ]
    |> Song.inOrder 120.0<bpm>
    |> Song.toWav "canon.wav"

/// <summary>
/// The moments of the README's song.
/// </summary>
type private Moment =
    | Intro
    | Verse
    | Chorus
    | Outro

/// <summary>
/// The section of a moment of the README's song.
/// </summary>
/// <param name="moment">The moment.</param>
/// <returns>The section.</returns>
let private arrange moment =
    match moment with
    | Intro -> [ bassline; hats ] |> Bars.together 2<bar>
    | Verse -> [ bassline; kick; hats; melody ] |> Bars.together 4<bar>
    | Chorus -> [ bassline; kick; hats; chords ] |> Bars.together 4<bar>
    | Outro -> [ chords ] |> Bars.together 2<bar>

/// <summary>
/// The README's last example, as it is written there, not run.
/// </summary>
let private aWholeSong () =
    [ Intro; Verse; Chorus; Verse; Chorus; Outro ]
    |> List.map arrange
    |> Song.inOrder 126.0<bpm>
    |> Song.toWav "song.wav"

[<Fact>]
/// <summary>
/// The README's examples are compiled as code, and the songs they make lower without a fault: the file is not written.
/// </summary>
let ``the examples of the README build and their songs lower`` () =
    let songs =
        [ [ [ melody ] |> Bars.together 4<bar> ] |> Song.inOrder 120.0<bpm>
          [ [ bassline; chords; kick; hats ] |> Bars.together 4<bar> ] |> Song.inOrder 126.0<bpm>
          [ [ melody; slipping ] |> Bars.together 16<bar> ] |> Song.inOrder 120.0<bpm>
          [ Intro; Verse; Chorus; Verse; Chorus; Outro ] |> List.map arrange |> Song.inOrder 126.0<bpm> ]

    let lowered = songs |> List.map Lowered.song

    Assert.All(lowered, fun outcome -> Assert.True(Result.isOk outcome, $"{outcome}"))
    Assert.Equal(4, List.length lowered)
    Assert.NotEqual(late, offBeat)
    Assert.NotNull(box aTune)
    Assert.NotNull(box aGroove)
    Assert.NotNull(box aCanon)
    Assert.NotNull(box aWholeSong)

let private riff = "a1! . a1 c2 | e2~ . d2 c2" |> Notes.on bass
let private four = "x x x x" |> Hits.on drum
let private roll = ". . . xxxx" |> Hits.on drum
let private pulse = ". a1 a1 a1 :4 | % | . c2 c2 c2 :4 | %" |> Notes.on bass
let private pad = "a3+c4+e4 | g3+b3+d4" |> Notes.on lead
let private stabs = [ A3; C4; E4 ] |> Chord.on lead |> Part.rhythm ". . . x . . . . . . x . . . . ."
let private wide = "a3 c4 e4 a4" |> Notes.over 3<beat> lead

/// <summary>
/// The README's example of parts written as text, as it is written there, not run.
/// </summary>
let private aText () =
    [ [ riff; four; stabs ] |> Bars.together 4<bar>
      [ pulse; four; pad ] |> Bars.together 4<bar>
      [ riff; roll ] |> Bars.together 1<bar> ]
    |> Song.inOrder 126.0<bpm>
    |> Song.toWav "text.wav"

let private a = "a1! . a1 c2" |> Notes.read
let private b = "e2 . d2 c2" |> Notes.read
let private walking = [ a; a; b; a ] |> Notes.inOrder |> Notes.on bass
let private breathing = [ a; Notes.rest 4<beat>; b ] |> Notes.inOrder |> Notes.on bass
let private withFill = Notes.byBar 4<bar> (fun bar -> match bar with 4<bar> -> b | _ -> a) |> Notes.on bass
let private sameAgain = riff |> Part.order [ 1<bar>; 1<bar>; 2<bar>; 1<bar> ]
let private swung = hats |> Part.swing 58<pct>
let private ghosted = kick |> Part.ghosts 25<pct>
let private sometimes = four |> Part.chanceAt 4<step> 40<pct>
let private wandering = melody |> Part.mutate 10<pct>
let private loose = hats |> Part.humanise 8<ms> 12<pct>

/// <summary>
/// The README's example of groove and chance, as it is written there, not run.
/// </summary>
let private aSecondGroove () =
    [ [ walking; swung; ghosted; wandering ] |> Bars.together 8<bar> ]
    |> Song.inOrder 126.0<bpm>
    |> Song.toWav "groove2.wav"

[<Fact>]
/// <summary>
/// The README's examples of texts, figures, groove and chance are compiled as code, and every part of them lowers in a song without a fault.
/// </summary>
let ``the examples of texts figures and groove of the README build and their songs lower`` () =
    let songs =
        [ [ [ riff; four; stabs ] |> Bars.together 4<bar>; [ pulse; four; pad ] |> Bars.together 4<bar>; [ riff; roll ] |> Bars.together 1<bar> ] |> Song.inOrder 126.0<bpm>
          [ [ walking; swung; ghosted; wandering ] |> Bars.together 8<bar> ] |> Song.inOrder 126.0<bpm>
          [ [ wide; breathing; withFill; sameAgain; sometimes; loose; "cs3 eb4^" |> Notes.on bass ] |> Bars.together 4<bar> ] |> Song.inOrder 126.0<bpm> ]

    let lowered = songs |> List.map Lowered.song

    Assert.All(lowered, fun outcome -> Assert.True(Result.isOk outcome, $"{outcome}"))
    Assert.Equal(3, List.length lowered)
    Assert.NotNull(box aText)
    Assert.NotNull(box aSecondGroove)

[<Fact>]
/// <summary>
/// The mistake the README shows is reported with the sentence the README prints.
/// </summary>
let ``the mistake shown in the README gives the sentence shown`` () =
    let outcome = [ [ "a1 h3" |> Notes.on bass ] |> Bars.together 1<bar> ] |> Song.inOrder 120.0<bpm> |> Lowered.song
    Assert.Contains("h3: no note starts with the letter h at bar 1, step 2, character 4.", $"%A{outcome}")

let private opening =
    bassline |> Part.steer Port.cutoff (Flow.rise 400.0<Hz> 2400.0<Hz> 6<bar> |> Flow.thenFall 600.0<Hz> 2<bar>)

let private ba = bass |> Tracker.voice
let private le = lead |> Tracker.voice
let private dr = drum |> Tracker.voice

let private ar3 = arp 3<semi>
let private vi3 = vib 30.0<cent>

let private page =
    [ (a_1, ba, ___, ___), (a_3, le, ___, ar3), (hit, dr, ___, ___)
      (___, __, ___, ___), (___, __, ___, ___), (___, __, ___, ___)
      (a_1, __, v40, ___), (c_4, __, ___, por), (hit, dr, v24, ___)
      (off, __, ___, ___), (___, __, ___, vi3), (___, __, ___, ___)
      (c_2, ba, ___, ___), (___, __, ___, vi3), (hit, dr, ___, ___)
      (___, __, ___, ___), (off, __, ___, ___), (___, __, ___, ___)
      (e_2, __, ___, ___), (g_3, le, v48, ___), (hit, dr, v24, ___)
      (cut, __, ___, ___), (cut, __, ___, ___), (hit, dr, v32, ___) ]
    |> Tracker.rows 4<row/beat>

/// <summary>
/// The largest sample of a song without its sign, nought for one that does not render.
/// </summary>
/// <param name="song">The song.</param>
/// <returns>The peak, one being full scale.</returns>
let private peakOf song =
    match Song.rendered song with
    | Ok samples -> samples |> Array.map abs |> Array.max
    | Error _ -> 0.0f

[<Fact>]
/// <summary>
/// Every song the README makes is heard and stays within full scale, so that no player distorts it.
/// </summary>
let ``no song of the README goes over full scale`` () =
    let peaks =
        [ [ [ melody ] |> Bars.together 4<bar> ] |> Song.inOrder 120.0<bpm>
          [ [ bassline; chords; kick; hats ] |> Bars.together 4<bar> ] |> Song.inOrder 126.0<bpm>
          [ [ melody; slipping ] |> Bars.together 16<bar> ] |> Song.inOrder 120.0<bpm>
          [ [ riff; four; stabs ] |> Bars.together 4<bar>; [ riff; roll ] |> Bars.together 1<bar> ] |> Song.inOrder 126.0<bpm>
          [ [ walking; swung; ghosted; wandering ] |> Bars.together 8<bar> ] |> Song.inOrder 126.0<bpm>
          [ [ opening; kick; hats ] |> Bars.together 8<bar> ] |> Song.inOrder 126.0<bpm>
          [ [ page ] |> Bars.together 4<bar> ] |> Song.inOrder 126.0<bpm>
          [ Intro; Verse; Chorus; Verse; Chorus; Outro ] |> List.map arrange |> Song.inOrder 126.0<bpm> ]
        |> List.map peakOf

    Assert.All(peaks, fun peak -> Assert.InRange(peak, 0.1f, 1.0f))
    Assert.Equal(8, List.length peaks)

let private walk = "a2 a2 c3 e3 | a2 g2 e2 g2" |> Notes.on Synths.warmBass
let private snare = ". x . x" |> Hits.on Synths.snare |> Part.volume -6.0<dB>

let private piano =
    "a4 c5 e5 c5 | g4 b4 d5 b4"
    |> Notes.on Acoustic.acousticGrandPiano
    |> Part.strength "55 45 60 90 | 50 40 55 80"
    |> Part.pedal "x ~ ~ ~ | x ~ x ~"
    |> Part.volume 4.0<dB>

/// <summary>
/// The README's example of instruments is compiled as code and its song lowers without a fault.
/// </summary>
[<Fact>]
let ``the example of instruments of the README builds and its song lowers`` () =
    let song = [ [ walk; snare; piano ] |> Bars.together 4<bar> ] |> Song.inOrder 112.0<bpm>
    Assert.True(Result.isOk (Lowered.song song))
