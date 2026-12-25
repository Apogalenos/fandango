module Fandango.Lowering.Tests.InstrumentTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Tracker
open Fandango.Kernel
open Fandango.Oracle

let private bass = Synths.tightBass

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
/// The samples Fonia's instrument gives for a phrase, its two sides brought to one as Fonia does for a sound.
/// </summary>
/// <param name="instrument">The instrument.</param>
/// <param name="notes">The notes.</param>
/// <returns>The samples.</returns>
let private byFonia instrument notes =
    match instrument |> Instrument.recording notes |> Fonia.Wav.Recording.channels with
    | [| one |] -> one
    | channels -> Array.map2 (fun near far -> float32 ((float near + float far) / 2.0)) channels[0] channels[1]

/// <summary>
/// Phrases by hand, each at its first sample, added together in a length of silence.
/// </summary>
/// <param name="length">The samples.</param>
/// <param name="phrases">The first sample of each phrase with its samples.</param>
/// <returns>The samples of the whole.</returns>
let private laid length phrases =
    Array.init length (fun index ->
        phrases
        |> List.sumBy (fun (first, samples) -> samples |> Array.tryItem (index - first) |> Option.defaultValue 0.0f))

/// <summary>
/// The samples of some parts together for some bars at 120 beats a minute.
/// </summary>
/// <param name="bars">The bars.</param>
/// <param name="parts">The parts.</param>
/// <returns>The samples, or the faults.</returns>
let private rendered bars parts =
    [ parts |> Bars.together bars ]
    |> Song.inOrder 120.0<bpm>
    |> Lowered.song
    |> Result.map (fun phrase ->
        match Oracle.rendered 1.0<s> phrase with
        | Ok samples -> samples
        | Error fault -> failwith $"{fault}")

/// <summary>
/// Some parts render to the phrases Fonia's instruments give, laid by hand.
/// </summary>
/// <param name="bars">The bars.</param>
/// <param name="phrases">The first sample of each phrase with its samples.</param>
/// <param name="parts">The parts.</param>
let private equalsHand bars phrases parts =
    match rendered bars parts with
    | Error faults -> failwith $"{faults}"
    | Ok samples ->
        Assert.True(samples |> Array.exists (fun sample -> abs sample > 0.01f))
        Assert.Equal(Ok(), Oracle.sameSamples (laid samples.Length phrases) samples |> Result.mapError (fun difference -> $"{difference}"))

/// <summary>
/// The phrases planned for some parts together for some bars at 120 beats a minute.
/// </summary>
/// <param name="bars">The bars.</param>
/// <param name="parts">The parts.</param>
/// <returns>The phrases, or the faults.</returns>
let private plannedFor bars parts =
    match parts |> Bars.together bars with
    | Part.Faulty faults -> failwith $"{faults}"
    | Part.Playable pattern ->
        let window = Span.make Rational.zero (Time.ofBars (Time.ofInt (int bars))) |> Result.defaultWith (fun fault -> failwith $"{fault}")
        Pattern.query (Seed 0UL) window pattern |> Performance.planned 120.0

let private line = [ at 0.0 A2 0.5; at 0.5 A2 0.5; at 1.0 C3 0.5; at 1.5 E3 0.5 ]

[<Fact>]
/// <summary>
/// The approved line: a bar of written notes is one phrase of the instrument, to the bit.
/// </summary>
let ``a text on an instrument is the instrument's own phrase bit for bit`` () =
    [ "a2 a2 c3 e3" |> Notes.on bass ] |> equalsHand 1<bar> [ 0, byFonia bass line ]

[<Fact>]
/// <summary>
/// A list of notes and a figure are played on an instrument as a text is.
/// </summary>
let ``a list and a figure are played on an instrument`` () =
    [ [ A2; A2; C3; E3 ] |> Notes.on bass ] |> equalsHand 1<bar> [ 0, byFonia bass line ]
    [ "a2 a2 c3 e3" |> Notes.read |> Notes.on bass ] |> equalsHand 1<bar> [ 0, byFonia bass line ]

[<Fact>]
/// <summary>
/// A figure that comes round again is the same phrase again, begun where the round begins, over what still rings.
/// </summary>
let ``each round of a figure is the phrase again where the round begins`` () =
    let phrase = byFonia wood line
    [ "a2 a2 c3 e3" |> Notes.on wood ] |> equalsHand 2<bar> [ 0, phrase; 96000, phrase ]

[<Fact>]
/// <summary>
/// The notes of a chord reach the instrument in one phrase, which is not the same as each note alone.
/// </summary>
let ``a chord is one phrase of the instrument`` () =
    let together = byFonia wood [ at 0.0 A3 2.0; at 0.0 C4 2.0; at 0.0 E4 2.0 ]
    [ [ A3; C4; E4 ] |> Chord.on wood ] |> equalsHand 1<bar> [ 0, together ]

[<Fact>]
/// <summary>
/// An accented note is played firmly.
/// </summary>
let ``an accent is played firmly`` () =
    [ "a2! a2" |> Notes.on wood ] |> equalsHand 1<bar> [ 0, byFonia wood [ at 0.0 A2 1.0 |> Played.firmly; at 1.0 A2 1.0 ] ]

[<Fact>]
/// <summary>
/// A phrase that begins with a rest begins at its first note.
/// </summary>
let ``a rest before the first note moves the phrase and is not part of it`` () =
    [ ". a2 . e3" |> Notes.on bass ] |> equalsHand 1<bar> [ 24000, byFonia bass [ at 0.0 A2 0.5; at 1.0 E3 0.5 ] ]

[<Fact>]
/// <summary>
/// However often a figure comes round, and in whichever section, its phrase is computed once.
/// </summary>
let ``equal phrases are planned once with every beat they are heard at`` () =
    let section = [ "a2 a2 c3 e3" |> Notes.on bass ] |> Bars.together 2<bar>

    match [ [ section; section ] |> Bars.inOrder ] |> plannedFor 4<bar> with
    | Ok [ plan ] -> Assert.Equal<float<beat> list>([ 0.0<beat>; 4.0<beat>; 8.0<beat>; 12.0<beat> ], plan.Beats)
    | other -> failwith $"{other}"

[<Fact>]
/// <summary>
/// Notes at thirds of a bar, which no float holds exactly, make the same phrase in every round.
/// </summary>
let ``rounds of notes at uneven times are still one phrase`` () =
    match [ "a2 c3 e3" |> Notes.on bass ] |> plannedFor 9<bar> with
    | Ok [ plan ] -> Assert.Equal(9, List.length plan.Beats)
    | other -> failwith $"{other}"

[<Fact>]
/// <summary>
/// Two hands on one instrument are one phrase; the same hands on two instruments are two.
/// </summary>
let ``parts that sound together on one instrument are one phrase`` () =
    let count parts =
        match plannedFor 1<bar> parts with
        | Ok plans -> plans |> List.map (fun plan -> List.length plan.Strokes)
        | Error faults -> failwith $"{faults}"

    Assert.Equal<int list>([ 6 ], count [ "a2 e2" |> Notes.on wood; "a4 c5 e5 c5" |> Notes.on wood ])
    Assert.Equal<int list>([ 2; 4 ], count [ "a2 e2" |> Notes.on bass; "a4 c5 e5 c5" |> Notes.on wood ])

[<Fact>]
/// <summary>
/// A long round on one hand carries the short rounds of the other; rounds that only touch stay apart.
/// </summary>
let ``rounds of different lengths join where they overlap`` () =
    match [ "a2 | e2" |> Notes.on wood; "a4 c5" |> Notes.on wood ] |> plannedFor 4<bar> with
    | Ok [ plan ] ->
        Assert.Equal(6, List.length plan.Strokes)
        Assert.Equal<float<beat> list>([ 0.0<beat>; 8.0<beat> ], plan.Beats)
    | other -> failwith $"{other}"

[<Fact>]
/// <summary>
/// A note moved by humanise moves inside its phrase, and none is lost or moved before the start of the song.
/// </summary>
let ``humanised notes move inside their phrase`` () =
    match [ "a2 a2 c3 e3" |> Notes.on bass |> Part.humanise 20<ms> 100<pct> ] |> plannedFor 2<bar> with
    | Ok plans ->
        Assert.Equal(8, plans |> List.sumBy (fun plan -> plan.Strokes.Length * plan.Beats.Length))
        Assert.True(plans |> List.forall (fun plan -> plan.Beats |> List.forall (fun beat -> beat >= 0.0<beat>)))
        Assert.True(plans |> List.forall (fun plan -> plan.Strokes |> List.map _.After |> List.min = 0.0<s>))
        Assert.True(plans |> List.exists (fun plan -> plan.Strokes |> List.exists (fun stroke -> stroke.After * 2.0 / 1.0<s> % 1.0 <> 0.0)))
    | Error faults -> failwith $"{faults}"

[<Fact>]
/// <summary>
/// What an instrument cannot do is told, never left out in silence.
/// </summary>
let ``steering an instrument and holding a note beyond a minute are faults`` () =
    let moved = [ A2 ] |> Notes.on bass |> Part.steer Port.cutoff (Flow.rise 400.0<Hz> 900.0<Hz> 1<bar>)
    Assert.Equal(Error [ InstrumentNotSteered "Tight Bass" ], rendered 1<bar> [ moved ] |> Result.map ignore)

    match [ [ [ A2 ] |> Notes.on bass ] |> Bars.together 1<bar> ] |> Song.inOrder 2.0<bpm> |> Lowered.song with
    | Error faults -> Assert.Equal<SongFault list>([ InstrumentHeldTooLong("Tight Bass", 120.0) ], faults)
    | Ok _ -> failwith "a note of two minutes was accepted"

[<Fact>]
/// <summary>
/// A phrase whose last note begins after ten minutes is refused, since an instrument would play that note too early.
/// </summary>
let ``a phrase of more than ten minutes is a fault`` () =
    let long = String.concat " | " (List.replicate 400 "a2") |> Notes.on bass
    Assert.Equal(Error [ InstrumentPhraseTooLong("Tight Bass", 798.0) ], rendered 400<bar> [ long ] |> Result.map ignore)

[<Fact>]
/// <summary>
/// A sound and an instrument sound in one section, each as it does alone.
/// </summary>
let ``sounds and instruments play in one section`` () =
    let tone = Synth.sine Port.pitch |> Synth.envelope Envelope.pluck |> Synth.level 0.1
    let alone part = rendered 1<bar> [ part ] |> Result.defaultWith (fun faults -> failwith $"{faults}")
    let first, second = "a4 e4" |> Notes.on tone, "a2 a2 c3 e3" |> Notes.on bass

    match rendered 1<bar> [ first; second ] with
    | Ok both -> Assert.Equal(Ok(), Oracle.sameSamples (laid both.Length [ 0, alone first; 0, alone second ]) both |> Result.mapError (fun difference -> $"{difference}"))
    | Error faults -> failwith $"{faults}"

[<Fact>]
/// <summary>
/// Parts on the same instrument are equal values; the same notes on another instrument are not.
/// </summary>
let ``parts on an instrument are values with equality`` () =
    let song part = [ part ] |> Song.inOrder 120.0<bpm>
    Assert.Equal(song ([ A2 ] |> Notes.on bass), song ([ A2 ] |> Notes.on bass))
    Assert.NotEqual(song ([ A2 ] |> Notes.on bass), song ([ A2 ] |> Notes.on Synths.warmBass))

/// <summary>
/// A line whose player is an argument of no stated type.
/// </summary>
/// <param name="sound">The sound.</param>
/// <returns>The part.</returns>
let private lineOn sound = "a2 c3" |> Notes.on sound

[<Fact>]
/// <summary>
/// A function of the user's own that takes a sound needs no type written, as before there were instruments.
/// </summary>
let ``a player of no stated type is a sound`` () =
    let tone = Synth.sine Port.pitch |> Synth.envelope Envelope.pluck
    Assert.Equal(Ok(), rendered 1<bar> [ lineOn tone ] |> Result.map ignore)

/// <summary>
/// The samples of one bar of parts.
/// </summary>
/// <param name="parts">The parts.</param>
/// <returns>The samples.</returns>
let private barOf parts =
    match [ parts |> Bars.together 1<bar> ] |> Song.inOrder 120.0<bpm> |> Lowered.song with
    | Error faults -> failwith $"{faults}"
    | Ok phrase ->
        match Oracle.rendered 1.0<s> phrase with
        | Ok found -> found
        | Error fault -> failwith $"{fault}"

/// <summary>
/// A tracker page on instruments is what the same music written as texts is, to the bit: notes held until an off, hits, and volumes as strength.
/// </summary>
[<Fact>]
let ``a tracker page on instruments equals the same music as texts`` () =
    let ba = Synths.warmBass |> Tracker.voice
    let sn = Synths.snare |> Tracker.voice

    let page =
        [ (a_2, ba, ___, ___), (___, __, ___, ___)
          (___, __, ___, ___), (hit, sn, v32, ___)
          (off, __, ___, ___), (___, __, ___, ___)
          (c_3, __, v48, ___), (hit, __, v64, ___) ]
        |> Tracker.rows 1<row/beat>

    let bass = "a2~ . . c3" |> Notes.on Synths.warmBass
    let snare = ". x . x" |> Hits.on Synths.snare |> Part.strength "50 50 50 100"
    let firm = "a2~ . . c3" |> Notes.on Synths.warmBass |> Part.strength "75 75 75 75"
    let alone channel = page |> Tracker.channel channel
    Assert.Equal<float32 array>(barOf [ snare ], barOf [ alone 2<ch> ])
    let written, paged = barOf [ firm ], barOf [ alone 1<ch> ]
    Assert.Equal<float32 array>((barOf [ bass ])[..70000], paged[..70000])
    Assert.NotEqual<float32 array>(written[..70000], paged[..70000])
    Assert.Equal<float32 array>(written[80000..], paged[80000..])

/// <summary>
/// A volume of nought is silence, and an effect on an instrument is a fault, for an instrument cannot be steered.
/// </summary>
[<Fact>]
let ``a tracker page keeps an instrument to what it can do`` () =
    let ba = Synths.warmBass |> Tracker.voice
    let vi3 = vib 30.0<cent>
    let silent = [ (a_2, ba, v00, ___), (___, __, ___, ___) ] |> Tracker.rows 1<row/beat>
    let wavering = [ (a_2, ba, ___, vi3), (___, __, ___, ___) ] |> Tracker.rows 1<row/beat>
    Assert.DoesNotContain(barOf [ silent; "a2" |> Notes.on Synths.warmBass |> Part.volume -60.0<dB> ], (fun sample -> abs sample > 0.01f))

    match [ [ wavering ] |> Bars.together 1<bar> ] |> Song.inOrder 120.0<bpm> |> Lowered.song with
    | Error [ InstrumentNotSteered _ ] -> ()
    | outcome -> failwith $"{outcome |> Result.map ignore}"

/// <summary>
/// A chord written in a text sounds as its notes do in parts of their own, on an instrument and on a sound, held notes too.
/// </summary>
[<Fact>]
let ``a chord in a text sounds as its notes together`` () =
    let written = "a3+c4+e4~ . f3+a3 ." |> Notes.on Synths.darkPad
    let apart = [ "a3 . f3 ."; "c4 . a3 ."; "e4~ . . ." ] |> List.map (Notes.on Synths.darkPad)
    Assert.Equal<float32 array>(barOf apart, barOf [ written ])
