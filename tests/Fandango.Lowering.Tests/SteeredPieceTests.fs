module Fandango.Lowering.Tests.SteeredPieceTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Oracle

let private squelch = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 4.0) |> Synth.envelope Envelope.pluck |> Synth.level 0.15

let private plain = Synth.sine Port.pitch |> Synth.envelope Envelope.pluck |> Synth.level 0.15

let private figure = [ A1; C2; E2; G2 ]

let private line = figure |> Notes.on squelch

/// <summary>
/// The four notes of the figure written by hand against Fonia, a beat each, round and round from a beat for a number of beats.
/// </summary>
/// <param name="from">The beat the first note is at.</param>
/// <param name="count">How many notes.</param>
/// <returns>Each note at its beat.</returns>
let private written from count =
    [ for index in 0 .. count - 1 -> float (from + index) * 1.0<beat>, Phrase.note squelch figure[index % 4] 1.0<beat> ]

/// <summary>
/// A move of the cut-off written by hand against Fonia.
/// </summary>
/// <param name="from">The value it starts at.</param>
/// <param name="until">The value it ends at.</param>
/// <param name="beats">The beats it lasts.</param>
/// <returns>The act.</returns>
let private move from until beats =
    Steer.towards Port.cutoff (Fonia.Flow.between from until |> Fonia.Flow.lastingBeats beats)

/// <summary>
/// The samples of a phrase at 120, with a second after its end.
/// </summary>
/// <param name="phrase">The phrase, with its tempo.</param>
/// <returns>The samples.</returns>
let private samples phrase =
    match Oracle.rendered 1.0<s> phrase with
    | Ok found -> found
    | Error fault -> failwith $"{fault}"

/// <summary>
/// The samples of sections as a song at 120.
/// </summary>
/// <param name="sections">The sections.</param>
/// <returns>The samples.</returns>
let private played sections =
    match sections |> Song.inOrder 120.0<bpm> |> Lowered.song with
    | Ok phrase -> samples phrase
    | Error faults -> failwith $"{faults}"

/// <summary>
/// Asserts that sections render to the bits of a phrase written by hand.
/// </summary>
/// <param name="hand">The phrases by hand, each at its beat.</param>
/// <param name="sections">The sections.</param>
let private equalsHand hand sections =
    let expected = hand |> Phrase.at |> Phrase.tempo 120.0<bpm> |> samples
    Assert.Equal(Ok(), Oracle.sameSamples expected (played sections) |> Result.mapError (fun difference -> $"{difference}"))

/// <summary>
/// Notes by hand under acts by hand.
/// </summary>
/// <param name="acts">The acts, each at its beat.</param>
/// <param name="notes">The notes, each at its beat.</param>
/// <returns>The steered phrase at nought.</returns>
let private under acts notes =
    0.0<beat>, Phrase.at notes |> Phrase.steer acts

[<Fact>]
/// <summary>
/// A climb over a whole section equals Fonia's own steering of the same notes, and is not what the unsteered part gives.
/// </summary>
let ``a rise over a section equals the hand piece bit for bit`` () =
    let steered = [ line |> Part.steer Port.cutoff (Flow.rise 350.0<Hz> 2000.0<Hz> 2<bar>) ] |> Bars.together 2<bar>
    [ steered ] |> equalsHand [ written 0 8 |> under [ 0.0<beat>, move 350.0<Hz> 2000.0<Hz> 8.0<beat> ] ]
    Assert.True(Oracle.sameSamples (played [ steered ]) (played [ [ line ] |> Bars.together 2<bar> ]) |> Result.isError)

[<Fact>]
/// <summary>
/// In a song of three sections the movement begins again with each section it is in, and a section without one is not steered.
/// </summary>
let ``a movement begins with its section`` () =
    let bass sweep = [ line |> Part.steer Port.cutoff sweep ] |> Bars.together 1<bar>

    [ bass (Flow.rise 400.0<Hz> 1200.0<Hz> 1<bar>); [ line ] |> Bars.together 1<bar>; bass (Flow.fall 2000.0<Hz> 400.0<Hz> 1<bar>) ]
    |> equalsHand
        (under [ 0.0<beat>, move 400.0<Hz> 1200.0<Hz> 4.0<beat> ] (written 0 4)
         :: under [ 8.0<beat>, move 2000.0<Hz> 400.0<Hz> 4.0<beat> ] (written 8 4)
         :: written 4 4)

[<Fact>]
/// <summary>
/// A part that enters in the second bar takes up the movement where it has got to.
/// </summary>
let ``a part that enters late joins the movement under way`` () =
    [ [ line |> Part.steer Port.cutoff (Flow.rise 400.0<Hz> 2000.0<Hz> 2<bar>) |> Part.from 2<bar> ] |> Bars.together 2<bar> ]
    |> equalsHand [ written 4 4 |> under [ 0.0<beat>, move 400.0<Hz> 2000.0<Hz> 8.0<beat> ] ]

[<Fact>]
/// <summary>
/// A movement longer than its section is cut with it: a fall that would begin after the end is never heard and is no fault.
/// </summary>
let ``a movement longer than its section is cut with it`` () =
    [ [ line |> Part.steer Port.cutoff (Flow.rise 400.0<Hz> 2000.0<Hz> 2<bar> |> Flow.thenFall 300.0<Hz> 1<bar>) ] |> Bars.together 1<bar> ]
    |> equalsHand [ written 0 4 |> under [ 0.0<beat>, move 400.0<Hz> 2000.0<Hz> 8.0<beat> ] ]

[<Fact>]
/// <summary>
/// A part moved a beat later takes its movement with it, and the note before the movement begins has its first value.
/// </summary>
let ``a part moved later takes its movement along`` () =
    let turned = [ 0.0<beat>, Phrase.note squelch G2 1.0<beat> ] @ written 1 3

    [ [ line |> Part.steer Port.cutoff (Flow.rise 400.0<Hz> 1600.0<Hz> 1<bar>) |> Part.shift 1.0<beat> ] |> Bars.together 1<bar> ]
    |> equalsHand [ turned |> under [ 0.0<beat>, Steer.set Port.cutoff 400.0<Hz>; 1.0<beat>, move 400.0<Hz> 1600.0<Hz> 4.0<beat> ] ]

[<Fact>]
/// <summary>
/// A part moved a bar earlier starts in the middle of its movement: half of the climb is left, then the fall.
/// </summary>
let ``a part moved earlier starts inside its movement`` () =
    [ [ line
        |> Part.steer Port.cutoff (Flow.rise 400.0<Hz> 2000.0<Hz> 2<bar> |> Flow.thenFall 400.0<Hz> 1<bar>)
        |> Part.shift -4.0<beat> ]
      |> Bars.together 2<bar> ]
    |> equalsHand
        [ written 0 8
          |> under [ 0.0<beat>, move 1200.0<Hz> 2000.0<Hz> 4.0<beat>; 4.0<beat>, move 2000.0<Hz> 400.0<Hz> 4.0<beat> ] ]

[<Fact>]
/// <summary>
/// A part moved to after the end of its movement keeps the last value.
/// </summary>
let ``a part moved past its movement keeps the last value`` () =
    [ [ line |> Part.steer Port.cutoff (Flow.rise 400.0<Hz> 2000.0<Hz> 1<bar>) |> Part.shift -8.0<beat> ] |> Bars.together 1<bar> ]
    |> equalsHand [ written 0 4 |> under [ 0.0<beat>, Steer.set Port.cutoff 2000.0<Hz> ] ]

[<Fact>]
/// <summary>
/// Two controls move at once, each on its own, and a control steered again takes the later movement alone.
/// </summary>
let ``two controls move together and the later movement of one control replaces the earlier`` () =
    let second = Port.hertz "second"
    let twice = squelch |> Filter.lowPass second (Q 1.0)
    let opening = Steer.towards second (Fonia.Flow.between 500.0<Hz> 3000.0<Hz> |> Fonia.Flow.lastingBeats 4.0<beat>)
    let notes = [ for index in 0..3 -> float index * 1.0<beat>, Phrase.note twice figure[index] 1.0<beat> ]

    [ [ figure
        |> Notes.on twice
        |> Part.steer Port.cutoff (Flow.rise 100.0<Hz> 200.0<Hz> 1<bar> |> Flow.thenFall 50.0<Hz> 1<bar>)
        |> Part.steer second (Flow.rise 500.0<Hz> 3000.0<Hz> 1<bar>)
        |> Part.steer Port.cutoff (Flow.hold 900.0<Hz>) ]
      |> Bars.together 1<bar> ]
    |> equalsHand [ notes |> under [ 0.0<beat>, opening; 0.0<beat>, Steer.set Port.cutoff 900.0<Hz> ] ]

[<Fact>]
/// <summary>
/// Hits are steered as notes are, each taking up the movement where it is struck.
/// </summary>
let ``hits are steered too`` () =
    let hits = [ for beat in 0..3 -> float beat * 1.0<beat>, Phrase.hit squelch C1 ]

    [ [ "x x x x" |> Hits.on squelch |> Part.steer Port.cutoff (Flow.rise 400.0<Hz> 2000.0<Hz> 1<bar>) ] |> Bars.together 1<bar> ]
    |> equalsHand [ hits |> under [ 0.0<beat>, move 400.0<Hz> 2000.0<Hz> 4.0<beat> ] ]

[<Fact>]
/// <summary>
/// The faults of a movement and of the part it steers are told together, and the song carries them.
/// </summary>
let ``the faults of a movement are carried by the part`` () =
    match [] |> Notes.on squelch |> Part.steer Port.cutoff (Flow.rise 900.0<Hz> 300.0<Hz> 0<bar>) with
    | Part.Playable _ -> failwith "a part with faults can be played"
    | Part.Faulty faults ->
        Assert.True(
            ([ MovementRefused(LastsNoBar("Flow.rise", 0)); MovementRefused(DoesNotRise(900.0, 300.0)); NoNotes "Notes.on" ] = faults),
            $"{faults}"
        )

[<Fact>]
/// <summary>
/// Steering a control that the sound does not have is a fault that names the control, never a silence.
/// </summary>
let ``a control the sound does not have is a fault`` () =
    match
        [ [ figure |> Notes.on plain |> Part.steer Port.cutoff (Flow.hold 900.0<Hz>) ] |> Bars.together 1<bar> ]
        |> Song.inOrder 120.0<bpm>
        |> Lowered.song
    with
    | Error faults -> failwith $"{faults}"
    | Ok phrase ->
        match phrase |> Score.compile 48000<Hz> with
        | Error faults ->
            Assert.Contains(
                faults,
                fun fault ->
                    match fault with
                    | PhraseFault.PortMissing(_, "cutoff", _) -> true
                    | _ -> false
            )
        | Ok _ -> failwith "a missing control was not refused"
