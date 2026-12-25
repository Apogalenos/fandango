module Fandango.Lowering.Tests.TrackerPieceTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Tracker
open Fandango.Oracle

let private deep = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 2.0) |> Synth.envelope { Envelope.pluck with Sustain = 0.8 } |> Synth.level 0.15

let private lead = Synth.sine Port.pitch |> Synth.envelope { Envelope.pluck with Sustain = 0.6; Release = 0.4<s> } |> Synth.level 0.15

let private ba = deep |> Tracker.voice

let private le = lead |> Tracker.voice

let private ar3 = arp 3<semi>

/// <summary>
/// The samples of a phrase.
/// </summary>
/// <param name="phrase">The phrase.</param>
/// <returns>The samples.</returns>
let private samples phrase =
    match Oracle.rendered 1.0<s> phrase with
    | Ok found -> found
    | Error fault -> failwith $"{fault}"

/// <summary>
/// The samples of one bar of a page.
/// </summary>
/// <param name="page">The page as a part.</param>
/// <returns>The samples.</returns>
let private played page =
    match [ [ page ] |> Bars.together 1<bar> ] |> Song.inOrder 120.0<bpm> |> Lowered.song with
    | Ok phrase -> samples phrase
    | Error faults -> failwith $"{faults}"

/// <summary>
/// A bar of a page renders to the samples of the notes written by hand.
/// </summary>
/// <param name="hand">The notes, each at its beat.</param>
/// <param name="page">The page as a part.</param>
let private equalsHand hand page =
    let expected = hand |> Phrase.at |> Phrase.tempo 120.0<bpm> |> samples
    Assert.Equal(Ok(), Oracle.sameSamples expected (played page) |> Result.mapError (fun difference -> $"{difference}"))

/// <summary>
/// The acts of an effect that shakes A3 with C4 over a row of a quarter of a beat, written by hand.
/// </summary>
/// <param name="from">The beats from the start of the note to the row.</param>
/// <returns>The acts.</returns>
let private shaken from =
    let tuned note = Steer.set Port.pitch (Note.frequency Tuning.standard note)

    [ for tick, note in List.indexed [ A3; C4; A3; C4; A3; C4; A3 ] -> (from + float tick / 24.0) * 1.0<beat>, tuned note ]

/// <summary>
/// The pitch of a note set at once.
/// </summary>
/// <param name="note">The note.</param>
/// <returns>The act.</returns>
let private tuned note = Steer.set Port.pitch (Note.frequency Tuning.standard note)

/// <summary>
/// The glide from one note to another over a beat.
/// </summary>
/// <param name="from">The note it starts at.</param>
/// <param name="until">The note it goes to.</param>
/// <returns>The act.</returns>
let private glide from until =
    Steer.towards
        Port.pitch
        (Fonia.Flow.between (Note.frequency Tuning.standard from) (Note.frequency Tuning.standard until) |> Fonia.Flow.lastingBeats 1.0<beat>)

let private wobble = Layer.named "by hand"

/// <summary>
/// A waver of some cents, six times a second.
/// </summary>
/// <param name="depth">The cents.</param>
/// <returns>The act.</returns>
let private wavering depth =
    Steer.bend Port.pitch wobble (Fonia.Flow.sine 6.0<Hz> |> Fonia.Flow.scale depth)

/// <summary>
/// The cells of one channel beside a silent one, a row to a beat.
/// </summary>
/// <param name="cells">The cells.</param>
/// <returns>The part.</returns>
let private alone cells =
    cells |> List.map (fun cell -> cell, (___, __, ___, ___)) |> Tracker.rows 1<row/beat>

/// <summary>
/// Notes, a release, a volume and hits together.
/// </summary>
[<Fact>]
let ``a page equals the hand piece bit for bit`` () =
    [ (a_2, ba, ___, ___), (e_4, le, ___, ___), (hit, le, ___, ___)
      (___, __, ___, ___), (off, __, ___, ___), (___, __, ___, ___)
      (a_2, __, v32, ___), (___, __, ___, ___), (hit, __, ___, ___)
      (g_1, __, ___, ___), (g_4, __, ___, ___), (___, __, ___, ___) ]
    |> Tracker.rows 1<row/beat>
    |> equalsHand
        [ 0.0<beat>, Phrase.note deep A2 2.0<beat>
          2.0<beat>, Phrase.note (deep |> Synth.level 0.5) A2 1.0<beat>
          3.0<beat>, Phrase.note (deep |> Synth.level 0.5) G1 1.0<beat>
          0.0<beat>, Phrase.note lead E4 1.0<beat>
          3.0<beat>, Phrase.note lead G4 1.0<beat>
          0.0<beat>, Phrase.hit lead C1
          2.0<beat>, Phrase.hit lead C1 ]

/// <summary>
/// Off lets the release be heard and cut does not.
/// </summary>
[<Fact>]
let ``cut stops the sound at once where off lets it die away`` () =
    let stopped = Synth.sine Port.pitch |> Synth.envelope { Envelope.pluck with Sustain = 0.6; Release = 0.002<s> } |> Synth.level 0.15
    let page ending = [ (a_3, le, ___, ___), (___, __, ___, ___); (ending, __, ___, ___), (___, __, ___, ___); (___, __, ___, ___), (___, __, ___, ___); (___, __, ___, ___), (___, __, ___, ___) ]
    page cut |> Tracker.rows 1<row/beat> |> equalsHand [ 0.0<beat>, Phrase.note stopped A3 1.0<beat> ]
    page off |> Tracker.rows 1<row/beat> |> equalsHand [ 0.0<beat>, Phrase.note lead A3 1.0<beat> ]

/// <summary>
/// The note alternates with the note three semitones up, six times in its row, and is itself again afterwards.
/// </summary>
[<Fact>]
let ``arp shakes the note in its row only`` () =
    let rows = (a_3, le, ___, ar3) :: List.replicate 15 (___, __, ___, ___)
    let page = rows |> List.map (fun cell -> cell, (___, __, ___, ___)) |> Tracker.rows 4<row/beat>
    let plain = (a_3, le, ___, ___) :: List.replicate 15 (___, __, ___, ___)

    page |> equalsHand [ 0.0<beat>, Phrase.note lead A3 4.0<beat> |> Phrase.steer (shaken 0.0) ]
    Assert.True(Oracle.sameSamples (played page) (plain |> List.map (fun cell -> cell, (___, __, ___, ___)) |> Tracker.rows 4<row/beat> |> played) |> Result.isError)

/// <summary>
/// The effect belongs to its row and its note, wherever the note began, in every channel and every round of the page.
/// </summary>
/// <remarks>Notes that start together are added in the order written, and floating-point sums depend on it to the last bit: the lowering puts each steered group after the plain notes that sounded before it, so the hand piece does too.</remarks>
[<Fact>]
let ``arp works in a later row of a held note in each round and leaves the other channel alone`` () =
    let note at = at * 1.0<beat>, Phrase.note lead A3 1.5<beat> |> Phrase.steer (shaken 0.5)
    let under at = at * 1.0<beat>, Phrase.note deep A2 2.0<beat>

    [ (___, __, ___, ___), (a_2, ba, ___, ___)
      (___, __, ___, ___), (___, __, ___, ___)
      (a_3, le, ___, ___), (___, __, ___, ___)
      (___, __, ___, ___), (___, __, ___, ___)
      (___, __, ___, ar3), (___, __, ___, ___)
      (___, __, ___, ___), (___, __, ___, ___)
      (___, __, ___, ___), (___, __, ___, ___)
      (___, __, ___, ___), (___, __, ___, ___) ]
    |> Tracker.rows 4<row/beat>
    |> equalsHand [ under 0.0; under 2.0; note 0.5; note 2.5 ]

/// <summary>
/// The note under way arrives by the end of the row, stays there and is not struck again.
/// </summary>
[<Fact>]
let ``por slides the note that sounds to the one written`` () =
    [ (a_3, le, ___, ___); (c_4, __, ___, por); (e_3, __, ___, por); (___, __, ___, ___) ]
    |> alone
    |> equalsHand [ 0.0<beat>, Phrase.note lead A3 4.0<beat> |> Phrase.steer [ 0.0<beat>, tuned A3; 1.0<beat>, glide A3 C4; 2.0<beat>, glide C4 E3 ] ]

/// <summary>
/// Rows of the same depth are one waver, which stops where the rows do.
/// </summary>
[<Fact>]
let ``vib wavers without a break through the rows that ask for it`` () =
    [ (a_3, le, ___, ___); (___, __, ___, vib 30.0<cent>); (___, __, ___, vib 30.0<cent>); (___, __, ___, ___) ]
    |> alone
    |> equalsHand
        [ 0.0<beat>,
          Phrase.note lead A3 4.0<beat>
          |> Phrase.steer [ 0.0<beat>, tuned A3; 1.0<beat>, wavering 30.0<cent>; 3.0<beat>, Steer.unmodulate Port.pitch wobble ] ]

/// <summary>
/// A second depth is another waver, and the last one is left on to the end of the note.
/// </summary>
[<Fact>]
let ``a waver follows a slide and changes its depth`` () =
    [ (a_3, le, ___, ___); (c_4, __, ___, por); (___, __, ___, vib 20.0<cent>); (___, __, ___, vib 60.0<cent>) ]
    |> alone
    |> equalsHand
        [ 0.0<beat>,
          Phrase.note lead A3 4.0<beat>
          |> Phrase.steer
              [ 0.0<beat>, tuned A3
                1.0<beat>, glide A3 C4
                2.0<beat>, wavering 20.0<cent>
                3.0<beat>, Steer.unmodulate Port.pitch wobble
                3.0<beat>, wavering 60.0<cent> ] ]

/// <summary>
/// The other note of arp is counted from the note the slide went to.
/// </summary>
[<Fact>]
let ``arp after a slide shakes the note it went to`` () =
    let sixth tick = (2.0 + float tick / 6.0) * 1.0<beat>

    [ (e_3, le, ___, ___); (a_3, __, ___, por); (___, __, ___, ar3); (off, __, ___, ___) ]
    |> alone
    |> equalsHand
        [ 0.0<beat>,
          Phrase.note lead E3 3.0<beat>
          |> Phrase.steer (
              [ 0.0<beat>, tuned E3; 1.0<beat>, glide E3 A3 ]
              @ [ for tick, note in List.indexed [ A3; C4; A3; C4; A3; C4; A3 ] -> sixth tick, tuned note ]
          ) ]

/// <summary>
/// The events of the first beats of a page, each moved by the same nudge, as samples at 120 beats a minute.
/// </summary>
/// <param name="milliseconds">The nudge.</param>
/// <param name="page">The page as a part.</param>
/// <returns>The samples.</returns>
let private nudgedBy milliseconds page =
    match page, Span.make Rational.zero (Time.ofInt 4) with
    | Part.Playable pattern, Ok window ->
        Pattern.query (Seed 0UL) window pattern
        |> List.map (fun event -> { event with Nudge = Time.ofInt milliseconds })
        |> Lower.events 120.0<bpm>
        |> Result.map samples
        |> Result.defaultWith (fun faults -> failwith $"{faults}")
    | Part.Playable _, Error _
    | Part.Faulty _, _ -> failwith "the page does not play"

/// <summary>
/// A nudged note takes its slide, its waver and its arp along: at 120 beats a minute ten milliseconds are a fiftieth of a beat.
/// </summary>
[<Fact>]
let ``what moves one note follows it when it is nudged`` () =
    let page = [ (___, __, ___, ___); (a_3, le, ___, ar3); (c_4, __, ___, por); (___, __, ___, vib 30.0<cent>) ] |> alone

    let sixth tick = float tick / 6.0 * 1.0<beat>

    let hand =
        [ 1.0<beat> + 0.02<beat>,
          Phrase.note lead A3 3.0<beat>
          |> Phrase.steer (
              [ for tick, note in List.indexed [ A3; C4; A3; C4; A3; C4; A3 ] -> sixth tick, tuned note ]
              @ [ 1.0<beat>, glide A3 C4; 2.0<beat>, wavering 30.0<cent>; 3.0<beat>, Steer.unmodulate Port.pitch wobble ]
          ) ]
        |> Phrase.at
        |> Phrase.tempo 120.0<bpm>
        |> samples

    Assert.Equal(Ok(), Oracle.sameSamples hand (nudgedBy 10 page) |> Result.mapError (fun difference -> $"{difference}"))

/// <summary>
/// A movement over the whole part stays where it is while the notes and their own effects are nudged under it.
/// </summary>
[<Fact>]
let ``a movement over a page stays while its nudged notes take their effects along`` () =
    let page = [ (a_2, ba, ___, ___); (___, __, ___, vib 30.0<cent>); (e_2, __, ___, ___); (___, __, ___, ___) ] |> alone
    let sweep = Flow.rise 400.0<Hz> 2000.0<Hz> 1<bar>
    let late = 0.02<beat>
    let climb = Steer.towards Port.cutoff (Fonia.Flow.between 400.0<Hz> 2000.0<Hz> |> Fonia.Flow.lastingBeats 4.0<beat>)

    let hand =
        [ late,
          Phrase.note deep A2 2.0<beat>
          |> Phrase.steer [ 0.0<beat>, tuned A2; 1.0<beat>, wavering 30.0<cent>; 2.0<beat>, Steer.unmodulate Port.pitch wobble ]
          2.0<beat> + late, Phrase.note deep E2 2.0<beat> ]
        |> Phrase.at
        |> Phrase.steer [ 0.0<beat>, climb ]
        |> Phrase.tempo 120.0<bpm>
        |> samples

    Assert.Equal(Ok(), Oracle.sameSamples hand (page |> Part.steer Port.cutoff sweep |> nudgedBy 10) |> Result.mapError (fun difference -> $"{difference}"))

/// <summary>
/// A movement of the pitch over the part replaces the effects of a nudged note, as it does those of a note in its place.
/// </summary>
[<Fact>]
let ``a movement of the pitch overrules the effects of nudged notes`` () =
    let page effect = [ (a_3, le, ___, ___); (___, __, ___, effect); (___, __, ___, ___); (___, __, ___, ___) ] |> alone
    let held effect = page effect |> Part.steer Port.pitch (Flow.hold 330.0<Hz>) |> nudgedBy 10
    Assert.Equal(Ok(), Oracle.sameSamples (held None) (held ar3) |> Result.mapError (fun difference -> $"{difference}"))
    Assert.True(Oracle.sameSamples (nudgedBy 10 (page None)) (held None) |> Result.isError)

/// <summary>
/// The order of the approved lines: a page three times and once turned by two steps, one after another, then nothing.
/// </summary>
[<Fact>]
let ``pages put in order equal the hand piece bit for bit`` () =
    let groove =
        [ (a_2, ba, ___, ___); (___, __, ___, ___); (___, __, ___, ___); (___, __, ___, ___); (e_2, __, ___, ___); (___, __, ___, ___); (g_2, __, ___, ___); (___, __, ___, ___) ]
        |> List.map (fun cell -> cell, (___, __, ___, ___))
        |> Tracker.rows 4<row/beat>

    let order = [ groove; groove; groove |> Part.turn 2<step>; groove ] |> Bars.inOrder
    let round from = [ from, Phrase.note deep A2 1.0<beat>; from + 1.0<beat>, Phrase.note deep E2 0.5<beat>; from + 1.5<beat>, Phrase.note deep G2 0.5<beat> ]
    let turned = [ 4.0<beat>, Phrase.note deep G2 0.5<beat>; 4.5<beat>, Phrase.note deep A2 1.0<beat>; 5.5<beat>, Phrase.note deep E2 0.5<beat> ]
    let hand = round 0.0<beat> @ round 2.0<beat> @ turned @ round 6.0<beat> |> Phrase.at |> Phrase.tempo 120.0<bpm> |> samples

    match [ order ] |> Song.inOrder 120.0<bpm> |> Lowered.song with
    | Ok phrase -> Assert.Equal(Ok(), Oracle.sameSamples hand (samples phrase) |> Result.mapError (fun difference -> $"{difference}"))
    | Error faults -> failwith $"{faults}"
