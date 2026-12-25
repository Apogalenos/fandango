module Fandango.Session.Tests.SimulatedSessionTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Oracle
open Fandango.Pieces
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts

let policy = { Lead = 48000L }

let accepting = { Send = fun _ -> Ok() }

let gestures =
    [ { At = rat 11 2; Does = Play(bass, figure) }
      { At = rat 43 2; Does = Change(bass, Part.turn 1<step>) } ]

/// <summary>
/// The samples heard at each step, from nought to a sample in equal steps.
/// </summary>
/// <param name="every">The samples between steps.</param>
/// <param name="until">The last sample.</param>
/// <returns>The positions.</returns>
let heardEvery every until = [ 0L .. every .. until ]

/// <summary>
/// The sample at which a whole beat falls at 120 beats a minute.
/// </summary>
/// <param name="beat">The beat.</param>
/// <returns>The sample.</returns>
let at120 beat = int64 beat * 24000L

/// <summary>
/// A simulated session run over a scripted clock.
/// </summary>
/// <param name="every">The samples between steps.</param>
/// <param name="sink">The sink.</param>
/// <param name="script">The gestures.</param>
/// <returns>The simulated session at the end of 32 bars.</returns>
let private ranEvery every sink script =
    empty |> Simulation.start script |> Simulation.run policy sink (heardEvery every (at120 128))

/// <summary>
/// Every event the sink received, in order.
/// </summary>
/// <param name="simulated">The simulated session.</param>
/// <returns>The events, oldest first.</returns>
let received simulated =
    simulated.Received |> List.rev |> List.collect _.Events

/// <summary>
/// The note of the figure at a beat, by hand: the figure A3 E4 C4 A4 goes round the bar.
/// </summary>
/// <param name="beat">The beat.</param>
/// <returns>The strike.</returns>
let private oldAt beat = Sounded(Sounds.pluck, List.item (beat % 4) [ A3; E4; C4; A4 ])

/// <summary>
/// The note of the figure turned by a step, by hand: the last note comes first, A4 A3 E4 C4.
/// </summary>
/// <param name="beat">The beat.</param>
/// <returns>The strike.</returns>
let private newAt beat = Sounded(Sounds.pluck, List.item (beat % 4) [ A4; A3; E4; C4 ])

/// <summary>
/// The sounding event that the closed form has at a beat of the bass at 120 beats a minute.
/// </summary>
/// <param name="strike">The strike at the beat.</param>
/// <param name="beat">The beat.</param>
/// <returns>The event, one beat long, at the sample of its beat.</returns>
let private expectedAt strike beat =
    { Slot = bass
      Strike = strike
      Beat = whole beat
      Length = whole 1
      Sample = at120 beat
      Gain = 0.0<dB>
      Steerings = []
      Manners = [] }

/// <summary>
/// The closed form of the session: nothing before the landing at 8, the old part from 8 to 24, the new from 24, up to the beat handed.
/// </summary>
/// <param name="handed">The beat up to which events were handed.</param>
/// <returns>The events.</returns>
let private closedForm handed =
    [ 8 .. handed - 1 ] |> List.map (fun beat -> expectedAt (if beat < 24 then oldAt beat else newAt beat) beat)

[<Fact>]
/// <summary>
/// Thirty-two bars at 120 beats a minute, stepped every 512 samples, with a part played at 5.5 and changed at 21.5: the events the sink received are the closed form, worked by hand.
/// </summary>
let ``the events received are the old part from beat eight then the new from beat twenty-four`` () =
    let simulated = ranEvery 512L accepting gestures
    agree (closedForm 132, received simulated)

[<Fact>]
/// <summary>
/// The stretches received tile: the first starts at nought, each starts where the one before ended, and each holds only events inside it.
/// </summary>
let ``the stretches received have no gap and no repeat`` () =
    let stretches = (ranEvery 512L accepting gestures).Received |> List.rev
    agree (whole 0, (List.head stretches).Since)
    agree (true, stretches |> List.pairwise |> List.forall (fun (before, after) -> before.Until = after.Since))
    agree (true, stretches |> List.forall (fun found -> found.Events |> List.forall (fun event -> Beat.atMost found.Since event.Beat && Beat.below event.Beat found.Until)))
    agree (33, List.length stretches)

[<Fact>]
/// <summary>
/// The sink never received an event for a beat below the one it had been told was handed.
/// </summary>
let ``no event is received for a beat before the stretch it came in`` () =
    let stretches = (ranEvery 512L accepting gestures).Received |> List.rev
    agree (true, stretches |> List.forall (fun found -> found.Events |> List.forall (fun event -> Beat.atMost found.Since event.Beat)))

[<Fact>]
/// <summary>
/// Two runs of the same script give the same stretches and the same session.
/// </summary>
let ``two runs give the same`` () =
    let one = ranEvery 512L accepting gestures
    let other = ranEvery 512L accepting gestures
    agree (one.Received, other.Received)
    agree (one.Session, other.Session)

[<Fact>]
/// <summary>
/// The same script with the clock stepped every 4096 samples gives the same events and the same stretches.
/// </summary>
let ``a coarser clock gives the same events`` () =
    let fine = ranEvery 512L accepting gestures
    let coarse = ranEvery 4096L accepting gestures
    agree (received fine, received coarse)
    agree (fine.Received, coarse.Received)

[<Fact>]
/// <summary>
/// Both commands were given, none refused, and the take says where each landed.
/// </summary>
let ``the gestures land at beats eight and twenty-four`` () =
    let simulated = ranEvery 512L accepting gestures
    agree ([], simulated.Notices)
    agree ([], simulated.Waiting |> List.map _.At)
    agree ([ whole 8; whole 24 ], simulated.Session.Take |> Take.inOrder |> List.map _.Lands)

[<Fact>]
/// <summary>
/// A sink that refuses a stretch costs that stretch only: the refusal is noted, and the bar after it still goes.
/// </summary>
let ``a refused send is noted and the next bar still goes`` () =
    let refusing = { Send = fun handover -> if handover.Since = whole 8 then Error(SinkRefused "full") else Ok() }
    let simulated = ranEvery 512L refusing gestures
    agree ([ SendRefused(whole 8, SinkRefused "full") ], simulated.Notices)
    agree (closedForm 132 |> List.filter (fun event -> Beat.below event.Beat (whole 8) || Beat.atMost (whole 12) event.Beat), received simulated)
    agree (33, List.length simulated.Received + 1)

[<Fact>]
/// <summary>
/// A command that is refused is noted with the beat it was given at and what was wrong, and the session goes on: the play at beat 3 lands at 8, since the bar from 4 was already handed when beat 3 was heard.
/// </summary>
let ``a refused command is noted`` () =
    let script = [ { At = whole 2; Does = Stop kick }; { At = whole 3; Does = Play(bass, figure) } ]
    let simulated = ranEvery 512L accepting script
    agree ([ CommandRefused(whole 2, [ NothingPlaying kick ]) ], simulated.Notices)
    agree (Some(whole 8), simulated.Session.Take |> Take.entered bass)

[<Fact>]
/// <summary>
/// With a lead of three bars the bar after the gesture has already been handed, so the part lands later: at the first bar line not before what was handed.
/// </summary>
let ``a longer lead lands a command after what was handed`` () =
    let simulated =
        empty |> Simulation.start gestures |> Simulation.run { Lead = 288000L } accepting (heardEvery 512L (at120 128))

    agree (Some(whole 20), simulated.Session.Take |> Take.entered bass)

[<Fact>]
/// <summary>
/// A gesture is given when its beat has been heard and not before: a gesture at beat 1000 is still waiting at the end.
/// </summary>
let ``a gesture beyond the clock is still waiting`` () =
    let simulated = ranEvery 512L accepting [ { At = whole 1000; Does = Play(bass, figure) } ]
    agree (1, List.length simulated.Waiting)
    agree ([], received simulated)

/// <summary>
/// The phrase of a list of notes at beats, lowered by hand against Fonia: a note of the pluck sound a beat long at each beat, at 120 beats a minute.
/// </summary>
/// <param name="notes">The note and its beat as a whole number.</param>
/// <returns>The phrase.</returns>
let handPhrase notes =
    notes
    |> List.map (fun (note, beat) -> float beat * 1.0<beat>, Phrase.note Sounds.pluck note 1.0<beat>)
    |> Phrase.at
    |> Phrase.tempo 120.0<bpm>

/// <summary>
/// The phrase of the events that the sink received before a beat, lowered the way the offline lowering does it.
/// </summary>
/// <param name="until">The beat from which events are left out.</param>
/// <param name="simulated">The simulated session.</param>
/// <returns>The phrase.</returns>
let receivedPhrase until simulated =
    received simulated
    |> List.filter (fun event -> Beat.below event.Beat (whole until))
    |> List.map (fun event ->
        let at = Time.toFloat event.Beat |> good
        let length = Time.toFloat event.Length |> good

        match event.Strike with
        | Sounded(sound, note) -> at * 1.0<beat>, Phrase.note sound note (length * 1.0<beat>)
        | Accented(sound, note) -> at * 1.0<beat>, Phrase.note (Strength.strong sound) note (length * 1.0<beat>)
        | Struck(sound, Normal) -> at * 1.0<beat>, Phrase.hit sound C1
        | Struck(sound, Soft) -> at * 1.0<beat>, Phrase.hit (Strength.soft sound) C1
        | Beaten _
        | Performed _ -> failwith "the figures are played on sounds only")
    |> Phrase.at
    |> Phrase.tempo 120.0<bpm>

/// <summary>
/// The samples of a phrase rendered through Fonia, with two seconds of tail.
/// </summary>
/// <param name="phrase">The phrase.</param>
/// <returns>The samples.</returns>
let rendered phrase =
    Oracle.rendered 2.0<s> phrase |> Result.defaultWith (fun fault -> failwith $"{fault}")

let handPiece =
    [ for beat in 8..23 -> List.item (beat % 4) [ A3; E4; C4; A4 ], beat ]
    @ [ for beat in 24..63 -> List.item (beat % 4) [ A4; A3; E4; C4 ], beat ]
    |> handPhrase

[<Fact>]
/// <summary>
/// The whole session, stepped over thirty-two bars, renders to the bits of one phrase written by hand for the same music: old until bar 7, new from it.
/// </summary>
let ``the session renders to the bits of the hand piece`` () =
    let simulated = ranEvery 512L accepting gestures
    agree (Ok(), Oracle.sameSamples (rendered handPiece) (rendered (receivedPhrase 64 simulated)) |> Result.mapError string)

[<Fact>]
/// <summary>
/// Stepped every 4096 samples the render is the same bits too.
/// </summary>
let ``a coarser clock renders to the same bits`` () =
    let simulated = ranEvery 4096L accepting gestures
    agree (Ok(), Oracle.sameSamples (rendered handPiece) (rendered (receivedPhrase 64 simulated)) |> Result.mapError string)

[<Fact>]
/// <summary>
/// The comparison is not vacuous: a session that never changed its part renders differently from the hand piece.
/// </summary>
let ``a session without the change renders differently`` () =
    let unchanged = ranEvery 512L accepting [ { At = rat 11 2; Does = Play(bass, figure) } ]
    agree (true, Oracle.sameSamples (rendered handPiece) (rendered (receivedPhrase 64 unchanged)) |> Result.isError)
