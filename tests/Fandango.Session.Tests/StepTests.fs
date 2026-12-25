module Fandango.Session.Tests.StepTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Pieces
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts

let private policy = { Lead = 48000L }

/// <summary>
/// A step of the future, which the test knows to be askable.
/// </summary>
/// <param name="heard">The samples heard.</param>
/// <param name="session">The session.</param>
/// <returns>The session after the step and the stretch handed, if any.</returns>
let private stepped heard session = Step.once policy heard session |> good

[<Theory>]
[<InlineData(0, 1, 4)>]
[<InlineData(4, 1, 8)>]
[<InlineData(7, 2, 4)>]
[<InlineData(31999, 1000, 32)>]
[<InlineData(8, 1, 12)>]
[<InlineData(1, 1000, 4)>]
/// <summary>
/// The bar line after a beat is the first one strictly after it: a beat on a bar line has the next bar line.
/// </summary>
let ``the next bar line is strictly after the beat`` (top, bottom, expected) = agree (whole expected, Step.nextBar (rat top bottom))

[<Fact>]
/// <summary>
/// At the start, with a lead of one second, the first bar is handed at once, as a stretch from 0 to 4 with no events in an empty session.
/// </summary>
let ``the first bar is handed at once even when nothing plays`` () =
    let moved, handed = stepped 0L empty
    agree (whole 4, moved.Handed)
    agree (Some { Since = whole 0; Until = whole 4; Events = [] }, handed)

[<Fact>]
/// <summary>
/// The second bar starts at sample 96000, so it is not handed at 0 with a lead of 48000 and is handed at 48000 and not before.
/// </summary>
let ``the next bar is handed when what was heard and the lead reach its start`` () =
    let first, _ = stepped 0L empty
    agree ((first, None), stepped 0L first)
    agree ((first, None), stepped 47999L first)
    let second, handed = stepped 48000L first
    agree (whole 8, second.Handed)
    agree (Some(whole 4, whole 8), handed |> Option.map (fun found -> found.Since, found.Until))

[<Fact>]
/// <summary>
/// The events of the stretch handed are the ones of the window, and the stretch says which beats it covers.
/// </summary>
let ``the stretch handed holds the events that start in it`` () =
    let playing, _ = empty |> given (whole 0) (Play(bass, figure))
    let _, handed = stepped 0L playing
    agree (Some 4, handed |> Option.map (fun found -> List.length found.Events))
    agree (Some(Window.sounding (whole 0) (whole 4) playing |> good), handed |> Option.map _.Events)

[<Fact>]
/// <summary>
/// When the position handed is in the middle of a bar, the next stretch runs to the next bar line.
/// </summary>
let ``a stretch from the middle of a bar runs to the bar line`` () =
    let playing, _ = empty |> given (whole 0) (Play(bass, figure))
    let middle = playing |> handedTo (whole 6)
    let moved, handed = stepped 96000L middle
    agree (whole 8, moved.Handed)
    agree (Some(whole 6, whole 8), handed |> Option.map (fun found -> found.Since, found.Until))

[<Fact>]
/// <summary>
/// A lead of nought hands a bar only when its first sample has been heard.
/// </summary>
let ``a lead of nought waits for the start of the bar`` () =
    let moved, _ = Step.once { Lead = 0L } 0L empty |> good
    agree (whole 4, moved.Handed)
    agree ((moved, None), Step.once { Lead = 0L } 95999L moved |> good)
    agree (whole 8, (Step.once { Lead = 0L } 96000L moved |> good |> fst).Handed)

[<Fact>]
/// <summary>
/// The start of the next bar is read from the clock of the session's paces: after a change to 132 at beat 8 the bar at beat 12 starts at sample 192000 plus 87272.7, which is 279273, and not at 288000 as at 120.
/// </summary>
let ``the start of the bar is read from the clock of the paces`` () =
    let session, _ = run [ rat 11 2, Retempo 132.0 ]
    let atTwelve = { session with Handed = whole 12 }
    agree ((atTwelve, None), Step.once { Lead = 0L } 279272L atTwelve |> good)
    agree (whole 16, (Step.once { Lead = 0L } 279273L atTwelve |> good |> fst).Handed)

[<Fact>]
/// <summary>
/// A command that arrives after a bar was handed lands after it: the retry that a lost race makes, on the session as the step left it.
/// </summary>
let ``a command applied after the step lands after what was handed`` () =
    let playing, _ = empty |> given (whole 0) (Play(bass, figure))
    let handed, _ = stepped 0L playing
    let eight, _ = stepped 48000L handed
    let after, reply = eight |> given (whole 1) (Play(bass, turned))
    agree (Landed [ bass, whole 8 ], reply)
    agree (Landed [ bass, whole 4 ], playing |> given (whole 1) (Play(bass, turned)) |> snd)
    agree (true, (match after.Take.Moments with moment :: _ -> Beat.atMost eight.Handed moment.Lands | [] -> false))

[<Fact>]
/// <summary>
/// The two orders of a step and a command, as two swaps of one cell in a fixed order, hand the same events: the first bar from the old part and the second from the new, and the command lands at beat 4 in both.
/// </summary>
let ``either order of a step and a command hands the same events`` () =
    let playing, _ = empty |> given (whole 0) (Play(bass, figure))
    let stepThenCommand, firstHanded = stepped 0L playing
    let commandLast, replyLast = stepThenCommand |> given (whole 1) (Play(bass, turned))
    let commandFirst, replyFirst = playing |> given (whole 1) (Play(bass, turned))
    let commandThenStep, secondHanded = stepped 0L commandFirst
    let _, nextOne = stepped 48000L commandLast
    let _, nextTwo = stepped 48000L commandThenStep
    agree (Landed [ bass, whole 4 ], replyLast)
    agree (Landed [ bass, whole 4 ], replyFirst)
    agree (firstHanded |> Option.map _.Events, secondHanded |> Option.map _.Events)
    agree (nextOne |> Option.map _.Events, nextTwo |> Option.map _.Events)
    agree (Some([ A4; A3; E4; C4 ] |> List.map (fun note -> Sounded(Sounds.pluck, note))), nextOne |> Option.map (fun found -> found.Events |> List.map _.Strike))

/// <summary>
/// A sounding event of a hit in a place, for the tests of the sink.
/// </summary>
/// <param name="place">The place.</param>
/// <returns>The event, at beat nought.</returns>
let private hitIn place =
    { Slot = place
      Strike = Struck(Sounds.tick, Normal)
      Beat = whole 0
      Length = whole 1
      Sample = 0L
      Gain = 0.0<dB>
      Steerings = []
      Manners = [] }

[<Fact>]
/// <summary>
/// The sink port is a record of one function that takes a stretch and says whether it was taken.
/// </summary>
let ``a sink is a record of one function`` () =
    let sink = { Send = fun handover -> if List.isEmpty handover.Events then Ok() else Error(SinkRefused "full") }
    agree (Ok(), sink.Send { Since = whole 0; Until = whole 4; Events = [] })
    agree (Error(SinkRefused "full"), sink.Send { Since = whole 0; Until = whole 4; Events = [ hitIn bass ] })
