module Fandango.Session.Tests.WindowTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Pieces
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts

let private twoBeat = [ A3; E4 ] |> Notes.on Sounds.pluck |> Part.shift 1.0<beat>

/// <summary>
/// A sounding event of the test, built by hand.
/// </summary>
/// <param name="place">The place that plays it.</param>
/// <param name="strike">What is struck.</param>
/// <param name="beat">The beat as a whole number.</param>
/// <param name="length">The length in whole beats.</param>
/// <param name="sample">The sample.</param>
/// <param name="gain">The level in decibels.</param>
/// <returns>The event.</returns>
let private event place strike beat length sample gain =
    { Slot = place
      Strike = strike
      Beat = whole beat
      Length = whole length
      Sample = sample
      Gain = gain * 1.0<dB>
      Steerings = []
      Manners = [] }

/// <summary>
/// The events of a window of whole beats, which the test knows to be askable.
/// </summary>
/// <param name="from">The first beat.</param>
/// <param name="upTo">The beat the window ends at.</param>
/// <param name="session">The session.</param>
/// <returns>The events.</returns>
let private asked from upTo session =
    Window.sounding (whole from) (whole upTo) session |> good

/// <summary>
/// The strike of a note of the figure.
/// </summary>
/// <param name="note">The note.</param>
/// <returns>The strike on the plain sound.</returns>
let private pluck note = Sounded(Sounds.pluck, note)

/// <summary>
/// The strikes and beats of the onsets of a part over a window, from the kernel's own answer.
/// </summary>
/// <param name="part">The part.</param>
/// <param name="from">The first beat.</param>
/// <param name="upTo">The beat the window ends at.</param>
/// <returns>The strike and the beat of each onset.</returns>
let private closedForm part from upTo =
    match part with
    | Part.Playable pattern ->
        Pattern.query seed (Span.make (whole from) (whole upTo) |> good) pattern
        |> List.choose (fun found ->
            match found with
            | Pattern.Onset ->
                let (Span.Bounds(beat, _)) = found.Whole
                Some(found.Value, beat)
            | _ -> None)
    | Part.Faulty _ -> failwith "a part meant to be playable has faults"

/// <summary>
/// The strikes and beats of sounding events.
/// </summary>
/// <param name="events">The events.</param>
/// <returns>The strike and the beat of each.</returns>
let private strikesAndBeats events = events |> List.map (fun found -> found.Strike, found.Beat)

[<Fact>]
/// <summary>
/// A part in a place from the start gives its four notes of the first bar at beats 0 to 3 and samples 0, 24000, 48000 and 72000 at 120 beats a minute.
/// </summary>
let ``a part playing from the start gives its four notes with their samples`` () =
    let session, _ = empty |> given (whole 0) (Play(bass, figure))

    agree
        ([ event bass (pluck A3) 0 1 0L 0.0
           event bass (pluck E4) 1 1 24000L 0.0
           event bass (pluck C4) 2 1 48000L 0.0
           event bass (pluck A4) 3 1 72000L 0.0 ],
         asked 0 4 session)

[<Fact>]
/// <summary>
/// A part played at 5.5 after beat 8 was handed lands at 8, and the window from 8 to 12 holds only the new part's notes.
/// </summary>
let ``after a bar was handed a new part's notes come from the bar it lands on`` () =
    let playing, _ = empty |> given (whole 0) (Play(bass, figure))
    let handed, first = playing |> Window.ahead (whole 8) |> good
    let changed, _ = handed |> given (rat 11 2) (Play(bass, turned))
    let _, second = changed |> Window.ahead (whole 12) |> good
    agree (8, List.length first)
    agree ([ A3; E4; C4; A4; A3; E4; C4; A4 ] |> List.map pluck, first |> List.map _.Strike)
    agree ([ A4; A3; E4; C4 ] |> List.map pluck, second |> List.map _.Strike)
    agree ([ 8; 9; 10; 11 ] |> List.map whole, second |> List.map _.Beat)

[<Fact>]
/// <summary>
/// With the change given before anything was handed, beats 4 to 8 are the old part's and 8 to 12 the new, and nothing of the old part sounds at 8 or later.
/// </summary>
let ``the old part sounds up to the landing and the new part from it`` () =
    let session, _ = empty |> given (whole 0) (Play(bass, figure)) |> fst |> given (rat 11 2) (Play(bass, turned))
    let events = asked 4 12 session
    agree ([ A3; E4; C4; A4; A4; A3; E4; C4 ] |> List.map pluck, events |> List.map _.Strike)
    agree ([ 4..11 ] |> List.map whole, events |> List.map _.Beat)

[<Fact>]
/// <summary>
/// A note whose whole is beats 3 to 5 lasts two beats when the plan does not change and one when it changes at 4.
/// </summary>
let ``a note is cut at the beat where the plan changes`` () =
    let steady, _ = empty |> given (whole 0) (Play(bass, twoBeat))
    let cut, _ = steady |> given (rat 7 2) (Play(bass, figure))
    let lengthOfThree session = asked 3 4 session |> List.map (fun found -> found.Beat, found.Length)
    agree ([ whole 3, whole 2 ], lengthOfThree steady)
    agree ([ whole 3, whole 1 ], lengthOfThree cut)

[<Fact>]
/// <summary>
/// A mute from beat 8 silences the onsets from 8 and cuts the note that runs across it.
/// </summary>
let ``a mute silences from its beat and cuts a note across it`` () =
    let session, _ = empty |> given (whole 0) (Play(bass, twoBeat)) |> fst |> given (rat 15 2) (Mute bass)
    agree ([ 1; 3; 5; 7 ] |> List.map whole, asked 0 16 session |> List.map _.Beat)
    agree ([ 2; 2; 2; 1 ] |> List.map whole, asked 0 16 session |> List.map _.Length)

[<Fact>]
/// <summary>
/// Muting and then unmuting lets the part through again from the unmute, in phase with the clock and not restarted.
/// </summary>
let ``a muted stretch is silent and the part comes back in phase`` () =
    let session, _ = run [ whole 0, Play(bass, figure); rat 7 2, Mute bass; rat 11 2, Mute bass ]
    agree ([ 0; 1; 2; 3; 4; 5; 6; 7; 8 ] |> List.map whole |> List.filter (fun beat -> Beat.below beat (whole 4) || Beat.atMost (whole 6) beat), asked 0 9 session |> List.map _.Beat)
    agree ([ C4; A4; A3 ] |> List.map pluck, asked 6 9 session |> List.map _.Strike)

[<Fact>]
/// <summary>
/// With the kick singled out from beat 4, the bass and the hats are silent from 4 and the kick goes on.
/// </summary>
let ``a solo silences the other places from its beat`` () =
    let session, _ =
        run [ whole 0, Play(bass, figure); whole 0, Play(kick, ticks); whole 0, Play(hats, shifted); rat 7 2, Solo kick ]

    let events = asked 0 8 session
    agree (true, events |> List.filter (fun found -> Beat.atMost (whole 4) found.Beat) |> List.forall (fun found -> found.Slot = kick))
    agree (3, events |> List.filter (fun found -> Beat.below found.Beat (whole 4)) |> List.map _.Slot |> List.distinct |> List.length)
    agree (4, events |> List.filter (fun found -> found.Slot = kick && Beat.atMost (whole 4) found.Beat) |> List.length)

[<Fact>]
/// <summary>
/// A note running across the beat at which another place is singled out is cut there.
/// </summary>
let ``a solo of another place cuts a note that runs across it`` () =
    let session, _ = run [ whole 0, Play(bass, twoBeat); whole 0, Play(kick, ticks); rat 11 2, Solo kick ]
    agree ([ whole 1 ], asked 5 8 session |> List.filter (fun found -> found.Slot = bass) |> List.map _.Length)

[<Fact>]
/// <summary>
/// A place singled out that was never played leaves every other place silent, and sounds nothing itself.
/// </summary>
let ``a solo of an empty place silences everything`` () =
    let session, _ = run [ whole 0, Play(bass, figure); whole 0, Solo lead ]
    agree ([], asked 0 8 session)

[<Fact>]
/// <summary>
/// A level of minus three decibels from beat 8 gives that gain to the onsets from 8 and none before.
/// </summary>
let ``a level gives its gain to the onsets from its beat only`` () =
    let session, _ = run [ whole 0, Play(bass, figure); rat 15 2, Level(bass, -3.0<dB>) ]
    let gains = asked 0 12 session |> List.map (fun found -> found.Beat, found.Gain)
    agree ([ 0..7 ] |> List.map (fun beat -> whole beat, 0.0<dB>), gains |> List.filter (fun (beat, _) -> Beat.below beat (whole 8)))
    agree ([ 8..11 ] |> List.map (fun beat -> whole beat, -3.0<dB>), gains |> List.filter (fun (beat, _) -> Beat.atMost (whole 8) beat))

[<Fact>]
/// <summary>
/// A stop cuts the note across the landing and silences everything after it.
/// </summary>
let ``a stop silences from the next bar and cuts a note across it`` () =
    let session, _ = run [ whole 0, Play(bass, twoBeat); rat 11 2, Stop bass ]
    agree ([ 1; 3; 5; 7 ] |> List.map whole, asked 0 16 session |> List.map _.Beat)
    agree (whole 1, asked 0 16 session |> List.last |> _.Length)

[<Fact>]
/// <summary>
/// A window of no length gives nothing, and so does one that ends before it starts.
/// </summary>
let ``an empty window gives no events`` () =
    let session, _ = empty |> given (whole 0) (Play(bass, figure))
    agree ([], asked 2 2 session)
    agree ([], asked 4 2 session)

[<Fact>]
/// <summary>
/// A window that ends exactly on the cycle's boundary has the four notes of the bar and not the fifth that starts on the boundary.
/// </summary>
let ``a window ending on a cycle boundary holds no onset on the boundary`` () =
    let session, _ = empty |> given (whole 0) (Play(bass, figure))
    agree (4, asked 0 4 session |> List.length)
    agree ([ whole 4 ], asked 4 5 session |> List.map _.Beat)

[<Fact>]
/// <summary>
/// A window inside one note, after it started and before the next, holds no onset: the note is not struck again.
/// </summary>
let ``a window inside one note holds no onset`` () =
    let session, _ = empty |> given (whole 0) (Play(bass, figure))
    agree ([], Window.sounding (rat 1 4) (rat 3 4) session |> good)

[<Fact>]
/// <summary>
/// A part that starts at the fourth bar is silent before beat 12, has its first four notes at 12 to 15, and goes on.
/// </summary>
let ``a part from the fourth bar starts at beat twelve`` () =
    let session, _ = empty |> given (whole 0) (Play(bass, figure |> Part.from 4<bar>))
    agree ([], asked 0 12 session)
    agree ([ 12; 13; 14; 15 ] |> List.map whole, asked 12 16 session |> List.map _.Beat)
    agree ([ A3; E4; C4; A4 ] |> List.map pluck, asked 12 16 session |> List.map _.Strike)

[<Fact>]
/// <summary>
/// A section of two bars sounds its two bars and then nothing: the first and the last bar of it, and the bar after.
/// </summary>
let ``a section of two bars sounds its first and last bar and nothing after`` () =
    let section = [ figure ] |> Bars.together 2<bar>
    let session, _ = empty |> given (whole 0) (Play(bass, section))
    agree (4, asked 0 4 session |> List.length)
    agree (4, asked 4 8 session |> List.length)
    agree ([], asked 8 12 session)

[<Fact>]
/// <summary>
/// A played part keeps phase with the session's clock: entering at beat 16, a slipping part sounds what the kernel says it sounds there, which is not what a restarted figure would.
/// </summary>
let ``a part that enters late is in phase with the clock and is not restarted`` () =
    let slipping = figure |> Part.slip 1<step> 4<bar>
    let session, _ = empty |> given (rat 31 2) (Play(bass, slipping))
    agree (closedForm slipping 16 20, strikesAndBeats (asked 16 20 session))
    agree (false, strikesAndBeats (asked 16 20 session) = closedForm figure 16 20)

[<Fact>]
/// <summary>
/// The events of every place come in order of beat, then of place name, whatever order the places were played in.
/// </summary>
let ``events come in order of beat then of place name`` () =
    let session, _ = run [ whole 0, Play(kick, ticks); whole 0, Play(lead, figure); whole 0, Play(bass, figure) ]
    let events = asked 0 2 session
    agree ([ whole 0, bass; whole 0, kick; whole 0, lead; whole 1, bass; whole 1, kick; whole 1, lead ], events |> List.map (fun found -> found.Beat, found.Slot))

[<Fact>]
/// <summary>
/// After a change to 132 at beat 8, an onset at beat 9 is at sample 213818 and one at beat 8 at 192000.
/// </summary>
let ``a tempo change gives later events their new samples`` () =
    let session, _ = run [ whole 0, Play(bass, figure); rat 15 2, Retempo 132.0 ]
    let samples = asked 7 10 session |> List.map (fun found -> found.Beat, found.Sample)
    agree ([ whole 7, 168000L; whole 8, 192000L; whole 9, 213818L ], samples)

[<Fact>]
/// <summary>
/// Asking the window ahead moves the position handed to its end.
/// </summary>
let ``ahead moves the position handed to the end of the window`` () =
    let session, _ = empty |> given (whole 0) (Play(bass, figure))
    let moved, events = session |> Window.ahead (whole 8) |> good
    agree (whole 8, moved.Handed)
    agree (8, List.length events)

[<Fact>]
/// <summary>
/// Asking ahead to a beat already handed gives nothing and moves nothing, never backwards.
/// </summary>
let ``ahead to a beat already handed gives nothing and does not move back`` () =
    let session, _ = empty |> given (whole 0) (Play(bass, figure)) |> fst |> Window.ahead (whole 8) |> good
    agree ((session, []), session |> Window.ahead (whole 8) |> good)
    agree ((session, []), session |> Window.ahead (whole 6) |> good)

[<Fact>]
/// <summary>
/// Two windows that touch give, together, what one window over both gives, with the position handed moved by each.
/// </summary>
let ``two windows ahead give what one window over both gives`` () =
    let session, _ = empty |> given (whole 0) (Play(bass, figure)) |> fst |> given (whole 1) (Play(kick, ticks))
    let one, firstEvents = session |> Window.ahead (whole 2) |> good
    let _, secondEvents = one |> Window.ahead (whole 8) |> good
    agree (asked 0 8 session, firstEvents @ secondEvents)

[<Fact>]
/// <summary>
/// A command given between two windows lands at or after the beat handed, so what was handed is not changed except that a note running across the landing is cut there.
/// </summary>
let ``a command between windows leaves what was handed alone`` () =
    let handed, before = empty |> given (whole 0) (Play(bass, twoBeat)) |> fst |> Window.ahead (whole 4) |> good
    let changed, reply = handed |> given (whole 1) (Play(bass, figure))
    agree (Landed [ bass, whole 4 ], reply)
    let after = asked 0 4 changed
    agree (before |> List.map (fun found -> { found with Length = whole 0 }), after |> List.map (fun found -> { found with Length = whole 0 }))
    agree (true, List.forall2 (fun was now -> Beat.atMost now.Length was.Length) before after)

[<Fact>]
/// <summary>
/// A place with a part that makes onsets only inside the stretch it is heard in never gives an event outside the window.
/// </summary>
let ``every event is inside the window asked`` () =
    let session, _ = run [ whole 0, Play(bass, twoBeat); whole 0, Play(kick, ticks); rat 11 2, Mute bass ]
    agree (true, asked 3 11 session |> List.forall (fun found -> Beat.atMost (whole 3) found.Beat && Beat.below found.Beat (whole 11)))

[<Fact>]
/// <summary>
/// The sample of an event is the clock's sample of its beat, whatever the pace.
/// </summary>
let ``the sample of every event is the clock's sample of its beat`` () =
    let session, _ = run [ whole 0, Play(bass, figure); rat 9 2, Retempo 93.0 ]
    let clock = Clock.make session.Tempos |> good
    agree (true, asked 0 20 session |> List.forall (fun found -> Clock.sampleOf found.Beat clock = Ok found.Sample))
