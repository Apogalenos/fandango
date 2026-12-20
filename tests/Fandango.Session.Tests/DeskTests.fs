module Fandango.Session.Tests.DeskTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts

[<Fact>]
/// <summary>
/// A part played into a place at beat 5.5 of a four-beat bar lands at beat 8, with silence kept as what it replaced.
/// </summary>
let ``a part played at beat five and a half lands at beat eight`` () =
    let session, reply = empty |> given (rat 11 2) (Play(bass, figure))
    agree ([ { From = whole 8; Holds = Plays figure } ], (held bass session).Plans)
    agree ([ Silent ], (held bass session).Past)
    agree (Landed [ bass, whole 8 ], reply)

[<Fact>]
/// <summary>
/// Played again before the bar, the pending entry is replaced and the first plan is kept for an undo.
/// </summary>
let ``a second play before the bar replaces the pending entry`` () =
    let session, _ = empty |> given (rat 11 2) (Play(bass, figure)) |> fst |> given (whole 6) (Play(bass, turned))
    agree ([ { From = whole 8; Holds = Plays turned } ], (held bass session).Plans)
    agree ([ Plays figure; Silent ], (held bass session).Past)

[<Fact>]
/// <summary>
/// A command given exactly on a bar line, when nothing has been handed past it, lands on it.
/// </summary>
let ``a play exactly on a bar line lands on it when nothing was handed past it`` () =
    let session, reply = empty |> handedTo (whole 8) |> given (whole 8) (Play(bass, figure))
    agree (Landed [ bass, whole 8 ], reply)
    agree ([ { From = whole 8; Holds = Plays figure } ], (held bass session).Plans)

[<Fact>]
/// <summary>
/// Nothing lands before the beat handed: a command given at 8 after beat 9 was handed lands at 12.
/// </summary>
let ``a play on a bar line after the next beats were handed lands a bar later`` () =
    let _, reply = empty |> handedTo (whole 9) |> given (whole 8) (Play(bass, figure))
    agree (Landed [ bass, whole 12 ], reply)

[<Fact>]
/// <summary>
/// At the very start a part lands at beat nought.
/// </summary>
let ``a play at nought lands at nought`` () =
    let session, reply = empty |> given (whole 0) (Play(bass, figure))
    agree (Landed [ bass, whole 0 ], reply)
    agree ([ { From = whole 0; Holds = Plays figure } ], (held bass session).Plans)

[<Fact>]
/// <summary>
/// A stop lands silence on the next bar, after the part that was playing.
/// </summary>
let ``a stop lands silence at the next bar`` () =
    let session, reply = empty |> given (whole 0) (Play(bass, figure)) |> fst |> given (rat 11 2) (Stop bass)
    agree (Landed [ bass, whole 8 ], reply)
    agree ([ { From = whole 0; Holds = Plays figure }; { From = whole 8; Holds = Silent } ], (held bass session).Plans)
    agree ([ Plays figure; Silent ], (held bass session).Past)

[<Fact>]
/// <summary>
/// Stopping a place that plays nothing is refused: there is nothing to stop.
/// </summary>
let ``a stop of a place that plays nothing is refused`` () =
    let session, reply = empty |> given (whole 1) (Stop bass)
    agree (Declined [ NothingPlaying bass ], reply)
    agree (empty, session)

[<Fact>]
/// <summary>
/// A stop given before a pending part lands sees that part and replaces it with silence.
/// </summary>
let ``a stop sees the part that is pending`` () =
    let session, _ = empty |> given (rat 11 2) (Play(bass, figure)) |> fst |> given (whole 6) (Stop bass)
    agree ([ { From = whole 8; Holds = Silent } ], (held bass session).Plans)

[<Fact>]
/// <summary>
/// A mute takes effect on the next beat, and a second mute lifts it: muting toggles.
/// </summary>
let ``muting twice gives muted then open`` () =
    let once, first = empty |> given (rat 11 2) (Mute hats)
    let twice, second = once |> given (rat 11 2) (Mute hats)
    agree (Muting(hats, Muted, whole 6), first)
    agree (Muting(hats, Open, whole 6), second)
    agree ([ { From = whole 6; Holds = Muted } ], (held hats once).Gates)
    agree ([ { From = whole 6; Holds = Open } ], (held hats twice).Gates)

[<Fact>]
/// <summary>
/// A mute given exactly on a beat lands on it, and one given after beat seven was handed lands at seven.
/// </summary>
let ``a mute lands on the next beat not before the beat handed`` () =
    agree (Muting(hats, Muted, whole 5), empty |> given (whole 5) (Mute hats) |> snd)
    agree (Muting(hats, Muted, whole 7), empty |> handedTo (whole 7) |> given (whole 3) (Mute hats) |> snd)

[<Fact>]
/// <summary>
/// A solo singles a place out from the next beat, and a second solo of it lifts that: soloing toggles.
/// </summary>
let ``soloing twice gives in the spot then out of it`` () =
    let once, first = empty |> given (rat 11 2) (Solo kick)
    let twice, second = once |> given (rat 11 2) (Solo kick)
    agree (Spotting(kick, InSpot, whole 6), first)
    agree (Spotting(kick, OutOfSpot, whole 6), second)
    agree ([ { From = whole 6; Holds = Set.singleton kick } ], once.Soloing)
    agree ([ { From = whole 6; Holds = Set.empty } ], twice.Soloing)

[<Fact>]
/// <summary>
/// Two places singled out are both in the set.
/// </summary>
let ``two places soloed at the same beat are both in the set`` () =
    let session, _ = empty |> given (whole 1) (Solo kick) |> fst |> given (whole 1) (Solo hats)
    agree ([ { From = whole 1; Holds = Set.ofList [ kick; hats ] } ], session.Soloing)

[<Fact>]
/// <summary>
/// A solo of a place that was never played singles it out and creates nothing else: the others will be silent and it is silent too.
/// </summary>
let ``a solo of a place that was never played is in the set and has no holdings`` () =
    let session, _ = empty |> given (whole 0) (Solo kick)
    agree (Set.singleton kick, Soloing.at (whole 0) session.Soloing)
    agree (true, Map.isEmpty session.Placements)

[<Fact>]
/// <summary>
/// A level of minus three decibels is stored from the next beat, as the orchestrator's ruling 3 has it.
/// </summary>
let ``a level is stored from the next beat`` () =
    let session, reply = empty |> given (rat 11 2) (Level(bass, -3.0<dB>))
    agree (Levelling(bass, -3.0<dB>, whole 6), reply)
    agree ([ { From = whole 6; Holds = -3.0<dB> } ], (held bass session).Gains)

[<Fact>]
/// <summary>
/// A level that is not a number, or is infinite, is refused and changes nothing.
/// </summary>
let ``a level that is not finite is refused`` () =
    let notANumber, first = empty |> given (whole 1) (Level(bass, nan * 1.0<dB>))
    let infinite, second = empty |> given (whole 1) (Level(bass, infinity * 1.0<dB>))
    agree (true, (match first with Declined [ LevelNotUsable _ ] -> true | _ -> false))
    agree (Declined [ LevelNotUsable infinity ], second)
    agree (empty, notANumber)
    agree (empty, infinite)

[<Fact>]
/// <summary>
/// A level or a mute for a place that was never played creates it, silent, with the level or the gate in it.
/// </summary>
let ``a level and a mute create a silent place`` () =
    let session, _ = empty |> given (whole 0) (Level(kick, -6.0<dB>)) |> fst |> given (whole 0) (Mute hats)
    agree ([], (held kick session).Plans)
    agree ([], (held kick session).Past)
    agree ([ { From = whole 0; Holds = -6.0<dB> } ], (held kick session).Gains)
    agree ([ { From = whole 0; Holds = Muted } ], (held hats session).Gates)
    agree ([ hats; kick ], session.Placements |> Map.toList |> List.map fst)

[<Fact>]
/// <summary>
/// A part with a fault is refused with the fault of the part, and the session is the one it was.
/// </summary>
let ``a faulty part is refused with its faults and changes nothing`` () =
    let session, reply = empty |> given (rat 11 2) (Play(bass, nothing))
    agree (Declined [ PartFaulty(bass, faultsOf nothing) ], reply)
    agree (empty, session)

[<Fact>]
/// <summary>
/// A refusal leaves what plays alone: a faulty part sent while another plays does not replace it.
/// </summary>
let ``a faulty part never replaces what plays`` () =
    let playing, _ = empty |> given (whole 0) (Play(bass, figure))
    let after, reply = playing |> given (whole 5) (Play(bass, nothing))
    agree (true, (match reply with Declined [ PartFaulty _ ] -> true | _ -> false))
    agree (playing, after)

[<Fact>]
/// <summary>
/// A position below nought is refused with the position, and the session is unchanged.
/// </summary>
let ``a negative position is refused and changes nothing`` () =
    let session, reply = empty |> given (whole -1) (Play(bass, figure))
    agree (Declined [ PositionBelowZero(whole -1) ], reply)
    agree (empty, session)

[<Fact>]
/// <summary>
/// A faulty part given at a negative position gives both faults together.
/// </summary>
let ``the faults of the part and of the position come back together`` () =
    let _, reply = empty |> given (whole -1) (Play(bass, nothing))
    agree (Declined [ PositionBelowZero(whole -1); PartFaulty(bass, faultsOf nothing) ], reply)

[<Fact>]
/// <summary>
/// Two sessions built by the same commands are equal, parts and all.
/// </summary>
let ``two sessions built by the same commands are equal`` () =
    let script =
        [ whole 0, Play(bass, figure)
          rat 11 2, Mute hats
          whole 6, Level(kick, -3.0<dB>)
          whole 7, Solo kick
          whole 9, Stop bass ]

    agree (run script, run script)

[<Fact>]
/// <summary>
/// The same commands in another order do not give an equal session when the order matters: a stop before a play is refused, so the take differs.
/// </summary>
let ``the order of commands matters`` () =
    let one = run [ whole 0, Play(bass, figure); whole 1, Stop bass ] |> fst
    let other = run [ whole 1, Stop bass; whole 0, Play(bass, figure) ] |> fst
    agree (false, one = other)

[<Fact>]
/// <summary>
/// Different places are kept apart: playing into two places gives two placements, in name order.
/// </summary>
let ``places are kept apart and in name order`` () =
    let session, _ = run [ whole 0, Play(kick, ticks); whole 0, Play(bass, figure); whole 0, Play(lead, turned) ]
    agree ([ bass; kick; lead ], session.Placements |> Map.toList |> List.map fst)

[<Fact>]
/// <summary>
/// A place cannot be made with an empty name.
/// </summary>
let ``a place with an empty name is refused`` () =
    agree (Error SlotNameEmpty, Slot.named "")
    agree (Error SlotNameEmpty, Slot.named "   ")
    agree (true, (match Slot.named " bass " with Ok(Slot.Named name) -> name = "bass" | Error _ -> false))
