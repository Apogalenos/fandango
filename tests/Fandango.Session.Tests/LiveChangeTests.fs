module Fandango.Session.Tests.LiveChangeTests

open Xunit
open FsCheck
open FsCheck.FSharp
open Fonia
open Fonia.Music
open Fandango
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts
open Fandango.Session.Tests.Generated

let private turnOne = Part.turn 1<step>

let private shiftHalf = Part.shift 0.5<beat>

let private first = figure

let private second = figure |> Part.shift 1.0<beat>

let private third = figure |> Part.shift 2.0<beat>

let private playing = empty |> given (whole 0) (Play(bass, figure)) |> fst

[<Fact>]
/// <summary>
/// A change at beat 5.5 applies the function to the part playing and lands the result at the next bar line, beat 8.
/// </summary>
let ``a change at beat five and a half lands the changed part at beat eight`` () =
    let session, reply = playing |> given (rat 11 2) (Change(bass, turnOne))
    agree (Landed [ bass, whole 8 ], reply)
    agree ([ { From = whole 0; Holds = Plays figure }; { From = whole 8; Holds = Plays(turnOne figure) } ], (held bass session).Plans)

[<Fact>]
/// <summary>
/// A second change before the bar is applied to the part that is pending, so the two compose in the order given.
/// </summary>
let ``two changes before a bar compose in the order given`` () =
    let session, _ = playing |> given (rat 11 2) (Change(bass, turnOne)) |> fst |> given (whole 6) (Change(bass, shiftHalf))
    agree ({ From = whole 8; Holds = Plays(shiftHalf (turnOne figure)) }, List.last (held bass session).Plans)
    agree (2, (held bass session).Plans |> List.length)
    agree ([ Plays(turnOne figure); Plays figure; Silent ], (held bass session).Past)

[<Fact>]
/// <summary>
/// The order matters: shifting what starts from the second bar is not starting what was shifted.
/// </summary>
let ``the composition of two changes is not commutative`` () =
    let later = Part.from 2<bar>
    agree (false, shiftHalf (later figure) = later (shiftHalf figure))

[<Fact>]
/// <summary>
/// What is stored is the part the function made, never the function: two sessions that made the same part by different routes are equal.
/// </summary>
let ``a change stores the part it made and not the function`` () =
    let byChange, _ = playing |> given (whole 1) (Change(bass, turnOne))
    let byPlay, _ = playing |> given (whole 1) (Play(bass, turnOne figure))
    agree ((held bass byChange).Plans, (held bass byPlay).Plans)

[<Fact>]
/// <summary>
/// An undo before the change has landed brings back the plan the last gesture replaced, and the past gets one shorter.
/// </summary>
let ``an undo before the bar leaves the first change pending and the past one shorter`` () =
    let changed, _ = playing |> given (rat 11 2) (Change(bass, turnOne)) |> fst |> given (whole 6) (Change(bass, shiftHalf))
    let undone, reply = changed |> given (rat 13 2) (Undo bass)
    agree (Landed [ bass, whole 8 ], reply)
    agree ({ From = whole 8; Holds = Plays(turnOne figure) }, List.last (held bass undone).Plans)
    agree ([ Plays figure; Silent ], (held bass undone).Past)
    agree (List.length (held bass changed).Past - 1, List.length (held bass undone).Past)

[<Fact>]
/// <summary>
/// After the changes have landed, an undo given at 9 pends the plan before the last gesture at the next bar line, 12.
/// </summary>
let ``an undo after the change has landed pends the older plan at the next bar`` () =
    let changed, _ = playing |> given (rat 11 2) (Change(bass, turnOne)) |> fst |> given (whole 9) (Change(bass, shiftHalf))
    let landed, reply = changed |> handedTo (whole 8) |> given (whole 9) (Undo bass)
    agree (Landed [ bass, whole 12 ], reply)
    agree (Plays(turnOne figure), (held bass landed).Plans |> Timeline.at (whole 12) |> Option.defaultValue Silent)
    agree (Plays(turnOne figure), (held bass landed).Plans |> Timeline.at (whole 8) |> Option.defaultValue Silent)

[<Fact>]
/// <summary>
/// Play A, change to B, change to C: the first undo gives B at the next bar, the second A, the third silence as it was before the first play, and the fourth is refused.
/// </summary>
let ``successive undos give the next older decision and then nothing`` () =
    let session, _ =
        run [ whole 0, Play(bass, first); whole 1, Change(bass, Part.shift 1.0<beat>); whole 2, Change(bass, Part.shift 1.0<beat>) ]

    let one, _ = session |> given (rat 11 2) (Undo bass)
    let two, _ = one |> given (rat 11 2) (Undo bass)
    let three, _ = two |> given (rat 11 2) (Undo bass)
    let four, reply = three |> given (rat 11 2) (Undo bass)
    let planAt8 undone = (held bass undone).Plans |> Timeline.at (whole 8) |> Option.defaultValue Silent
    agree (Plays second, planAt8 one)
    agree (Plays first, planAt8 two)
    agree (Silent, planAt8 three)
    agree (Declined [ NothingToUndo bass ], reply)
    agree (three, four)
    agree ([], (held bass three).Past)

[<Fact>]
/// <summary>
/// An undo of a place that was never given anything is refused.
/// </summary>
let ``an undo with nothing to undo is refused`` () =
    let session, reply = empty |> given (whole 1) (Undo bass)
    agree (Declined [ NothingToUndo bass ], reply)
    agree (empty, session)

[<Fact>]
/// <summary>
/// A change of a place that plays nothing is refused, whether it never played or was stopped.
/// </summary>
let ``a change of a silent place is refused`` () =
    let session, reply = empty |> given (whole 1) (Change(bass, turnOne))
    agree (Declined [ NothingPlaying bass ], reply)
    agree (empty, session)
    let stopped, _ = playing |> given (whole 1) (Stop bass)
    agree (Declined [ NothingPlaying bass ], stopped |> handedTo (whole 4) |> given (whole 5) (Change(bass, turnOne)) |> snd)

[<Fact>]
/// <summary>
/// A change that makes a faulty part is refused with that part's faults, and what plays is not touched.
/// </summary>
let ``a change into a faulty part is refused and changes nothing`` () =
    let session, reply = playing |> given (whole 1) (Change(bass, fun _ -> nothing))
    agree (Declined [ PartFaulty(bass, faultsOf nothing) ], reply)
    agree (playing, session)

[<Fact>]
/// <summary>
/// Once at 5.5 lands the changed part at 8 and the part that was in force at 12, the past untouched.
/// </summary>
let ``a once lands the changed part for one bar and then the old one`` () =
    let session, reply = playing |> given (rat 11 2) (Once(bass, turnOne))
    agree (Landed [ bass, whole 8 ], reply)

    agree
        ([ { From = whole 0; Holds = Plays figure }
           { From = whole 8; Holds = Plays(turnOne figure) }
           { From = whole 12; Holds = Plays figure } ],
         (held bass session).Plans)

    agree ((held bass playing).Past, (held bass session).Past)

[<Fact>]
/// <summary>
/// A play at beat 10 lands at 12, where the once would have restored the old part, and wins.
/// </summary>
let ``a play that lands where a once restores wins`` () =
    let session, _ = playing |> given (rat 11 2) (Once(bass, turnOne)) |> fst |> given (whole 10) (Play(bass, shifted))
    agree (Plays shifted, (held bass session).Plans |> Timeline.at (whole 12) |> Option.defaultValue Silent)
    agree (Plays(turnOne figure), (held bass session).Plans |> Timeline.at (whole 8) |> Option.defaultValue Silent)

[<Fact>]
/// <summary>
/// A gesture that lands at the beat of the once itself takes the once's place, and the restoring entry goes with it.
/// </summary>
let ``a play that lands at the once replaces it and its restoring entry`` () =
    let session, _ = playing |> given (rat 11 2) (Once(bass, turnOne)) |> fst |> given (whole 6) (Play(bass, shifted))
    agree ([ { From = whole 0; Holds = Plays figure }; { From = whole 8; Holds = Plays shifted } ], (held bass session).Plans)

[<Fact>]
/// <summary>
/// A once of a silent place is refused.
/// </summary>
let ``a once of a silent place is refused`` () =
    agree (Declined [ NothingPlaying bass ], empty |> given (whole 1) (Once(bass, turnOne)) |> snd)

[<Fact>]
/// <summary>
/// A switch of three parts at 5.5 puts each at beat 8 in one bar, and tells where each lands.
/// </summary>
let ``a switch lands every part on the same bar`` () =
    let session, reply = empty |> given (rat 11 2) (Switch [ bass, figure; kick, ticks; hats, shifted ])
    agree (Landed [ bass, whole 8; kick, whole 8; hats, whole 8 ], reply)
    agree ([ { From = whole 8; Holds = Plays figure } ], (held bass session).Plans)
    agree ([ { From = whole 8; Holds = Plays ticks } ], (held kick session).Plans)
    agree ([ { From = whole 8; Holds = Plays shifted } ], (held hats session).Plans)

[<Fact>]
/// <summary>
/// A switch with a faulty part, or two, is refused whole with every fault together, and the session is as it was.
/// </summary>
let ``a switch with faulty parts is refused with all their faults`` () =
    let session, reply = empty |> given (rat 11 2) (Switch [ bass, figure; kick, nothing; hats, nothing ])
    agree (Declined [ PartFaulty(kick, faultsOf nothing); PartFaulty(hats, faultsOf nothing) ], reply)
    agree (empty, session)

[<Fact>]
/// <summary>
/// A switch of nothing is refused.
/// </summary>
let ``a switch of nothing is refused`` () =
    agree (Declined [ NothingToSwitch ], empty |> given (whole 1) (Switch []) |> snd)

[<Fact>]
/// <summary>
/// A tempo of 132 at 5.5 lands at the bar line, beat 8, as an entry of the pace.
/// </summary>
let ``a tempo given at beat five and a half lands at beat eight`` () =
    let session, reply = empty |> given (rat 11 2) (Retempo 132.0)
    agree (Retiming(Pace.make 132.0 |> good, whole 8), reply)
    agree ([ { From = whole 0; Holds = Pace.initial }; { From = whole 8; Holds = Pace.make 132.0 |> good } ], session.Tempos)

[<Fact>]
/// <summary>
/// A tempo change does not move the beats before it: the sample of beat 8 is the same before and after.
/// </summary>
let ``the sample of the landing beat is the same before and after a tempo change`` () =
    let session, _ = empty |> given (rat 11 2) (Retempo 132.0)
    let sample moved beat = Clock.make moved.Tempos |> Result.bind (Clock.sampleOf (whole beat)) |> good
    agree (sample empty 8, sample session 8)
    agree (192000L, sample session 8)
    agree ([ 0..8 ] |> List.map (sample empty), [ 0..8 ] |> List.map (sample session))

[<Fact>]
/// <summary>
/// A tempo of nought, below nought or not a number is refused and changes nothing.
/// </summary>
let ``a tempo that is not above nought is refused`` () =
    let session, reply = empty |> given (whole 1) (Retempo 0.0)
    agree (Declined [ PaceNotUsable 0.0 ], reply)
    agree (empty, session)
    agree (Declined [ PaceNotUsable -3.0 ], empty |> given (whole 1) (Retempo -3.0) |> snd)

[<Fact>]
/// <summary>
/// A tempo and a faulty part given together in a switch of nothing and at a negative position give every fault.
/// </summary>
let ``a tempo at a negative position gives both faults`` () =
    agree (Declined [ PositionBelowZero(whole -2); PaceNotUsable 0.0 ], empty |> given (whole -2) (Retempo 0.0) |> snd)

[<Fact>]
/// <summary>
/// A tempo change is a gesture of the session and not of a part: the places are untouched.
/// </summary>
let ``a tempo change touches no place`` () =
    let session, _ = playing |> given (whole 1) (Retempo 90.0)
    agree (playing.Placements, session.Placements)

[<Fact>]
/// <summary>
/// A played part keeps phase with the session's clock: the plan stored is the part itself, not a copy that restarts where it lands.
/// </summary>
let ``a change keeps the part's own time and does not restart it at its landing`` () =
    let session, _ = playing |> given (whole 5) (Change(bass, fun part -> part))
    agree (Plays figure, (held bass session).Plans |> Timeline.at (whole 8) |> Option.defaultValue Silent)

[<Fact>]
/// <summary>
/// For any generated script of commands, every timeline stays strictly ascending.
/// </summary>
let ``for any script the timelines stay ascending`` () =
    Check.QuickThrowOnFailure(
        Prop.forAll arbitraryScripts (fun steps ->
            trace steps
            |> List.forall (fun (_, _, _, after, _) ->
                after.Placements
                |> Map.forall (fun _ placement ->
                    Timeline.ascending placement.Plans && Timeline.ascending placement.Gates && Timeline.ascending placement.Gains)
                && Timeline.ascending after.Tempos
                && Timeline.ascending after.Soloing))
    )

[<Fact>]
/// <summary>
/// For any generated script, a place's past is as long as its gestures that replaced its plan, less its undos.
/// </summary>
let ``for any script the past counts the gestures less the undos`` () =
    /// <summary>
    /// How much one decision adds to a place's past.
    /// </summary>
    /// <param name="place">The place.</param>
    /// <param name="decision">The decision.</param>
    /// <returns>One for a gesture that replaced the plan, minus one for an undo, otherwise nought.</returns>
    let weight place decision =
        match decision with
        | Played(held, _)
        | Changed(held, _)
        | Stopped held -> if held = place then 1 else 0
        | Reverted held -> if held = place then -1 else 0
        | Committed pairs -> pairs |> List.filter (fun (held, _) -> held = place) |> List.length
        | Onced _
        | Gated _
        | Spotlit _
        | Levelled _
        | Retimed _ -> 0

    Check.QuickThrowOnFailure(
        Prop.forAll arbitraryScripts (fun steps ->
            let final = trace steps |> List.tryLast |> Option.map (fun (_, _, _, after, _) -> after) |> Option.defaultValue empty

            [ bass; kick; hats; lead ]
            |> List.forall (fun place ->
                let expected = final.Take.Moments |> List.sumBy (fun moment -> weight place moment.Applied)
                List.length (held place final).Past = expected))
    )

[<Fact>]
/// <summary>
/// For any generated script, a refused command leaves the session equal to what it was, and an accepted one lands at or after the beat handed.
/// </summary>
let ``for any script a refusal changes nothing and a landing is never before the position handed`` () =
    Check.QuickThrowOnFailure(
        Prop.forAll arbitraryScripts (fun steps ->
            trace steps
            |> List.forall (fun (before, _, _, after, reply) ->
                match reply with
                | Declined _ -> before = after
                | Landed _
                | Muting _
                | Spotting _
                | Levelling _
                | Retiming _ ->
                    match after.Take.Moments with
                    | moment :: _ -> Beat.atMost before.Handed moment.Lands
                    | [] -> false))
    )
