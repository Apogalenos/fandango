module Fandango.Written.Tests.OverTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Written.Tests.Fixtures

/// <summary>
/// A figure of notes sharing one bar, made by the internal maker the text reader will use.
/// </summary>
/// <param name="notes">The notes.</param>
/// <returns>The figure.</returns>
let private barOf notes = Figure.ofNotes "Notes.on" notes

[<Fact>]
/// <summary>
/// Three notes over three beats sound on each beat, and the cycle is three beats long.
/// </summary>
let ``three notes over three beats sound at nought, one and two and again at three`` () =
    let beats = [ A3; C4; E4 ] |> Notes.over 3<beat> pluck |> beatsOf 0 6
    agree ([ 0..5 ] |> List.map whole, beats)

[<Fact>]
/// <summary>
/// Four notes over three beats take three quarters of a beat each.
/// </summary>
let ``four notes over three beats take three quarters of a beat each`` () =
    let part = fourNotes |> Notes.over 3<beat> pluck
    agree ([ whole 0; rat 3 4; rat 3 2; rat 9 4; whole 3; rat 15 4 ], beatsOf 0 4 part)
    let spans = eventsOf 0 3 part |> List.map _.Whole
    agree (4, spans |> List.distinct |> List.length)

[<Fact>]
/// <summary>
/// Over four beats is a bar: the same part as notes on.
/// </summary>
let ``notes over four beats are the part of notes on`` () =
    agree (fourNotes |> Notes.on pluck, fourNotes |> Notes.over 4<beat> pluck)

[<Fact>]
/// <summary>
/// A figure of two bars stretched over six beats is squeezed by three quarters.
/// </summary>
let ``a figure of two bars over six beats is squeezed to three quarters`` () =
    let part = Notes.inOrder [ barOf [ A3; E4 ]; barOf [ C4 ] ] |> Notes.over 6<beat> pluck
    agree ([ A3, whole 0; E4, rat 3 2; C4, whole 3; A3, whole 6 ], onsetsOf 0 7 part |> List.map (fun (strike, beat) -> (match strike with Sounded(_, note) -> note | Struck _ | Performed _ | Beaten _ | Accented _ -> failwith "a hit"), beat))

[<Fact>]
/// <summary>
/// A five-beat cycle against a four-beat one meets again at beat twenty.
/// </summary>
let ``a cycle of five beats and one of four start together at nought and at twenty`` () =
    let five = [ G1; A1; C2; E2; D2 ] |> Notes.over 5<beat> pluck
    let four = fourNotes |> Notes.on pluck
    let starts = Parts.together [ five; four ] |> onsetsOf 0 40
    let fives = starts |> List.filter (fun (strike, _) -> strike = Sounded(pluck, G1)) |> List.map snd
    let fours = starts |> List.filter (fun (strike, _) -> strike = Sounded(pluck, A3)) |> List.map snd
    agree ([ whole 0; whole 20 ], fives |> List.filter (fun beat -> List.contains beat fours))

[<Fact>]
/// <summary>
/// Over no beats is a fault with the number, and so is a negative number.
/// </summary>
let ``over nought beats is a fault`` () =
    agree ([ BeatsBelowOne("Notes.over", 0) ], faultsOf ([ A3 ] |> Notes.over 0<beat> pluck))
    agree ([ BeatsBelowOne("Notes.over", -3) ], faultsOf ([ A3 ] |> Notes.over -3<beat> pluck))

[<Fact>]
/// <summary>
/// No notes over some beats is the fault of notes over, and a bad number of beats is reported with it.
/// </summary>
let ``no notes over nought beats gives both faults`` () =
    agree ([ NoNotes "Notes.over" ], faultsOf ([] |> Notes.over 3<beat> pluck))
    agree ([ BeatsBelowOne("Notes.over", 0); NoNotes "Notes.over" ], faultsOf ([] |> Notes.over 0<beat> pluck))

[<Fact>]
/// <summary>
/// A figure with a fault keeps it when it is spread over beats.
/// </summary>
let ``a faulty figure over some beats keeps its fault`` () =
    agree ([ NoNotes "Notes.on" ], faultsOf (barOf [] |> Notes.over 3<beat> pluck))

[<Fact>]
/// <summary>
/// A list of notes and the figure of those notes make the same part over the same beats.
/// </summary>
let ``a list and its figure are the same part over three beats`` () =
    agree ([ A3; C4 ] |> Notes.over 3<beat> pluck, barOf [ A3; C4 ] |> Notes.over 3<beat> pluck)
