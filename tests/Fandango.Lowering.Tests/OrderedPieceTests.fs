module Fandango.Lowering.Tests.OrderedPieceTests

open System.Numerics
open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Oracle
open Fandango.Pieces

let private pluck = Sounds.pluck

/// <summary>
/// A whole number as a fraction.
/// </summary>
/// <param name="value">The whole number.</param>
/// <returns>The fraction.</returns>
let private whole value = Rational.ofInteger (BigInteger(int64 value))

/// <summary>
/// A part lowered over the first beats of its time at a tempo, and rendered.
/// </summary>
/// <param name="beats">How many whole beats are asked for.</param>
/// <param name="bpm">The tempo.</param>
/// <param name="part">The part.</param>
/// <returns>The samples, or what went wrong.</returns>
let private lowered beats bpm part =
    match part, Span.make Rational.zero (whole beats) with
    | Part.Playable pattern, Ok window ->
        match Lower.span (Seed 0UL) window bpm pattern with
        | Ok phrase -> Oracle.rendered 2.0<s> phrase |> Result.mapError (fun fault -> $"{fault}")
        | Error faults -> Error $"{faults}"
    | Part.Faulty faults, _ -> Error $"{faults}"
    | _, Error fault -> Error $"{fault}"

/// <summary>
/// Asserts that lowered music and the same music written by hand render to the same bits.
/// </summary>
/// <param name="hand">The phrase written by hand.</param>
/// <param name="written">The samples of the Fandango music.</param>
let private sameAsHand hand written =
    match Oracle.rendered 2.0<s> hand, written with
    | Ok expected, Ok actual -> Assert.Equal(Ok(), Oracle.sameSamples expected actual |> Result.mapError (fun difference -> $"{difference}"))
    | _, Error reason -> failwith reason
    | Error fault, _ -> failwith $"{fault}"

/// <summary>
/// A section of one bar of notes.
/// </summary>
/// <param name="notes">The notes.</param>
/// <returns>The section.</returns>
let private barOf notes = [ notes |> Notes.on pluck ] |> Bars.together 1<bar>

[<Fact>]
/// <summary>
/// Bar A of two notes and bar B of one, ordered A A B A, equal the hand piece bit for bit.
/// </summary>
let ``bars ordered A A B A equal the hand piece bit for bit`` () =
    let part = [ barOf [ A3; E4 ]; barOf [ C4 ] ] |> Bars.inOrder |> Part.order [ 1<bar>; 1<bar>; 2<bar>; 1<bar> ]
    sameAsHand (Hand.orderedBars pluck) (lowered 16 120.0<bpm> part)

[<Fact>]
/// <summary>
/// The same bars in the order A B A A are another piece: the comparison is not vacuous.
/// </summary>
let ``another order is not the hand piece`` () =
    let part = [ barOf [ A3; E4 ]; barOf [ C4 ] ] |> Bars.inOrder |> Part.order [ 1<bar>; 2<bar>; 1<bar>; 1<bar> ]

    match Oracle.rendered 2.0<s> (Hand.orderedBars pluck), lowered 16 120.0<bpm> part with
    | Ok expected, Ok actual -> Assert.True(Result.isError (Oracle.sameSamples expected actual))
    | _ -> failwith "a render failed"

[<Fact>]
/// <summary>
/// A figure of bar A and bar B played on a sound, then ordered A A B A, equals the hand piece bit for bit.
/// </summary>
let ``a figure of two bars ordered A A B A equals the hand piece bit for bit`` () =
    let figure = Notes.inOrder [ Figure.ofNotes "Notes.on" [ A3; E4 ]; Figure.ofNotes "Notes.on" [ C4 ] ]
    let part = figure |> Notes.on pluck |> Part.order [ 1<bar>; 1<bar>; 2<bar>; 1<bar> ] |> fun ordered -> [ ordered ] |> Bars.together 4<bar>
    sameAsHand (Hand.orderedBars pluck) (lowered 16 120.0<bpm> part)

[<Fact>]
/// <summary>
/// A figure of three bars with a fill in the third, made by bar number, equals the hand piece bit for bit.
/// </summary>
let ``a figure by bar with a fill in the third bar equals the hand piece bit for bit`` () =
    let plain = Figure.ofNotes "Notes.on" [ A3; E4; C4; A4 ]
    let fill = Figure.ofNotes "Notes.on" [ G3; D4 ]
    let part = Notes.byBar 3<bar> (fun bar -> match bar with 3<bar> -> fill | _ -> plain) |> Notes.on pluck |> fun notes -> [ notes ] |> Bars.together 3<bar>
    sameAsHand (Hand.filledThirdBar pluck) (lowered 12 120.0<bpm> part)

[<Fact>]
/// <summary>
/// Four notes over three beats, asked over six beats at 90, equal the hand piece with its quarters written out.
/// </summary>
let ``four notes over three beats equal the hand piece bit for bit`` () =
    let part = [ A3; E4; C4; A4 ] |> Notes.over 3<beat> pluck
    sameAsHand (Hand.fourNotesOverThree pluck) (lowered 6 90.0<bpm> part)
