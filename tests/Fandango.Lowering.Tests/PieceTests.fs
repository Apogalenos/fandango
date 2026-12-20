module Fandango.Lowering.Tests.PieceTests

open System.Numerics
open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Oracle
open Fandango.Pieces

let private pluck = Sounds.pluck

let private tick = Sounds.tick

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

[<Fact>]
/// <summary>
/// Four notes over two bars at 120 render to the bits of the same notes written by hand.
/// </summary>
let ``four notes over two bars equal the hand piece bit for bit`` () =
    let part = [ A3; E4; C4; A4 ] |> Notes.on pluck |> fun notes -> [ notes ] |> Bars.together 2<bar>
    sameAsHand (Hand.fourNotes pluck) (lowered 8 120.0<bpm> part)

[<Fact>]
/// <summary>
/// Three notes sharing a bar, over two bars at 100, equal the hand piece with its thirds written as fractions.
/// </summary>
let ``three notes over two bars equal the hand piece bit for bit`` () =
    let part = [ C4; E4; G4 ] |> Notes.on pluck |> fun notes -> [ notes ] |> Bars.together 2<bar>
    sameAsHand (Hand.threeNotes pluck) (lowered 8 100.0<bpm> part)

[<Fact>]
/// <summary>
/// Five hits in sixteen steps turned by two steps, over one bar at 124, equal the hand piece.
/// </summary>
let ``turned hits equal the hand piece bit for bit`` () =
    let part = tick |> Hits.evenly 5<hit> 16<step> |> Part.turn 2<step> |> fun hits -> [ hits ] |> Bars.together 1<bar>
    sameAsHand (Hand.turnedHits tick) (lowered 4 124.0<bpm> part)

[<Fact>]
/// <summary>
/// A chord from the second bar together with three hits to eight steps, over three bars, equals the hand piece.
/// </summary>
let ``a chord from the second bar with hits equals the hand piece bit for bit`` () =
    let chord = [ A3; C4; E4 ] |> Chord.on pluck |> Part.from 2<bar>
    let hits = tick |> Hits.evenly 3<hit> 8<step>
    let part = [ chord; hits ] |> Bars.together 3<bar>
    sameAsHand (Hand.chordAndHits pluck tick) (lowered 12 120.0<bpm> part)

[<Fact>]
/// <summary>
/// Notes shifted half a beat, the last cut by the end of the section, equal the hand piece.
/// </summary>
let ``shifted notes cut by the section equal the hand piece bit for bit`` () =
    let part = [ A3; E4; C4; A4 ] |> Notes.on pluck |> Part.shift 0.5<beat> |> fun notes -> [ notes ] |> Bars.together 2<bar>
    sameAsHand (Hand.shiftedNotes pluck) (lowered 8 120.0<bpm> part)

[<Fact>]
/// <summary>
/// A note still sounding where the question ends is cut there.
/// </summary>
let ``a note is cut at the end of what was asked`` () =
    let part = [ A3; E4; C4; A4 ] |> Notes.on pluck
    match part, Span.make Rational.zero (Rational.divide (whole 5) (whole 2) |> Option.defaultValue Rational.zero) with
    | Part.Playable pattern, Ok window ->
        match Lower.span (Seed 0UL) window 120.0<bpm> pattern with
        | Ok phrase -> sameAsHand (Hand.cutNotes pluck) (Oracle.rendered 2.0<s> phrase |> Result.mapError (fun fault -> $"{fault}"))
        | Error faults -> failwith $"{faults}"
    | _ -> failwith "the part or the window was refused"

[<Fact>]
/// <summary>
/// A different piece does not equal the hand piece: the comparison is not vacuous.
/// </summary>
let ``another piece is not equal to the hand piece`` () =
    let part = [ A3; E4; C4; A3 ] |> Notes.on pluck |> fun notes -> [ notes ] |> Bars.together 2<bar>

    match Oracle.rendered 2.0<s> (Hand.fourNotes pluck), lowered 8 120.0<bpm> part with
    | Ok expected, Ok actual -> Assert.True(Result.isError (Oracle.sameSamples expected actual))
    | _ -> failwith "a render failed"
