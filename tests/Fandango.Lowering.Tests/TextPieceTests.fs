module Fandango.Lowering.Tests.TextPieceTests

open System.Numerics
open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Oracle
open Fandango.Pieces

let private tick = Sounds.tick

let private pluck = Sounds.pluck

let private bass = Sounds.bass

/// <summary>
/// A part made a section of some bars, lowered over the beats of those bars at a tempo, and rendered.
/// </summary>
/// <param name="bars">The bars of the section.</param>
/// <param name="part">The part.</param>
/// <returns>The samples, or what went wrong.</returns>
let private rendered bars part =
    let section = [ part ] |> Bars.together bars

    match section, Span.make Rational.zero (Rational.ofInteger (BigInteger(4 * int bars))) with
    | Part.Playable pattern, Ok window ->
        match Lower.span (Seed 0UL) window 120.0<bpm> pattern with
        | Ok phrase -> Oracle.rendered 2.0<s> phrase |> Result.mapError (fun fault -> $"{fault}")
        | Error faults -> Error $"{faults}"
    | Part.Faulty faults, _ -> Error $"{faults}"
    | _, Error fault -> Error $"{fault}"

/// <summary>
/// Asserts that a part of text and the same music written by hand against Fonia render to the same bits.
/// </summary>
/// <param name="hand">The phrase written by hand.</param>
/// <param name="bars">The bars of the section.</param>
/// <param name="part">The part.</param>
let private sameAsHand hand bars part =
    match Oracle.rendered 2.0<s> hand, rendered bars part with
    | Ok expected, Ok actual -> Assert.Equal(Ok(), Oracle.sameSamples expected actual |> Result.mapError (fun difference -> $"{difference}"))
    | _, Error reason -> failwith reason
    | Error fault, _ -> failwith $"{fault}"

[<Fact>]
/// <summary>
/// A bar with an accent, a held note and the note it sounds over equals the hand piece bit for bit.
/// </summary>
let ``a bar with an accent and a held note equals the hand piece bit for bit`` () =
    sameAsHand (Hand.accentedAndHeld bass) 2<bar> ("a1! e2~ d2 ." |> Notes.on bass)

[<Fact>]
/// <summary>
/// The accent is heard: the same bar without it renders other bits.
/// </summary>
let ``an accent changes the samples`` () =
    match rendered 2<bar> ("a1! e2~ d2 ." |> Notes.on bass), rendered 2<bar> ("a1 e2~ d2 ." |> Notes.on bass) with
    | Ok accented, Ok plain -> Assert.True(Result.isError (Oracle.sameSamples accented plain))
    | _ -> failwith "a render failed"

[<Fact>]
/// <summary>
/// The hold is heard: the same bar without the mark renders other bits.
/// </summary>
let ``a hold changes the samples`` () =
    match rendered 2<bar> ("a1! e2~ d2 ." |> Notes.on bass), rendered 2<bar> ("a1! e2 d2 ." |> Notes.on bass) with
    | Ok held, Ok plain -> Assert.True(Result.isError (Oracle.sameSamples held plain))
    | _ -> failwith "a render failed"

[<Fact>]
/// <summary>
/// The roll of four hits in the last step of a bar equals the hand piece bit for bit.
/// </summary>
let ``a roll in the last step equals the hand piece bit for bit`` () =
    sameAsHand (Hand.roll tick) 2<bar> (". . . xxxx" |> Hits.on tick)

[<Fact>]
/// <summary>
/// A chord struck on a rhythm equals the hand piece bit for bit.
/// </summary>
let ``a chord on a rhythm equals the hand piece bit for bit`` () =
    sameAsHand (Hand.chordOnRhythm pluck) 2<bar> ([ A4; C5; E5 ] |> Chord.on pluck |> Part.rhythm ". . . x . . . . . . x . . . . .")

[<Fact>]
/// <summary>
/// The text and the typed notes that spell the same four notes render the same bits as each other and as the hand piece.
/// </summary>
let ``a text and the typed notes render to the same bits`` () =
    match rendered 2<bar> ("a3 e4 c4 a4" |> Notes.on pluck), rendered 2<bar> ([ A3; E4; C4; A4 ] |> Notes.on pluck), Oracle.rendered 2.0<s> (Hand.fourNotes pluck) with
    | Ok text, Ok typed, Ok hand ->
        Assert.Equal(Ok(), Oracle.sameSamples typed text |> Result.mapError (fun difference -> $"{difference}"))
        Assert.Equal(Ok(), Oracle.sameSamples hand text |> Result.mapError (fun difference -> $"{difference}"))
    | _ -> failwith "a render failed"
