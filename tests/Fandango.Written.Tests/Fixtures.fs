module Fandango.Written.Tests.Fixtures

open System.Numerics
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Pieces

/// <summary>
/// The fraction of two whole numbers, for building the expected side of a test by hand.
/// </summary>
/// <param name="numerator">The numerator.</param>
/// <param name="denominator">The denominator, not nought.</param>
/// <returns>The fraction in lowest terms.</returns>
let rat numerator denominator =
    Rational.make (BigInteger(int64 numerator)) (BigInteger(int64 denominator))
    |> Option.defaultWith (fun () -> failwith "a denominator of nought in a test")

/// <summary>
/// A whole number as a fraction.
/// </summary>
/// <param name="value">The whole number.</param>
/// <returns>The fraction.</returns>
let whole value = rat value 1

/// <summary>
/// A length of whole beats.
/// </summary>
/// <param name="beats">The beats, above nought.</param>
/// <returns>The length.</returns>
let beatsLong beats =
    Length.make (whole beats) |> Result.defaultWith (fun fault -> failwith $"{fault}")

/// <summary>
/// The events of a part over a window of whole beats.
/// </summary>
/// <param name="start">The first beat.</param>
/// <param name="stop">The beat the window ends at.</param>
/// <param name="part">The part, which must be playable.</param>
/// <returns>The events in the kernel's order.</returns>
let eventsOf start stop part =
    match part, Span.make (whole start) (whole stop) with
    | Part.Playable pattern, Ok window -> Pattern.query (Seed 0UL) window pattern
    | Part.Faulty faults, _ -> failwith $"a part meant to be playable has faults {faults}"
    | _, Error fault -> failwith $"{fault}"

/// <summary>
/// The strike and the beat of each onset of a part over a window of whole beats.
/// </summary>
/// <param name="start">The first beat.</param>
/// <param name="stop">The beat the window ends at.</param>
/// <param name="part">The part.</param>
/// <returns>The strike and the start of its whole, for each event that sounds.</returns>
let onsetsOf start stop part =
    eventsOf start stop part
    |> List.choose (fun event ->
        match event with
        | Pattern.Onset ->
            let (Span.Bounds(at, _)) = event.Whole
            Some(event.Value, at)
        | _ -> None)

/// <summary>
/// Only the beats of the onsets of a part.
/// </summary>
/// <param name="start">The first beat.</param>
/// <param name="stop">The beat the window ends at.</param>
/// <param name="part">The part.</param>
/// <returns>The beats.</returns>
let beatsOf start stop part = onsetsOf start stop part |> List.map snd

/// <summary>
/// The faults of a part that is meant to be faulty.
/// </summary>
/// <param name="part">The part.</param>
/// <returns>Its faults.</returns>
let faultsOf part =
    match part with
    | Part.Faulty faults -> faults
    | Part.Playable _ -> failwith "a part meant to be faulty can be played"

/// <summary>
/// Asserts that two values are equal under F#'s own equality, showing both when they are not.
/// </summary>
/// <param name="expected">The value written by hand.</param>
/// <param name="actual">The value the code gave.</param>
let agree (expected, actual) =
    Xunit.Assert.True((expected = actual), $"expected %A{expected} but got %A{actual}")

/// <summary>
/// Asserts that two values are different under F#'s own equality.
/// </summary>
/// <param name="first">The first value.</param>
/// <param name="second">The second value.</param>
let differ (first, second) =
    Xunit.Assert.True((first <> second), $"both were %A{first}")

let pluck = Sounds.pluck

let bass = Sounds.bass

let fourNotes = [ A3; E4; C4; A4 ]

/// <summary>
/// How far a part reaches in time.
/// </summary>
/// <param name="part">The part, which must be playable.</param>
/// <returns>Its extent.</returns>
let extentOf part =
    match part with
    | Part.Playable pattern -> Pattern.extent pattern
    | Part.Faulty faults -> failwith $"{faults}"
