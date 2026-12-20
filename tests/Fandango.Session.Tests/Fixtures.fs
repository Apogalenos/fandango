module Fandango.Session.Tests.Fixtures

open System.Numerics
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Pieces
open Fandango.Session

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
/// The value of a result that the test knows to be good, or a failure that shows the fault.
/// </summary>
/// <param name="outcome">The result.</param>
/// <returns>The good value.</returns>
let good outcome =
    match outcome with
    | Ok value -> value
    | Error fault -> failwith $"a result that was meant to be good is a fault: {fault}"

/// <summary>
/// Whether two values are equal, as a failing test that shows both when they are not.
/// </summary>
/// <param name="expected">The value worked out by hand.</param>
/// <param name="actual">The value the code gave.</param>
let agree (expected, actual) =
    Xunit.Assert.True((expected = actual), $"expected {expected} but got {actual}")

/// <summary>
/// A place of the band, by its name.
/// </summary>
/// <param name="name">The name.</param>
/// <returns>The place.</returns>
let slot name = Slot.named name |> good

let bass = slot "bass"

let kick = slot "kick"

let hats = slot "hats"

let lead = slot "lead"

let figure = [ A3; E4; C4; A4 ] |> Notes.on Sounds.pluck

let turned = figure |> Part.turn 1<step>

let shifted = figure |> Part.shift 0.5<beat>

let ticks = Sounds.tick |> Hits.evenly 4<hit> 4<step>

let nothing = [] |> Notes.on Sounds.pluck

let seed = Seed 0UL

/// <summary>
/// The faults of a part that is meant to be faulty.
/// </summary>
/// <param name="part">The part.</param>
/// <returns>Its faults.</returns>
let faultsOf part =
    match part with
    | Part.Faulty faults -> faults
    | Part.Playable _ -> failwith "a part meant to be faulty can be played"
