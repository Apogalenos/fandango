module Fandango.Kernel.Tests.Fixtures

open System.Numerics
open Fonia.Music
open Fandango.Kernel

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
/// A length of a fraction of a beat.
/// </summary>
/// <param name="numerator">The numerator.</param>
/// <param name="denominator">The denominator.</param>
/// <returns>The length.</returns>
let lengthOf numerator denominator = Length.make (rat numerator denominator) |> good

/// <summary>
/// A span from one fraction to another, given as pairs of numerator and denominator.
/// </summary>
/// <param name="start">The start as a numerator and a denominator.</param>
/// <param name="stop">The stop as a numerator and a denominator.</param>
/// <returns>The span.</returns>
let spanOf start stop =
    Span.make (rat (fst start) (snd start)) (rat (fst stop) (snd stop)) |> good

/// <summary>
/// A span between two whole numbers.
/// </summary>
/// <param name="start">The start.</param>
/// <param name="stop">The stop.</param>
/// <returns>The span.</returns>
let wholeSpan start stop = spanOf (start, 1) (stop, 1)

/// <summary>
/// A value of letter and length in beats, as a pattern.
/// </summary>
/// <param name="letter">The value.</param>
/// <param name="numerator">The numerator of the length.</param>
/// <param name="denominator">The denominator of the length.</param>
/// <returns>The pattern.</returns>
let note letter numerator denominator = Pattern.value letter (lengthOf numerator denominator)

/// <summary>
/// A silence of a length in beats.
/// </summary>
/// <param name="numerator">The numerator of the length.</param>
/// <param name="denominator">The denominator of the length.</param>
/// <returns>The pattern.</returns>
let gap numerator denominator = Pattern.rest (lengthOf numerator denominator)

/// <summary>
/// A pattern asked what happens in a window, under the seed of nought.
/// </summary>
/// <param name="window">The window.</param>
/// <param name="pattern">The pattern.</param>
/// <returns>The events, in the canonical order.</returns>
let asked window pattern = Pattern.query (Seed 0UL) window pattern

/// <summary>
/// An event as the four things a closed form states: the value, the whole, the part and whether it triggers a sound.
/// </summary>
/// <param name="event">The event.</param>
/// <returns>The value, the whole, the part and whether the part starts where the whole starts.</returns>
let happening event =
    let sounds =
        match event with
        | Pattern.Onset -> true
        | _ -> false

    event.Value, event.Whole, event.Part, sounds

/// <summary>
/// The paths of events, in order.
/// </summary>
/// <param name="events">The events.</param>
/// <returns>Their paths.</returns>
let pathsOf events = events |> List.map (fun event -> event.Identity.Path)

/// <summary>
/// The onsets of events: the value and the start of the whole of each one that triggers a sound, as whole beats.
/// </summary>
/// <param name="events">The events.</param>
/// <returns>The value and the start of each onset, in order.</returns>
let onsetsOf events =
    events
    |> List.choose (fun event ->
        match event with
        | Pattern.Onset ->
            let (Span.Bounds(start, _)) = event.Whole
            Some(event.Value, start)
        | _ -> None)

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
