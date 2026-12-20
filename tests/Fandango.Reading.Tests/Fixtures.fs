module Fandango.Reading.Tests.Fixtures

open System
open Fonia.Music
open Fandango.Reading

/// <summary>
/// A place, written out by hand.
/// </summary>
/// <param name="bar">The bar.</param>
/// <param name="step">The step.</param>
/// <param name="character">The character.</param>
/// <returns>The place.</returns>
let placeOf bar step character =
    { Bar = bar; Step = step; Character = character }

/// <summary>
/// A step as it should have been read, written out by hand.
/// </summary>
/// <param name="bar">The bar.</param>
/// <param name="step">The step.</param>
/// <param name="character">The character where the token starts.</param>
/// <param name="token">The token as written.</param>
/// <param name="reading">What it means.</param>
/// <returns>The step.</returns>
let stepOf bar step character token reading =
    { Place = placeOf bar step character; Token = token; Reading = reading }

/// <summary>
/// A bar as it should have been read, written out by hand.
/// </summary>
/// <param name="number">The number of the bar.</param>
/// <param name="steps">Its steps.</param>
/// <returns>The bar.</returns>
let barOf number steps = { Number = number; Steps = steps }

/// <summary>
/// A plain note that sounds on a step.
/// </summary>
/// <param name="note">The note.</param>
/// <returns>The step's meaning.</returns>
let sounds note =
    Sounds { Note = note; Accented = false; Held = 0 }

/// <summary>
/// An accented note that sounds on a step.
/// </summary>
/// <param name="note">The note.</param>
/// <returns>The step's meaning.</returns>
let accentedNote note =
    Sounds { Note = note; Accented = true; Held = 0 }

/// <summary>
/// A note held through some further steps.
/// </summary>
/// <param name="held">The number of further steps.</param>
/// <param name="note">The note.</param>
/// <returns>The step's meaning.</returns>
let heldNote held note =
    Sounds { Note = note; Accented = false; Held = held }

/// <summary>
/// A fault as it should have been found, written out by hand.
/// </summary>
/// <param name="bar">The bar.</param>
/// <param name="step">The step.</param>
/// <param name="character">The character where the token starts.</param>
/// <param name="token">The token as written.</param>
/// <param name="kind">The kind of mistake.</param>
/// <param name="nearest">The nearest spelling.</param>
/// <returns>The fault.</returns>
let faultOf bar step character token kind nearest =
    { Fault.Place = placeOf bar step character; Token = token; Kind = kind; Nearest = nearest }

/// <summary>
/// What each step of each bar of a read text means, with the places and tokens left out.
/// </summary>
/// <param name="bars">The bars.</param>
/// <returns>The meanings, bar by bar.</returns>
let meanings bars =
    bars |> List.map (fun bar -> bar.Steps |> List.map _.Reading)

/// <summary>
/// The number of tokens of a text, counted by splitting at blanks and dividers with the platform's own split.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The number of tokens.</returns>
let tokensIn text =
    let blanked = text |> String.map (fun character -> match character with | '|' -> ' ' | _ -> character)
    blanked.Split(' ', StringSplitOptions.RemoveEmptyEntries).Length

/// <summary>
/// The value of a result that the test knows to be good, or a failure that shows the faults.
/// </summary>
/// <param name="outcome">The result.</param>
/// <returns>The good value.</returns>
let good outcome =
    match outcome with
    | Ok value -> value
    | Error faults -> failwith $"a reading that was meant to be good has faults: {faults}"

/// <summary>
/// Fails the test when two values are not equal by F#'s own equality, and shows both.
/// </summary>
/// <param name="pair">The value expected and the value found.</param>
let same pair =
    let expected, actual = pair
    Xunit.Assert.True((expected = actual), sprintf "expected %A but found %A" expected actual)
