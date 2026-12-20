module Fandango.Kernel.Tests.PatternLawTests

open Xunit
open FsCheck
open FsCheck.FSharp
open Fonia.Music
open Fandango.Kernel
open Fandango.Kernel.Tests.Fixtures
open Fandango.Kernel.Tests.Recipes

/// <summary>
/// The span between two fractions, which are known to be in order.
/// </summary>
/// <param name="start">The start.</param>
/// <param name="stop">The stop.</param>
/// <returns>The span.</returns>
let private between start stop = Span.make start stop |> good

/// <summary>
/// Whether one span lies inside another.
/// </summary>
/// <param name="outer">The outer span.</param>
/// <param name="inner">The inner span.</param>
/// <returns>True when the inner span is not outside the outer one.</returns>
let private inside outer inner =
    let (Span.Bounds(outerStart, outerStop)) = outer
    let (Span.Bounds(innerStart, innerStop)) = inner
    Rational.compare outerStart innerStart <= 0 && Rational.compare innerStop outerStop <= 0

/// <summary>
/// Runs a property over generated recipes of patterns and four ordered times.
/// </summary>
/// <param name="holds">The property, from the pattern and the four times.</param>
let private overPatterns holds =
    let cases = Gen.zip (anyRecipes ()) (orderedTimes ())
    Check.QuickThrowOnFailure(Prop.forAll (Arb.fromGen cases) (fun (recipe, times) -> holds (build recipe) times))

[<Fact>]
/// <summary>
/// Asking over two touching windows and joining the fragments of one event gives what asking over both at once gives.
/// </summary>
let ``for any pattern, splitting a window in two and merging gives the answer of the whole window`` () =
    overPatterns (fun pattern (a, b, c, _) ->
        let apart = asked (between a b) pattern @ asked (between b c) pattern
        Pattern.merged apart = Pattern.merged (asked (between a c) pattern))

[<Fact>]
/// <summary>
/// Asking over a smaller window gives the events of a larger one with every part cut to the smaller window.
/// </summary>
let ``for any pattern, a restriction of a window is the restriction of the answer`` () =
    overPatterns (fun pattern (a, b, c, d) ->
        let smaller = between b c

        let restricted =
            asked (between a d) pattern
            |> List.choose (fun event -> Span.intersect event.Part smaller |> Option.map (fun part -> { event with Part = part }))

        Pattern.merged (asked smaller pattern) = Pattern.merged restricted)

[<Fact>]
/// <summary>
/// Asking twice gives the same events in the same order.
/// </summary>
let ``for any pattern, asking twice gives the same answer`` () =
    overPatterns (fun pattern (a, _, c, _) -> asked (between a c) pattern = asked (between a c) pattern)

[<Fact>]
/// <summary>
/// Every part is inside its whole and inside the window asked.
/// </summary>
let ``for any pattern, every part is inside its whole and inside the window`` () =
    overPatterns (fun pattern (a, _, c, _) ->
        let window = between a c
        asked window pattern |> List.forall (fun event -> inside event.Whole event.Part && inside window event.Part))

[<Fact>]
/// <summary>
/// No event has a part of no length.
/// </summary>
let ``for any pattern, no event has an empty part`` () =
    overPatterns (fun pattern (a, _, c, _) ->
        asked (between a c) pattern
        |> List.forall (fun event ->
            let (Span.Bounds(start, stop)) = event.Part
            Rational.compare start stop < 0))

[<Fact>]
/// <summary>
/// However a stretch of time is cut into windows, each event has exactly one fragment that sounds, and the sounding fragments are those that asking the whole stretch at once finds.
/// </summary>
let ``for any pattern, over any tiling each event has exactly one onset`` () =
    let onsetsOfEvents events =
        events
        |> List.filter (fun event -> (happening event |> fun (_, _, _, sounds) -> sounds))
        |> List.map (fun event -> string event.Whole + string event.Identity + string event.Value)
        |> List.sort

    overPatterns (fun pattern (a, b, c, d) ->
        let tiled = asked (between a b) pattern @ asked (between b c) pattern @ asked (between c d) pattern
        let sounding = onsetsOfEvents tiled
        sounding = onsetsOfEvents (asked (between a d) pattern) && sounding = List.distinct sounding)

[<Fact>]
/// <summary>
/// Putting patterns together does not depend on the order they are listed in, once the events are put in order: the same values at the same wholes and parts.
/// </summary>
let ``for any pattern, together does not depend on the order of its children`` () =
    let cases = Gen.zip (Gen.listOfLength 3 (anyRecipesWithoutChance ())) (orderedTimes ())

    let signature event =
        let (Span.Bounds(wholeStart, wholeStop)) = event.Whole
        let (Span.Bounds(partStart, partStop)) = event.Part
        $"{event.Value} {wholeStart} {wholeStop} {partStart} {partStop}"

    let holds (recipes, (a, _, c, _)) =
        let window = between a c
        let forward = asked window (recipes |> List.map build |> Pattern.together) |> List.map signature |> List.sort
        let backward = asked window (recipes |> List.rev |> List.map build |> Pattern.together) |> List.map signature |> List.sort
        forward = backward

    Check.QuickThrowOnFailure(Prop.forAll (Arb.fromGen cases) holds)

[<Fact>]
/// <summary>
/// Two separate builds of one recipe are equal and have the same hash.
/// </summary>
let ``for any pattern, two separate builds of one pattern are equal and hash alike`` () =
    Check.QuickThrowOnFailure(Prop.forAll (Arb.fromGen (anyRecipes ())) (fun recipe -> build recipe = build recipe && (build recipe).GetHashCode() = (build recipe).GetHashCode()))

[<Fact>]
/// <summary>
/// A window of no length asks nothing from any pattern.
/// </summary>
let ``for any pattern, a window of no length asks nothing`` () =
    overPatterns (fun pattern (a, _, _, _) -> asked (between a a) pattern = [])

[<Fact>]
/// <summary>
/// The generated cases are not vacuous: over two hundred generated patterns and windows, at least a third of the answers hold some event.
/// </summary>
let ``the generated cases of the laws are not vacuous`` () =
    let cases = Gen.zip (anyRecipes ()) (orderedTimes ())
    let sampled = Gen.sample 200 cases
    let answered = sampled |> Array.filter (fun (recipe, (a, _, c, _)) -> asked (between a c) (build recipe) <> []) |> Array.length
    Assert.True(answered * 3 >= 200, $"only {answered} of 200 generated cases had an event")
