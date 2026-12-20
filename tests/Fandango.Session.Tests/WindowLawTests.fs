module Fandango.Session.Tests.WindowLawTests

open Xunit
open FsCheck
open FsCheck.FSharp
open Fonia.Music
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts
open Fandango.Session.Tests.Generated

/// <summary>
/// The session that a generated script made.
/// </summary>
/// <param name="steps">The generated steps.</param>
/// <returns>The session at the end.</returns>
let private made steps = runFrom (scriptOf steps) empty |> fst

/// <summary>
/// The events of a window between two beats given in eighths of a beat.
/// </summary>
/// <param name="from">The first beat in eighths.</param>
/// <param name="upTo">The end in eighths.</param>
/// <param name="session">The session.</param>
/// <returns>The events.</returns>
let private between from upTo session =
    Window.sounding (rat from 8) (rat upTo 8) session |> good

let private triples =
    Gen.choose (0, 400)
    |> Gen.three
    |> Gen.map (fun (one, two, three) ->
        match List.sort [ one; two; three ] with
        | [ low; middle; high ] -> low, middle, high
        | _ -> 0, 0, 0)

[<Fact>]
/// <summary>
/// For any script and three beats in order, asking over the first two and over the last two gives what asking over all three gives.
/// </summary>
let ``for any script two windows that touch tile to one`` () =
    Check.QuickThrowOnFailure(
        Prop.forAll (Arb.fromGen (Gen.zip scripts triples)) (fun (steps, (a, b, c)) ->
            let session = made steps
            between a c session = between a b session @ between b c session)
    )

[<Fact>]
/// <summary>
/// For any script and window, asking twice gives the same answer.
/// </summary>
let ``for any script asking twice gives the same`` () =
    Check.QuickThrowOnFailure(
        Prop.forAll (Arb.fromGen (Gen.zip scripts triples)) (fun (steps, (a, _, c)) ->
            let session = made steps
            between a c session = between a c session)
    )

[<Fact>]
/// <summary>
/// For any script, window ahead and a further command, what was handed is unchanged except that notes running across the landing may be shorter, and none is longer.
/// </summary>
let ``for any script a command between windows leaves what was handed unchanged`` () =
    let further = Gen.zip (Gen.choose (0, 160)) (Gen.zip (Gen.choose (0, 7)) (Gen.choose (0, 7)))

    Check.QuickThrowOnFailure(
        Prop.forAll (Arb.fromGen (Gen.zip3 scripts (Gen.choose (1, 60)) further)) (fun (steps, upTo, (quarters, (place, part))) ->
            let session = made steps
            let handed, events = session |> Window.ahead (whole upTo) |> good
            let moved, _ = handed |> given (rat quarters 4) (commandOf (PlayInto(place, part)))
            let after = Window.sounding (whole 0) (whole upTo) moved |> good
            let before = Window.sounding (whole 0) (whole upTo) handed |> good
            let strip found = { found with Length = whole 0 }

            before = events
            && List.map strip before = List.map strip after
            && List.forall2 (fun was now -> Beat.atMost now.Length was.Length) before after)
    )

[<Fact>]
/// <summary>
/// For any script, every event has the sample that the clock gives its beat and a length above nought.
/// </summary>
let ``for any script every event has its clock's sample and a length above nought`` () =
    Check.QuickThrowOnFailure(
        Prop.forAll (Arb.fromGen (Gen.zip scripts triples)) (fun (steps, (a, _, c)) ->
            let session = made steps
            let clock = Clock.make session.Tempos |> good

            between a c session
            |> List.forall (fun found -> Clock.sampleOf found.Beat clock = Ok found.Sample && Beat.below Rational.zero found.Length))
    )

[<Fact>]
/// <summary>
/// For any script, the position handed after a window ahead is the end of the window when it was after the position before, and the window's events are those of the same span asked without moving anything.
/// </summary>
let ``for any script ahead is sounding with the position moved`` () =
    Check.QuickThrowOnFailure(
        Prop.forAll (Arb.fromGen (Gen.zip scripts (Gen.choose (0, 60)))) (fun (steps, upTo) ->
            let session = made steps
            let moved, events = session |> Window.ahead (whole upTo) |> good
            moved.Handed = whole upTo && events = (Window.sounding session.Handed (whole upTo) session |> good))
    )
