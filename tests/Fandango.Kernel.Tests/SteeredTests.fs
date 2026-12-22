module Fandango.Kernel.Tests.SteeredTests

open Xunit
open FsCheck
open FsCheck.FSharp
open Fonia
open Fandango.Kernel
open Fandango.Kernel.Tests.Fixtures
open Fandango.Kernel.Tests.Recipes

let private low = [ whole 0, Steer.set Port.cutoff 300.0<Hz> ]

let private high = [ whole 0, Steer.set Port.cutoff 900.0<Hz> ]

let private four = Pattern.inOrder [ note 'a' 1 1; note 'b' 1 1; note 'c' 1 1; note 'd' 1 1 ]

let private steeredFour = Pattern.steered low four

/// <summary>
/// The value, the start and the beats of origin of each event, in order.
/// </summary>
/// <param name="events">The events.</param>
/// <returns>A triple for each event.</returns>
let private origins events =
    events
    |> List.map (fun event ->
        let (Span.Bounds(start, _)) = event.Whole
        event.Value, start, event.Steerings |> List.map _.Origin)

[<Fact>]
/// <summary>
/// Every event of a steered pattern carries the acts and the beat nought; nothing else about it changes.
/// </summary>
let ``steering changes nothing but what each event carries`` () =
    let plain = asked (wholeSpan 0 4) four
    let steered = asked (wholeSpan 0 4) steeredFour
    agree (plain, steered |> List.map (fun event -> { event with Steerings = [] }))
    Assert.All(steered, fun event -> agree ([ { Origin = whole 0; Acts = low; Keeping = ToTheTime } ], event.Steerings))
    agree (Pattern.extent four, Pattern.extent steeredFour)
    agree (Pattern.grid four, Pattern.grid steeredFour)

[<Fact>]
/// <summary>
/// No acts give the pattern itself, and nothing steered is nothing.
/// </summary>
let ``no acts and no music leave nothing to steer`` () =
    agree (four, Pattern.steered [] four)
    agree (Pattern.inOrder [], Pattern.steered low (Pattern.inOrder []))

[<Fact>]
/// <summary>
/// A steered pattern put after another, moved later, or repeated takes its origin with it.
/// </summary>
let ``the origin goes where the music goes`` () =
    let second = Pattern.inOrder [ four; steeredFour ]
    agree ([ 'a', whole 4, [ whole 4 ] ], asked (wholeSpan 4 5) second |> origins)
    let later = Pattern.shifted (whole 2) steeredFour |> good
    agree ([ 'b', whole 3, [ whole 2 ] ], asked (wholeSpan 3 4) later |> origins)
    let twice = Pattern.repeated (Count.make 2 |> good) steeredFour |> good
    agree ([ 'd', whole 3, [ whole 0 ]; 'a', whole 4, [ whole 4 ] ], asked (wholeSpan 3 5) twice |> origins)
    let half = Pattern.fitted (lengthOf 2 1) (Pattern.inOrder [ four; steeredFour ]) |> good
    agree ([ 'a', whole 1, [ whole 1 ] ], asked (spanOf (1, 1) (5, 4)) half |> origins)

[<Fact>]
/// <summary>
/// Endless music that is steered and moved earlier began before nought, and a later window finds the same origin.
/// </summary>
let ``music moved earlier has an origin below nought`` () =
    let earlier = Pattern.forever four |> good |> Pattern.steered low |> Pattern.shifted (whole -3) |> good
    agree ([ 'd', whole 0, [ whole -3 ]; 'a', whole 1, [ whole -3 ] ], asked (wholeSpan 0 2) earlier |> origins)
    agree ([ 'd', whole 8, [ whole -3 ] ], asked (wholeSpan 8 9) earlier |> origins)

[<Fact>]
/// <summary>
/// An excerpt that starts at the third beat began two beats before its own start, and a gate leaves the origin alone.
/// </summary>
let ``an excerpt began before it is heard and a gate moves nothing`` () =
    let cut = Pattern.excerpt (whole 2) (lengthOf 2 1) steeredFour |> good
    agree ([ 'c', whole 0, [ whole -2 ]; 'd', whole 1, [ whole -2 ] ], asked (wholeSpan 0 2) cut |> origins)
    agree ([ 'c', whole 2, [ whole 0 ] ], steeredFour |> Pattern.gated (whole 2) None |> asked (wholeSpan 0 3) |> origins)

[<Fact>]
/// <summary>
/// Turned by one, the last note comes round to the start with an origin three beats before nought, and the others began at one.
/// </summary>
let ``turned music carries its origin round`` () =
    let turned = Pattern.turned (whole 1) steeredFour |> good

    agree
        ([ 'd', whole 0, [ whole -3 ]; 'a', whole 1, [ whole 1 ]; 'b', whole 2, [ whole 1 ]; 'c', whole 3, [ whole 1 ] ],
         asked (wholeSpan 0 4) turned |> origins)

[<Fact>]
/// <summary>
/// Music that slips later every four beats is steered by one movement, which does not slip.
/// </summary>
let ``slipping leaves the origin where it is`` () =
    let slipping = Pattern.forever four |> good |> Pattern.steered low |> Pattern.slipped (whole 1) (whole 4) |> good
    agree ([ 'd', whole 4, [ whole 0 ]; 'a', whole 5, [ whole 0 ] ], asked (wholeSpan 4 6) slipping |> origins)

[<Fact>]
/// <summary>
/// Acts put on one note alone are the note's own: slipped or swung, the note takes them along.
/// </summary>
let ``what steers one note alone goes with it when it slips or swings`` () =
    let own value = note value 1 1 |> Pattern.steered low
    let pair = Pattern.inOrder [ own 'a'; own 'b' ]
    let slipping = pair |> Pattern.forever |> good |> Pattern.slipped (whole 1) (whole 4) |> good
    agree ([ 'b', whole 4, [ whole 4 ]; 'a', whole 5, [ whole 5 ] ], asked (wholeSpan 4 6) slipping |> origins)
    let swung = pair |> Pattern.chosen (Swing(Percent.make 75 |> good)) |> good
    agree ([ 'a', whole 0, [ whole 0 ]; 'b', rat 3 2, [ rat 3 2 ] ], asked (wholeSpan 0 2) swung |> origins)

[<Fact>]
/// <summary>
/// Steering twice carries both, the innermost first, each with an origin of its own.
/// </summary>
let ``steered inside steered carries both, the innermost first`` () =
    let nested = Pattern.inOrder [ note 'z' 1 1; steeredFour ] |> Pattern.steered high

    match asked (wholeSpan 1 2) nested with
    | [ event ] -> agree ([ { Origin = whole 1; Acts = low; Keeping = ToTheTime }; { Origin = whole 0; Acts = high; Keeping = ToTheTime } ], event.Steerings)
    | events -> failwith $"{events}"

[<Fact>]
/// <summary>
/// A change made within the cycle of steered endless music keeps the steering around it.
/// </summary>
let ``a change within the cycle keeps the steering`` () =
    let endless = Pattern.forever four |> good
    let change = Pattern.withinCycle (Pattern.turned (whole 1))
    agree (endless |> change |> Result.map (Pattern.steered low), endless |> Pattern.steered low |> change)

[<Fact>]
/// <summary>
/// Steering any pattern never changes which events chance chooses, when they are, or their order.
/// </summary>
let ``for any pattern, steering leaves every event what it was`` () =
    let cases = Gen.zip (anyRecipes ()) (orderedTimes ())

    let holds (recipe, (from, _, until, _)) =
        let window = Span.make from until |> good
        let pattern = build recipe
        let bare event = { event with Steerings = [] }
        (asked window pattern |> List.map bare) = (asked window (Pattern.steered low pattern) |> List.map bare)

    Check.QuickThrowOnFailure(Prop.forAll (Arb.fromGen cases) holds)
