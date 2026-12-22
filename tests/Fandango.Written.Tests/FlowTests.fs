module Fandango.Written.Tests.FlowTests

open Xunit
open Fonia
open Fandango
open Fandango.Written.Tests.Fixtures

/// <summary>
/// Asserts that a movement of the cut-off gives these acts at these beats.
/// </summary>
/// <param name="expected">The beats and acts written by hand.</param>
/// <param name="sweep">The movement.</param>
let private acts expected sweep =
    match Flow.acts Port.cutoff sweep with
    | Ok found -> Assert.True((expected = found), $"{found}")
    | Error faults -> failwith $"{faults}"

/// <summary>
/// Asserts that a movement carries exactly these faults, in this order.
/// </summary>
/// <param name="expected">The faults.</param>
/// <param name="sweep">The movement.</param>
let private faults expected sweep =
    match Flow.acts Port.cutoff sweep with
    | Ok found -> failwith $"{found}"
    | Error found -> Assert.True((expected = found), $"{found}")

/// <summary>
/// A straight move of the cut-off over beats, written against Fonia.
/// </summary>
/// <param name="from">The first value.</param>
/// <param name="until">The last value.</param>
/// <param name="beats">The beats it takes.</param>
/// <returns>The act.</returns>
let private move from until beats =
    Steer.towards Port.cutoff (Fonia.Flow.between from until |> Fonia.Flow.lastingBeats beats)

[<Fact>]
/// <summary>
/// The rise of the approved bass line is one move over sixty-four beats from the first.
/// </summary>
let ``a rise over sixteen bars is one move over sixty-four beats`` () =
    Flow.rise 350.0<Hz> 2000.0<Hz> 16<bar> |> acts [ whole 0, move 350.0<Hz> 2000.0<Hz> 64.0<beat> ]

[<Fact>]
/// <summary>
/// A fall over one bar, the shortest, is one move over four beats.
/// </summary>
let ``a fall over one bar is one move over four beats`` () =
    Flow.fall 2600.0<Hz> 250.0<Hz> 1<bar> |> acts [ whole 0, move 2600.0<Hz> 250.0<Hz> 4.0<beat> ]

[<Fact>]
/// <summary>
/// A value held is set once, at the first beat.
/// </summary>
let ``a hold sets the value once`` () =
    Flow.hold 240.0<Hz> |> acts [ whole 0, Steer.set Port.cutoff 240.0<Hz> ]

[<Fact>]
/// <summary>
/// The movement of the approved last section climbs for eight bars, then falls for four from where the climb ended.
/// </summary>
let ``a fall after a rise starts when and where the rise ends`` () =
    Flow.rise 1800.0<Hz> 2700.0<Hz> 8<bar>
    |> Flow.thenFall 1040.0<Hz> 4<bar>
    |> acts [ whole 0, move 1800.0<Hz> 2700.0<Hz> 32.0<beat>; whole 32, move 2700.0<Hz> 1040.0<Hz> 16.0<beat> ]

[<Fact>]
/// <summary>
/// Two falls in a row follow each other, each from where the one before ended.
/// </summary>
let ``falls in a row follow each other`` () =
    Flow.fall 900.0<Hz> 600.0<Hz> 2<bar>
    |> Flow.thenFall 300.0<Hz> 1<bar>
    |> Flow.thenFall 100.0<Hz> 3<bar>
    |> acts
        [ whole 0, move 900.0<Hz> 600.0<Hz> 8.0<beat>
          whole 8, move 600.0<Hz> 300.0<Hz> 4.0<beat>
          whole 12, move 300.0<Hz> 100.0<Hz> 12.0<beat> ]

[<Fact>]
/// <summary>
/// A held value has no length, so the fall after it begins at the first beat, after the value is set.
/// </summary>
let ``a fall after a hold begins at once`` () =
    Flow.hold 800.0<Hz>
    |> Flow.thenFall 200.0<Hz> 1<bar>
    |> acts [ whole 0, Steer.set Port.cutoff 800.0<Hz>; whole 0, move 800.0<Hz> 200.0<Hz> 4.0<beat> ]

[<Fact>]
/// <summary>
/// A movement of a control that has no unit is written the same way.
/// </summary>
let ``a control without a unit moves the same way`` () =
    let found = Flow.rise 0.2 0.8 8<bar> |> Flow.acts Port.level
    let expected = [ whole 0, Steer.towards Port.level (Fonia.Flow.between 0.2 0.8 |> Fonia.Flow.lastingBeats 32.0<beat>) ]
    Assert.True((Ok expected = found), $"{found}")

[<Fact>]
/// <summary>
/// A rise must climb and a fall must come down; standing still is neither.
/// </summary>
let ``a rise that does not climb and a fall that does not come down are refused`` () =
    Flow.rise 2000.0<Hz> 350.0<Hz> 4<bar> |> faults [ DoesNotRise(2000.0, 350.0) ]
    Flow.rise 350.0<Hz> 350.0<Hz> 4<bar> |> faults [ DoesNotRise(350.0, 350.0) ]
    Flow.fall 350.0<Hz> 2000.0<Hz> 4<bar> |> faults [ DoesNotFall(350.0, 2000.0) ]
    Flow.fall 350.0<Hz> 350.0<Hz> 4<bar> |> faults [ DoesNotFall(350.0, 350.0) ]

[<Fact>]
/// <summary>
/// Every fault of a movement and of what follows it is told together, in the order written.
/// </summary>
let ``every fault of a movement is told together`` () =
    Flow.rise 2000.0<Hz> 350.0<Hz> 0<bar>
    |> Flow.thenFall (infinity * 1.0<Hz>) 0<bar>
    |> faults
        [ LastsNoBar("Flow.rise", 0)
          DoesNotRise(2000.0, 350.0)
          ValueNotUsable("Flow.thenFall", infinity)
          LastsNoBar("Flow.thenFall", 0) ]

[<Fact>]
/// <summary>
/// A fall is measured from where the movement before it ended.
/// </summary>
let ``a fall to above the value before it is refused`` () =
    Flow.rise 300.0<Hz> 900.0<Hz> 2<bar> |> Flow.thenFall 1000.0<Hz> 1<bar> |> faults [ DoesNotFall(900.0, 1000.0) ]

[<Fact>]
/// <summary>
/// Two movements made the same way are equal, as any value is.
/// </summary>
let ``movements made the same way are equal`` () =
    Assert.True((Flow.rise 350.0<Hz> 2000.0<Hz> 16<bar> = Flow.rise 350.0<Hz> 2000.0<Hz> 16<bar>))
    Assert.False((Flow.rise 350.0<Hz> 2000.0<Hz> 16<bar> = Flow.rise 350.0<Hz> 2000.0<Hz> 8<bar>))
