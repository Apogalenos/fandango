module Fandango.Written.Tests.OrderTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Written.Tests.Fixtures

/// <summary>
/// A pattern that holds one note of two beats and a second of two, then a note of four, as two bars.
/// </summary>
/// <returns>The pattern of two bars, which is finite.</returns>
let private twoBars () =
    let beats count = beatsLong count

    Pattern.inOrder
        [ Pattern.value (Sounded(pluck, A3)) (beats 2)
          Pattern.value (Sounded(pluck, E4)) (beats 2)
          Pattern.value (Sounded(pluck, C4)) (beats 4) ]

/// <summary>
/// The two bars repeated for ever, as a part.
/// </summary>
/// <returns>The part.</returns>
let private endlessTwoBars () =
    twoBars () |> Pattern.forever |> Result.map Part.made |> Result.defaultWith (fun fault -> failwith $"{fault}")

/// <summary>
/// The two bars as a part that ends after them.
/// </summary>
/// <returns>The part.</returns>
let private finiteTwoBars () = Part.made (twoBars ())

/// <summary>
/// The strikes of the ordered cycle as the expected pairs of strike and beat, for a round that starts at a beat.
/// </summary>
/// <param name="round">The beat the round starts at.</param>
/// <returns>The seven onsets of the order one, one, two, one.</returns>
let private ordered round =
    [ Sounded(pluck, A3), 0
      Sounded(pluck, E4), 2
      Sounded(pluck, A3), 4
      Sounded(pluck, E4), 6
      Sounded(pluck, C4), 8
      Sounded(pluck, A3), 12
      Sounded(pluck, E4), 14 ]
    |> List.map (fun (strike, beat) -> strike, whole (beat + round))

[<Fact>]
/// <summary>
/// Bars one, one, two, one of a two-bar cycle sound as A A B A, and the new cycle is sixteen beats long.
/// </summary>
let ``ordering one one two one plays the bars in that order`` () =
    let part = endlessTwoBars () |> Part.order [ 1<bar>; 1<bar>; 2<bar>; 1<bar> ]
    agree (ordered 0, onsetsOf 0 16 part)

[<Fact>]
/// <summary>
/// The ordered cycle repeats every sixteen beats.
/// </summary>
let ``the ordered cycle repeats after sixteen beats`` () =
    let part = endlessTwoBars () |> Part.order [ 1<bar>; 1<bar>; 2<bar>; 1<bar> ]
    agree (ordered 0 @ ordered 16, onsetsOf 0 32 part)

[<Fact>]
/// <summary>
/// Ordering a part that ends puts the bars in order and it still ends, at the length of the order.
/// </summary>
let ``ordering a finite part keeps it finite at the new length`` () =
    let part = finiteTwoBars () |> Part.order [ 1<bar>; 1<bar>; 2<bar>; 1<bar> ]
    agree (ordered 0, onsetsOf 0 40 part)
    agree (Finite(beatsLong 16), extentOf part)

[<Fact>]
/// <summary>
/// Ordering by every bar once, in order, changes nothing.
/// </summary>
let ``ordering one then two changes nothing`` () =
    let part = endlessTwoBars ()
    agree (onsetsOf 0 16 part, part |> Part.order [ 1<bar>; 2<bar> ] |> onsetsOf 0 16)

[<Fact>]
/// <summary>
/// Ordering by the second bar then the first swaps them.
/// </summary>
let ``ordering two then one swaps the bars`` () =
    let part = endlessTwoBars () |> Part.order [ 2<bar>; 1<bar> ]
    agree ([ Sounded(pluck, C4), whole 0; Sounded(pluck, A3), whole 4; Sounded(pluck, E4), whole 6 ], onsetsOf 0 8 part)

[<Fact>]
/// <summary>
/// A bar beyond the cycle is a fault that names the bar.
/// </summary>
let ``ordering a bar that does not exist is a fault naming it`` () =
    agree ([ BarNotInPart("Part.order", 3) ], faultsOf (endlessTwoBars () |> Part.order [ 3<bar> ]))

[<Fact>]
/// <summary>
/// Every bar that is not there is named, each once, with the bars that are there left out.
/// </summary>
let ``every missing bar is named once together`` () =
    let faulty = endlessTwoBars () |> Part.order [ 1<bar>; 3<bar>; 4<bar>; 3<bar> ]
    agree ([ BarNotInPart("Part.order", 3); BarNotInPart("Part.order", 4) ], faultsOf faulty)

[<Fact>]
/// <summary>
/// An empty order has no bars to play.
/// </summary>
let ``ordering no bars is a fault`` () =
    agree ([ NoBarsToOrder ], faultsOf (endlessTwoBars () |> Part.order []))

[<Fact>]
/// <summary>
/// Bars are counted from one, so bar nought is refused.
/// </summary>
let ``ordering bar nought is a fault`` () =
    agree ([ BarsBelowOne("Part.order", 0) ], faultsOf (endlessTwoBars () |> Part.order [ 0<bar>; 1<bar> ]))

[<Fact>]
/// <summary>
/// A cycle of six beats has one whole bar: the second would run past the end.
/// </summary>
let ``a cycle of six beats has no second bar`` () =
    let six =
        Pattern.inOrder [ Pattern.value (Sounded(pluck, A3)) (beatsLong 6) ]
        |> Pattern.forever
        |> Result.map Part.made
        |> Result.defaultWith (fun fault -> failwith $"{fault}")

    agree ([ BarNotInPart("Part.order", 2) ], faultsOf (six |> Part.order [ 1<bar>; 2<bar> ]))
    agree ([ Sounded(pluck, A3), whole 0; Sounded(pluck, A3), whole 4 ], onsetsOf 0 8 (six |> Part.order [ 1<bar>; 1<bar> ]))

[<Fact>]
/// <summary>
/// A part that already has a fault keeps it and adds the fault of the order.
/// </summary>
let ``ordering a faulty part keeps its fault`` () =
    agree ([ NoBarsToOrder; NoNotes "Notes.on" ], faultsOf ([] |> Notes.on pluck |> Part.order []))

[<Fact>]
/// <summary>
/// Two parts ordered the same way are equal, and another order is another part.
/// </summary>
let ``parts ordered the same way are equal`` () =
    agree (endlessTwoBars () |> Part.order [ 1<bar>; 2<bar> ], endlessTwoBars () |> Part.order [ 1<bar>; 2<bar> ])
    differ (endlessTwoBars () |> Part.order [ 1<bar>; 2<bar> ], endlessTwoBars () |> Part.order [ 2<bar>; 1<bar> ])

[<Fact>]
/// <summary>
/// A bar played twice is a different place in the ordered data each time, so chance may choose differently at each playing.
/// </summary>
let ``a bar played twice has an identity for each playing`` () =
    let part = endlessTwoBars () |> Part.order [ 1<bar>; 1<bar> ]
    let identities = eventsOf 0 8 part |> List.filter (fun event -> Pattern.``|Onset|_|`` event |> Option.isSome) |> List.map _.Identity
    agree (4, identities |> List.distinct |> List.length)
