module Fandango.Kernel.Tests.MovingTests

open Xunit
open FsCheck
open FsCheck.FSharp
open Fonia.Music
open Fandango.Kernel
open Fandango.Kernel.Tests.Fixtures
open Fandango.Kernel.Tests.Recipes

/// <summary>
/// An endless pattern of a note one beat long and a rest one beat long.
/// </summary>
/// <param name="letter">The letter of the note.</param>
/// <returns>The pattern.</returns>
let private noteAndRest letter =
    Pattern.forever (Pattern.inOrder [ note letter 1 1; gap 1 1 ]) |> good

let private abAndGap = Pattern.inOrder [ note 'a' 1 1; note 'b' 1 1; gap 2 1 ]

[<Fact>]
/// <summary>
/// Turning by one beat moves each note one beat later inside the four beats of the pattern.
/// </summary>
let ``turned by one, two notes and a rest move a beat later`` () =
    let pattern = Pattern.turned (whole 1) abAndGap |> good
    agree ([ 'a', wholeSpan 1 2, wholeSpan 1 2, true; 'b', wholeSpan 2 3, wholeSpan 2 3, true ], asked (wholeSpan 0 4) pattern |> List.map happening)
    agree (Finite(lengthOf 4 1), Pattern.extent pattern)

[<Fact>]
/// <summary>
/// Turning by three beats carries the second note round to the start, and the events come in order of their start.
/// </summary>
let ``turned by three, the second note wraps round to the start`` () =
    let pattern = Pattern.turned (whole 3) abAndGap |> good
    agree ([ 'b', wholeSpan 0 1, wholeSpan 0 1, true; 'a', wholeSpan 3 4, wholeSpan 3 4, true ], asked (wholeSpan 0 4) pattern |> List.map happening)

[<Fact>]
/// <summary>
/// A note that crosses the end is split in two events, each with its own onset, and both keep the identity of the note.
/// </summary>
let ``turned by seven halves, a note across the end is two onsets`` () =
    let pattern = Pattern.turned (rat 7 2) (Pattern.inOrder [ note 'a' 1 1; gap 3 1 ]) |> good
    let events = asked (wholeSpan 0 4) pattern
    agree ([ 'a', spanOf (0, 1) (1, 2), spanOf (0, 1) (1, 2), true; 'a', spanOf (7, 2) (4, 1), spanOf (7, 2) (4, 1), true ], events |> List.map happening)
    agree ([ [ Child 0 ]; [ Child 0 ] ], pathsOf events)
    agree ([ Rational.zero; Rational.zero ], events |> List.map (fun event -> event.Identity.Within))

[<Fact>]
/// <summary>
/// A window across the wrapped note meets each piece on its own.
/// </summary>
let ``turned by seven halves, a window inside the wrapped piece cuts only its part`` () =
    let pattern = Pattern.turned (rat 7 2) (Pattern.inOrder [ note 'a' 1 1; gap 3 1 ]) |> good
    agree ([ 'a', spanOf (0, 1) (1, 2), spanOf (0, 1) (1, 4), true ], asked (spanOf (0, 1) (1, 4)) pattern |> List.map happening)
    agree ([ 'a', spanOf (7, 2) (4, 1), spanOf (15, 4) (4, 1), false ], asked (spanOf (15, 4) (4, 1)) pattern |> List.map happening)

[<Fact>]
/// <summary>
/// Turning by nought, by the whole length, by a multiple of it, and by minus a quarter of it leaves the right pattern.
/// </summary>
let ``turned by nought or by the whole length changes nothing and by minus one is by three`` () =
    agree (Ok abAndGap, Pattern.turned (whole 0) abAndGap)
    agree (Ok abAndGap, Pattern.turned (whole 4) abAndGap)
    agree (Ok abAndGap, Pattern.turned (whole 8) abAndGap)
    agree (Pattern.turned (whole 3) abAndGap, Pattern.turned (whole -1) abAndGap)

[<Fact>]
/// <summary>
/// An endless pattern has no end to turn round, so turning it is refused; the empty pattern turns into itself.
/// </summary>
let ``turned of an endless pattern is refused`` () =
    agree (Error EndlessPattern, Pattern.turned (whole 1) (noteAndRest 'a'))
    agree (Ok(Pattern.inOrder<char> []), Pattern.turned (whole 1) (Pattern.inOrder<char> []))

[<Fact>]
/// <summary>
/// The change given to within-cycle is applied to the finite pattern that is repeated for ever, so every round is turned alike.
/// </summary>
let ``within cycle, turning the cycle of an endless pattern moves every round`` () =
    let pattern = Pattern.withinCycle (Pattern.turned (whole 1)) (noteAndRest 'a') |> good
    let events = asked (wholeSpan 0 4) pattern
    agree ([ 'a', wholeSpan 1 2, wholeSpan 1 2, true; 'a', wholeSpan 3 4, wholeSpan 3 4, true ], events |> List.map happening)
    agree ([ [ Round 0L; Child 0 ]; [ Round 1L; Child 0 ] ], pathsOf events)

[<Fact>]
/// <summary>
/// Within cycle goes through a gate, a shift and each voice of a stack, and acts on a finite pattern directly.
/// </summary>
let ``within cycle goes through gates, shifts and stacks and acts on a finite pattern itself`` () =
    let turnedOnce pattern = Pattern.withinCycle (Pattern.turned (whole 1)) pattern
    let gatedLater = Pattern.gated (whole 4) None (noteAndRest 'a') |> turnedOnce |> good
    agree ([ 'a', whole 5; 'a', whole 7 ], onsetsOf (asked (wholeSpan 0 8) gatedLater))
    let moved = Pattern.shifted (rat 1 2) (noteAndRest 'a') |> good |> turnedOnce |> good
    agree ([ 'a', rat 3 2; 'a', rat 7 2 ], onsetsOf (asked (wholeSpan 0 4) moved))
    let stacked = Pattern.together [ noteAndRest 'a'; noteAndRest 'b' ] |> turnedOnce |> good
    agree ([ 'a', whole 1; 'b', whole 1; 'a', whole 3; 'b', whole 3 ], onsetsOf (asked (wholeSpan 0 4) stacked))
    agree (Pattern.turned (whole 1) abAndGap, turnedOnce abAndGap)

[<Fact>]
/// <summary>
/// A fault of the change is the fault of the whole, and a pattern with no cycle in it is left empty.
/// </summary>
let ``within cycle carries the fault of the change`` () =
    agree (Error ExcerptBeyond, Pattern.withinCycle (fun _ -> Error ExcerptBeyond) (noteAndRest 'a'))
    agree (Ok(Pattern.inOrder<char> []), Pattern.withinCycle (fun pattern -> Ok pattern) (Pattern.inOrder<char> []))

[<Fact>]
/// <summary>
/// A gate that opens at four lets the endless pattern in without restarting it: the first note heard is in round two.
/// </summary>
let ``gated from four, the figure does not restart and only later notes are heard`` () =
    let pattern = Pattern.gated (whole 4) None (noteAndRest 'a')
    let events = asked (wholeSpan 0 8) pattern
    agree ([ 'a', whole 4; 'a', whole 6 ], onsetsOf events)
    agree ([ [ Round 2L; Child 0 ]; [ Round 3L; Child 0 ] ], pathsOf events)
    agree ([], asked (wholeSpan 2 4) pattern)
    agree (Endless, Pattern.extent pattern)

[<Fact>]
/// <summary>
/// A gate that is open from nought to three cuts the part of a note that crosses three and has no note after it.
/// </summary>
let ``gated from nought to three, a note crossing three is cut in its part and the length is three`` () =
    let pattern = Pattern.gated (whole 0) (Some(whole 3)) (Pattern.forever (note 'a' 2 1) |> good)
    agree ([ 'a', wholeSpan 0 2, wholeSpan 0 2, true; 'a', wholeSpan 2 4, wholeSpan 2 3, true ], asked (wholeSpan 0 6) pattern |> List.map happening)
    agree (Finite(lengthOf 3 1), Pattern.extent pattern)

[<Fact>]
/// <summary>
/// A gate that is already shut, or that opens after it shuts, holds nothing; a gate on a note that is shorter than the gate keeps the note's own length.
/// </summary>
let ``gated with no time open is the empty pattern`` () =
    agree (Pattern.inOrder<char> [], Pattern.gated (whole 3) (Some(whole 3)) (noteAndRest 'a'))
    agree (Pattern.inOrder<char> [], Pattern.gated (whole -5) (Some(whole -2)) (noteAndRest 'a'))
    agree (Finite(lengthOf 1 1), Pattern.extent (Pattern.gated (whole 0) (Some(whole 9)) (note 'a' 1 1)))
    agree ([], asked (wholeSpan 0 4) (Pattern.gated (whole 2) None (note 'a' 1 1)))

[<Fact>]
/// <summary>
/// Slipping by a quarter every four beats makes the figure start a quarter beat later after each four beats, as if time were let go.
/// </summary>
let ``slipped by a quarter every four, the note is a quarter later in each next group`` () =
    let pattern = Pattern.slipped (rat 1 4) (whole 4) (Pattern.forever (Pattern.inOrder [ note 'a' 1 1; gap 3 1 ]) |> good) |> good
    agree ([ 'a', wholeSpan 0 1, wholeSpan 0 1, true ], asked (wholeSpan 0 4) pattern |> List.map happening)
    agree ([ 'a', spanOf (17, 4) (21, 4), spanOf (17, 4) (21, 4), true ], asked (wholeSpan 4 8) pattern |> List.map happening)
    agree ([ 'a', spanOf (17, 2) (19, 2), spanOf (17, 2) (19, 2), true ], asked (wholeSpan 8 12) pattern |> List.map happening)

[<Fact>]
/// <summary>
/// The window that starts exactly on the multiple asks the next group on its own, and the one before it ends there.
/// </summary>
let ``slipped, a window edge exactly on a multiple of every belongs to the next group`` () =
    let pattern = Pattern.slipped (rat 1 4) (whole 4) (Pattern.forever (Pattern.inOrder [ note 'a' 1 1; gap 3 1 ]) |> good) |> good
    agree ([ 'a', spanOf (17, 4) (21, 4), spanOf (17, 4) (5, 1), true ], asked (wholeSpan 4 5) pattern |> List.map happening)
    agree ([], asked (spanOf (1, 1) (4, 1)) pattern)

[<Fact>]
/// <summary>
/// A long note is cut at every multiple of every: the slipping voice jumps there, and each cut piece is its own onset.
/// </summary>
let ``slipped by a half every two, a long note is cut at two`` () =
    let pattern = Pattern.slipped (rat 1 2) (whole 2) (Pattern.forever (note 'a' 4 1) |> good) |> good
    agree ([ 'a', wholeSpan 0 2, wholeSpan 0 2, true; 'a', wholeSpan 2 4, wholeSpan 2 4, true ], asked (wholeSpan 0 4) pattern |> List.map happening)

[<Fact>]
/// <summary>
/// A slip by nothing still cuts wholes at the multiples, and an every of nought or below is refused.
/// </summary>
let ``slipped refuses an every that is not above nought`` () =
    agree (Error EveryNotAboveZero, Pattern.slipped (rat 1 4) (whole 0) (noteAndRest 'a'))
    agree (Error EveryNotAboveZero, Pattern.slipped (rat 1 4) (whole -2) (noteAndRest 'a'))
    agree (Ok(Pattern.inOrder<char> []), Pattern.slipped (rat 1 4) (whole 2) (Pattern.inOrder<char> []))

[<Fact>]
/// <summary>
/// A finite note slipped has its pieces only from nought on, ends where the last piece that holds something ends, and loses nothing.
/// </summary>
let ``slipped, a finite note is cut into pieces and the length is that of the last piece that holds any`` () =
    let pattern = Pattern.slipped (rat 1 2) (whole 2) (note 'a' 4 1) |> good
    agree ([ 'a', wholeSpan 0 2, wholeSpan 0 2, true; 'a', wholeSpan 2 4, wholeSpan 2 4, true; 'a', wholeSpan 4 5, wholeSpan 4 5, true ], asked (wholeSpan -3 9) pattern |> List.map happening)
    agree (Finite(lengthOf 6 1), Pattern.extent pattern)
    agree (Endless, Pattern.extent (Pattern.slipped (whole 2) (whole 2) (note 'a' 1 1) |> good))

[<Fact>]
/// <summary>
/// An excerpt of an endless pattern is a window of it moved to start at nought, with the identity of the notes unchanged, so its second round is still round one.
/// </summary>
let ``excerpt from four for four takes the second round and keeps its identity`` () =
    let pattern = Pattern.excerpt (whole 4) (lengthOf 4 1) (Pattern.forever (Pattern.inOrder [ note 'a' 1 1; gap 1 1; note 'b' 2 1 ]) |> good) |> good
    let events = asked (wholeSpan 0 8) pattern
    agree ([ 'a', wholeSpan 0 1, wholeSpan 0 1, true; 'b', wholeSpan 2 4, wholeSpan 2 4, true ], events |> List.map happening)
    agree ([ [ Round 1L; Child 0 ]; [ Round 1L; Child 2 ] ], pathsOf events)
    agree (Finite(lengthOf 4 1), Pattern.extent pattern)

[<Fact>]
/// <summary>
/// An excerpt of a finite pattern takes the middle of it, and one that reaches past the end is refused.
/// </summary>
let ``excerpt of a finite pattern is the middle of it and one beyond the end is refused`` () =
    let pattern = Pattern.excerpt (whole 1) (lengthOf 2 1) (Pattern.inOrder [ note 'a' 1 1; note 'b' 1 1; note 'c' 1 1 ]) |> good
    agree ([ 'b', wholeSpan 0 1, wholeSpan 0 1, true; 'c', wholeSpan 1 2, wholeSpan 1 2, true ], asked (wholeSpan 0 5) pattern |> List.map happening)
    agree (Finite(lengthOf 2 1), Pattern.extent pattern)
    agree (Error ExcerptBeyond, Pattern.excerpt (whole 2) (lengthOf 2 1) (Pattern.inOrder [ note 'a' 1 1; note 'b' 1 1; note 'c' 1 1 ]))
    agree (Error ExcerptBeyond, Pattern.excerpt (whole -1) (lengthOf 2 1) (Pattern.inOrder [ note 'a' 1 1; note 'b' 1 1; note 'c' 1 1 ]))
    agree (Error ExcerptBeyond, Pattern.excerpt (whole 0) (lengthOf 1 1) (Pattern.inOrder<char> []))

[<Fact>]
/// <summary>
/// A note that began before the excerpt keeps its whole, begun before the start, and is a fragment that does not sound.
/// </summary>
let ``excerpt, a note begun before the window keeps its whole and does not sound again`` () =
    let pattern = Pattern.excerpt (whole 1) (lengthOf 1 1) (note 'a' 3 1) |> good
    agree ([ 'a', wholeSpan -1 2, wholeSpan 0 1, false ], asked (wholeSpan 0 4) pattern |> List.map happening)

[<Fact>]
/// <summary>
/// Two different faults of two verbs are not merged: a pattern asked of an excerpt window of no length is empty, and a window past the excerpt is empty.
/// </summary>
let ``excerpt asked past its length or in no length gives nothing`` () =
    let pattern = Pattern.excerpt (whole 1) (lengthOf 2 1) (Pattern.inOrder [ note 'a' 1 1; note 'b' 1 1; note 'c' 1 1 ]) |> good
    agree ([], asked (wholeSpan 2 5) pattern)
    agree ([], asked (wholeSpan 1 1) pattern)

[<Fact>]
/// <summary>
/// A pattern with these nodes in it still has equal builds, hashes alike, and is not equal to one that differs in a node.
/// </summary>
let ``patterns with moving nodes keep equality and hash`` () =
    let build amount = Pattern.turned (whole amount) abAndGap |> good |> Pattern.slipped (rat 1 4) (whole 4) |> good
    agree (build 1, build 1)
    agree ((build 1).GetHashCode(), (build 1).GetHashCode())
    differ (build 1, build 2)
    let gated = Pattern.gated (whole 1) (Some(whole 5)) (noteAndRest 'a')
    agree (gated, Pattern.gated (whole 1) (Some(whole 5)) (noteAndRest 'a'))
    differ (gated, Pattern.gated (whole 1) None (noteAndRest 'a'))

[<Fact>]
/// <summary>
/// Chance later keys on identity, so a turn must not change the identity of any note: the paths and the starts inside the round are those of the pattern before the turn.
/// </summary>
let ``identity is the same before and after a turn, a slip or a shift`` () =
    let identities pattern = asked (wholeSpan 0 4) pattern |> List.map (fun event -> string event.Value + string event.Identity) |> List.sort
    let plain = noteAndRest 'a'
    let cycle = Pattern.inOrder [ note 'a' 1 1; note 'b' 1 1; gap 2 1 ]
    let endless = Pattern.forever cycle |> good
    let turned = Pattern.withinCycle (Pattern.turned (whole 1)) endless |> good
    agree (identities endless, identities turned)
    let shifted = Pattern.shifted (rat 1 2) endless |> good
    agree (identities endless, identities shifted)
    agree (identities plain, identities (Pattern.shifted (rat 1 3) plain |> good))

[<Fact>]
/// <summary>
/// The largest denominator of any whole or part over two hundred random patterns, windows and nests of fit, shift, turn and slip is written to the test's output for the sheet; no bound is claimed.
/// </summary>
let ``the largest denominator over random nested patterns is reported`` () =
    let cases = Gen.sample 200 (Gen.zip (anyRecipes ()) (orderedTimes ()))

    let denominatorsOf (recipe, (a, _, c, _)) =
        let window = Span.make a c |> good

        asked window (build recipe)
        |> List.collect (fun event ->
            let (Span.Bounds(wholeStart, wholeStop)) = event.Whole
            let (Span.Bounds(partStart, partStop)) = event.Part
            [ wholeStart; wholeStop; partStart; partStop ])
        |> List.map (fun (Rational.Fraction(_, denominator)) -> denominator)

    let largest = cases |> Array.toList |> List.collect denominatorsOf |> List.fold max 1I
    System.Console.Out.WriteLine $"largest denominator over 200 random nested patterns: {largest}"
    Assert.True(largest >= 1I)

[<Fact>]
/// <summary>
/// For any pattern, splitting at a multiple of the slip's every, where wholes are cut, still gives the answer of the whole window.
/// </summary>
let ``for any slipped pattern, splitting a window exactly at a multiple of every gives the answer of the whole window`` () =
    let slips =
        gen {
            let! recipe = anyRecipes ()
            let! step = Gen.elements [ 1, 4; 1, 2; 1, 1; 3, 2; 0, 1 ]
            let! every = Gen.elements [ 1; 2; 3; 4 ]
            return recipe, step, every
        }

    let holds (recipe, (stepNumerator, stepDenominator), every) =
        let pattern = Pattern.slipped (rat stepNumerator stepDenominator) (whole every) (build recipe) |> good
        let middle = whole (every * 2)
        let apart = asked (Span.make (whole -3) middle |> good) pattern @ asked (Span.make middle (whole (every * 5)) |> good) pattern
        Pattern.merged apart = Pattern.merged (asked (Span.make (whole -3) (whole (every * 5)) |> good) pattern)

    Check.QuickThrowOnFailure(Prop.forAll (Arb.fromGen slips) holds)

[<Fact>]
/// <summary>
/// For any finite pattern, turning by its whole length, and by nought, gives the same events as the pattern.
/// </summary>
let ``for any finite pattern, a turn by its whole length changes nothing`` () =
    let holds recipe =
        let pattern = build recipe

        match Pattern.extent pattern with
        | Finite(Length.Duration size) ->
            let window = Span.make (whole -2) (whole 12) |> good
            let turnedBy amount = Pattern.turned amount pattern |> good |> asked window
            turnedBy size = asked window pattern && turnedBy Rational.zero = asked window pattern
        | Empty
        | Endless -> true

    Check.QuickThrowOnFailure(Prop.forAll (Arb.fromGen (finiteRecipes 3)) holds)

[<Fact>]
/// <summary>
/// Heard through once, an order that ends in endless music is what comes before it and one round of it; music that ends is left as it is.
/// </summary>
let ``once hears what comes before endless music and one round of it`` () =
    let endless = note 'b' 2 1 |> Pattern.forever |> good
    let ordered = Pattern.inOrder [ note 'a' 3 1; endless ] |> Pattern.once
    agree (Finite(Length.make (whole 5) |> good), Pattern.extent ordered)
    agree ([ 'a'; 'b' ], asked (wholeSpan 0 20) ordered |> List.map _.Value)
    agree (note 'a' 3 1, note 'a' 3 1 |> Pattern.once)

/// <summary>
/// A spot, rounded to thousandths so that a sine that is nearly nought is nought.
/// </summary>
/// <param name="spot">The spot.</param>
/// <returns>How far to the right, in front and above.</returns>
let private rounded spot =
    let near value = System.Math.Round(value * 1000.0) / 1000.0 + 0.0
    near spot.Right, near spot.Front, near spot.Above

/// <summary>
/// A spot from its three distances.
/// </summary>
/// <param name="right">How far to the right.</param>
/// <param name="front">How far in front.</param>
/// <param name="above">How far above.</param>
/// <returns>The spot.</returns>
let private spot right front above = { Right = right; Front = front; Above = above }

/// <summary>
/// The circle a part goes round, a round in some beats.
/// </summary>
/// <param name="beats">The beats of a round.</param>
/// <returns>The way.</returns>
let private circling beats =
    Repeating(Turning(spot 0.0 -0.25 0.0, spot 0.0 1.0 0.0, whole beats))

[<Fact>]
/// <summary>
/// A circle of eight beats is in front at its start, to the right after two, behind after four, to the left after six, and in front again after eight and after eighty.
/// </summary>
let ``a circle goes from the front to the right, behind and to the left`` () =
    let places = [ 0.0; 2.0; 4.0; 6.0; 8.0; 80.0 ] |> List.map (fun gone -> circling 8 |> Voyage.at gone |> rounded)

    agree (
        [ 0.0, 1.0, 0.0; 1.25, -0.25, 0.0; 0.0, -1.5, 0.0; -1.25, -0.25, 0.0; 0.0, 1.0, 0.0; 0.0, 1.0, 0.0 ],
        places
    )

[<Fact>]
/// <summary>
/// A crossing waits at its start before it begins, is half-way at half its time and stays at its end.
/// </summary>
let ``a crossing goes in a straight line and stays where it ends`` () =
    let start, finish = { Right = 0.0; Front = 5.0; Above = 0.0 }, { Right = -1.0; Front = 1.0; Above = 0.5 }
    let places = [ -3.0; 0.0; 8.0; 16.0; 99.0 ] |> List.map (fun gone -> Crossing(start, finish, whole 16) |> Voyage.at gone |> rounded)
    agree ([ 0.0, 5.0, 0.0; 0.0, 5.0, 0.0; -0.5, 3.0, 0.25; -1.0, 1.0, 0.5; -1.0, 1.0, 0.5 ], places)

[<Fact>]
/// <summary>
/// A way made twice as slow is at the same spot at twice the time, and a place stays itself.
/// </summary>
let ``a stretched way takes longer over the same spots`` () =
    let circle = circling 8
    agree (circle |> Voyage.at 3.0 |> rounded, circle |> Voyage.stretched (whole 2) |> Voyage.at 6.0 |> rounded)
    let still = Staying { Right = -1.0; Front = 0.0; Above = 0.0 }
    agree (still, still |> Voyage.stretched (whole 2))

let private left = spot -1.0 0.0 0.0

let private right = spot 1.0 0.0 0.0

[<Fact>]
/// <summary>
/// From left to right a sound passes in front, from right to left too, and from front to back it passes on the right: never nearer than a metre. A way that stays outside that metre is straight.
/// </summary>
let ``a way that would go through the listener goes round`` () =
    let front, back = spot 0.0 1.0 0.0, spot 0.0 -1.0 0.0
    let halfway first second = (first, second) ||> Spot.between 0.5 |> rounded
    agree ([ 0.0, 1.0, 0.0; 0.0, 1.0, 0.0; 1.0, 0.0, 0.0; 1.0, 0.0, 0.0 ], [ halfway left right; halfway right left; halfway front back; halfway back front ])
    agree ((0.0, 3.0, 1.0), halfway (spot -2.0 3.0 0.0) (spot 2.0 3.0 2.0))

    let nearest first second =
        [ 0..100 ]
        |> List.map (fun step -> (first, second) ||> Spot.between (float step / 100.0))
        |> List.map (fun spot -> sqrt (spot.Right * spot.Right + spot.Front * spot.Front))
        |> List.min

    [ left, right; right, front; back, left; spot -3.0 0.2 0.0, spot 4.0 -0.1 0.0 ]
    |> List.iter (fun (first, second) -> Assert.True(nearest first second > 0.999, $"{first} {second}"))

[<Fact>]
/// <summary>
/// Every feel starts and ends where the way does. In the middle a smooth way is half-way, one that speeds up is behind and one that slows down is ahead; one that bounces goes past its end first.
/// </summary>
let ``a feel changes when the spots are reached and not which`` () =
    let far, near = spot 0.0 5.0 0.0, spot 0.0 1.0 0.0
    let front feel gone = (Felt(feel, Crossing(far, near, whole 8)) |> Voyage.at gone |> rounded) |> fun (_, front, _) -> front
    let feels = [ Smooth; SpeedingUp; SlowingDown; Bouncing ]
    agree ([ 5.0; 5.0; 5.0; 5.0 ], feels |> List.map (fun feel -> front feel 0.0))
    agree ([ 1.0; 1.0; 1.0; 1.0 ], feels |> List.map (fun feel -> front feel 8.0))
    agree ([ 3.0; 4.0; 2.0 ], [ Smooth; SpeedingUp; SlowingDown ] |> List.map (fun feel -> front feel 4.0))
    Assert.True(front Bouncing 3.0 < 1.0)

[<Fact>]
/// <summary>
/// Ways follow one another, go backwards and begin again. One that begins again goes on for ever, the others stay at their end.
/// </summary>
let ``ways follow one another, go backwards and begin again`` () =
    let far, near = spot 0.0 5.0 0.0, spot 0.0 1.0 0.0
    let both = Following(Crossing(far, near, whole 4), Crossing(near, spot 0.0 3.0 0.0, whole 2))
    let front voyage gone = voyage |> Voyage.at gone |> rounded |> fun (_, front, _) -> front
    agree (6.0, Voyage.lasting both)
    agree ([ 5.0; 3.0; 1.0; 2.0; 3.0; 3.0 ], [ 0.0; 2.0; 4.0; 5.0; 6.0; 60.0 ] |> List.map (front both))
    agree ([ 3.0; 2.0; 1.0; 3.0; 5.0; 5.0 ], [ 0.0; 1.0; 2.0; 4.0; 6.0; 60.0 ] |> List.map (front (Reversed both)))
    agree ([ 5.0; 3.0; 5.0; 3.0 ], [ 0.0; 2.0; 6.0; 8.0 ] |> List.map (front (Repeating both)))

let private everyKind =
    let there, here = spot -1.5 2.0 0.25, spot 0.0 1.0 0.0
    let crossing = Crossing(there, here, whole 16)

    [ Staying there
      crossing
      circling 8
      Following(crossing, Following(Crossing(here, there, whole 1), Staying here))
      Reversed(Repeating crossing)
      Felt(Smooth, crossing)
      Felt(SpeedingUp, crossing)
      Felt(SlowingDown, Reversed crossing)
      Repeating(Felt(Bouncing, crossing)) ]

[<Fact>]
/// <summary>
/// Whatever a way is, the words it is told in say the same way.
/// </summary>
let ``a way is read again from its words`` () =
    let ways =
        everyKind
        |> List.collect (fun voyage ->
            let way = voyage |> Way.begun 12.5
            [ way; { way with Arrival = Some { From = left; Since = 16.0; Lasting = 0.5 } } ])

    ways |> List.iter (fun way -> agree (Some way, way |> Way.written |> Way.read))

[<Fact>]
/// <summary>
/// With a word lost, doubled or spoilt, the words say another way or nothing, and never throw. With the last word lost they say nothing.
/// </summary>
let ``damaged words of a way never throw`` () =
    everyKind
    |> List.iter (fun voyage ->
        let words = voyage |> Way.begun 0.0 |> Way.written
        agree (None, words |> List.truncate (List.length words - 1) |> Way.read)
        agree (None, words @ [ "0" ] |> Way.read)

        [ 0 .. List.length words - 1 ]
        |> List.iter (fun at ->
            words |> List.removeAt at |> Way.read |> ignore
            words |> List.insertAt at words[at] |> Way.read |> ignore
            agree (None, words |> List.updateAt at "?" |> Way.read)))

    agree ([ None; None; None ], [ []; [ "0" ]; [ "0"; "CROSS"; "0"; "0"; "0"; "0"; "0"; "0"; "0" ] ] |> List.map Way.read)

[<Fact>]
/// <summary>
/// A glide leaves the old spot, passes in front half-way, arrives, and then the way goes on as if there had been none.
/// </summary>
let ``a glide brings a sound from where it was onto its way`` () =
    let way =
        { (Staying right |> Way.begun 0.0) with
            Arrival = Some { From = left; Since = 4.0; Lasting = 2.0 } }

    agree ([ -1.0, 0.0, 0.0; 0.0, 1.0, 0.0; 1.0, 0.0, 0.0; 1.0, 0.0, 0.0 ], [ 4.0; 5.0; 6.0; 40.0 ] |> List.map (fun beat -> way |> Way.at beat |> rounded))
    agree ((false, true), (Way.still way, Staying right |> Way.begun 0.0 |> Way.still))
    agree (way |> Way.at 5.5 |> rounded, way |> Way.later 8.0 |> Way.at 13.5 |> rounded)
