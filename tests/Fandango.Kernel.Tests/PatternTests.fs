module Fandango.Kernel.Tests.PatternTests

open Xunit
open Fandango.Kernel
open Fandango.Kernel.Tests.Fixtures

/// <summary>
/// A note, a rest and a longer note, built from the makers.
/// </summary>
/// <param name="first">The letter of the first note.</param>
/// <param name="last">The letter of the last note.</param>
/// <returns>The pattern of the first for one beat, then a rest of one beat, then the last for two beats.</returns>
let private abOverFour first last =
    Pattern.inOrder [ note first 1 1; gap 1 1; note last 2 1 ]

[<Fact>]
/// <summary>
/// A note, a rest and a longer note ask out as two events whose wholes are where the data puts them.
/// </summary>
let ``in order, two notes with a rest between sound at nought and at two`` () =
    let pattern = abOverFour 'a' 'b'
    let expected = [ 'a', wholeSpan 0 1, wholeSpan 0 1, true; 'b', wholeSpan 2 4, wholeSpan 2 4, true ]
    agree (expected, asked (wholeSpan 0 4) pattern |> List.map happening)

[<Fact>]
/// <summary>
/// A window in the middle of a long note gives the note's fragment, which does not sound again.
/// </summary>
let ``in order, a window inside a long note gives a fragment that is not an onset`` () =
    let pattern = abOverFour 'a' 'b'
    agree ([ 'b', wholeSpan 2 4, wholeSpan 3 4, false ], asked (wholeSpan 3 4) pattern |> List.map happening)

[<Fact>]
/// <summary>
/// A window over the rest, a window of no length and a window past the end are all empty, and the extent is the sum of the lengths.
/// </summary>
let ``in order, a rest, an empty window and a window past the end ask nothing`` () =
    let pattern = abOverFour 'a' 'b'
    agree ([], asked (wholeSpan 1 2) pattern)
    agree ([], asked (wholeSpan 2 2) pattern)
    agree ([], asked (wholeSpan 4 8) pattern)
    agree (Finite(lengthOf 4 1), Pattern.extent pattern)

[<Fact>]
/// <summary>
/// Two notes together start at the same time, the first listed first, and a window cuts only the part.
/// </summary>
let ``together, two notes start at nought in the order they were listed`` () =
    let pattern = Pattern.together [ note 'a' 2 1; note 'b' 1 1 ]
    agree ([ 'a', wholeSpan 0 2, wholeSpan 0 2, true; 'b', wholeSpan 0 1, wholeSpan 0 1, true ], asked (wholeSpan 0 2) pattern |> List.map happening)
    agree ([ 'a', wholeSpan 0 2, wholeSpan 1 2, false ], asked (wholeSpan 1 2) pattern |> List.map happening)
    agree (Finite(lengthOf 2 1), Pattern.extent pattern)

[<Fact>]
/// <summary>
/// An endless pattern of a note and a rest sounds on every other beat, one round after another, whose numbers are in the path.
/// </summary>
let ``forever, a note and a rest sound at nought, two and four, in rounds nought, one and two`` () =
    let pattern = Pattern.forever (Pattern.inOrder [ note 'a' 1 1; gap 1 1 ]) |> good
    let events = asked (wholeSpan 0 5) pattern
    agree ([ 'a', wholeSpan 0 1, wholeSpan 0 1, true; 'a', wholeSpan 2 3, wholeSpan 2 3, true; 'a', wholeSpan 4 5, wholeSpan 4 5, true ], events |> List.map happening)
    agree ([ [ Round 0L; Child 0 ]; [ Round 1L; Child 0 ]; [ Round 2L; Child 0 ] ], pathsOf events)
    agree (Endless, Pattern.extent pattern)

[<Fact>]
/// <summary>
/// Endless goes both ways: before nought the rounds are numbered below nought.
/// </summary>
let ``forever, before nought the rounds are negative`` () =
    let pattern = Pattern.forever (Pattern.inOrder [ note 'a' 1 1; gap 1 1 ]) |> good
    let events = asked (wholeSpan -2 0) pattern
    agree ([ 'a', wholeSpan -2 -1, wholeSpan -2 -1, true ], events |> List.map happening)
    agree ([ [ Round -1L; Child 0 ] ], pathsOf events)

[<Fact>]
/// <summary>
/// The window that ends exactly on a cycle boundary does not include the onset there, and a window over the rest is empty.
/// </summary>
let ``forever, a window ending exactly where a round begins leaves that round out`` () =
    let pattern = Pattern.forever (Pattern.inOrder [ note 'a' 1 1; gap 1 1 ]) |> good
    agree ([ 'a', wholeSpan 0 1, wholeSpan 0 1, true ], asked (wholeSpan 0 2) pattern |> List.map happening)
    agree ([], asked (wholeSpan 3 4) pattern)

[<Fact>]
/// <summary>
/// Three halves of the pattern fitted into three beats stretch it: each note takes a beat and a half.
/// </summary>
let ``fitted, two notes in three beats start at nought and at three halves`` () =
    let pattern = Pattern.fitted (lengthOf 3 1) (Pattern.inOrder [ note 'a' 1 1; note 'b' 1 1 ]) |> good
    agree ([ 'a', spanOf (0, 1) (3, 2), spanOf (0, 1) (3, 2), true; 'b', spanOf (3, 2) (3, 1), spanOf (3, 2) (3, 1), true ], asked (wholeSpan 0 3) pattern |> List.map happening)
    agree (Finite(lengthOf 3 1), Pattern.extent pattern)

[<Fact>]
/// <summary>
/// A window across the stretched notes cuts the first and keeps the second whole in its part.
/// </summary>
let ``fitted, a window from one to two cuts the first note and starts the second`` () =
    let pattern = Pattern.fitted (lengthOf 3 1) (Pattern.inOrder [ note 'a' 1 1; note 'b' 1 1 ]) |> good

    agree (
        [ 'a', spanOf (0, 1) (3, 2), spanOf (1, 1) (3, 2), false; 'b', spanOf (3, 2) (3, 1), spanOf (3, 2) (2, 1), true ],
        asked (wholeSpan 1 2) pattern |> List.map happening
    )

[<Fact>]
/// <summary>
/// Three notes fitted in four beats each take four thirds of a beat, so they start at nought, four thirds and eight thirds.
/// </summary>
let ``fitted, three notes in four beats start a third of the way apart`` () =
    let pattern = Pattern.fitted (lengthOf 4 1) (Pattern.inOrder [ note 'x' 1 1; note 'y' 1 1; note 'z' 1 1 ]) |> good
    let events = asked (wholeSpan 0 4) pattern |> List.map happening
    agree ([ 'x', spanOf (0, 1) (4, 3), spanOf (0, 1) (4, 3), true; 'y', spanOf (4, 3) (8, 3), spanOf (4, 3) (8, 3), true; 'z', spanOf (8, 3) (4, 1), spanOf (8, 3) (4, 1), true ], events)

[<Fact>]
/// <summary>
/// Shifting an endless pattern by half a beat moves every event half a beat later, and it is a phase shift: nothing is lost before it.
/// </summary>
let ``shifted, an endless pattern moved half a beat later has no gap at the start`` () =
    let pattern = Pattern.shifted (rat 1 2) (Pattern.forever (Pattern.inOrder [ note 'a' 1 1; gap 1 1 ]) |> good) |> good
    agree ([ 'a', spanOf (1, 2) (3, 2), spanOf (1, 2) (1, 1), true ], asked (wholeSpan 0 1) pattern |> List.map happening)
    agree ([], asked (spanOf (0, 1) (1, 2)) pattern)
    agree ([ 'a', spanOf (-3, 2) (-1, 2), spanOf (-1, 1) (-1, 2), false ], asked (wholeSpan -1 0) pattern |> List.map happening)

[<Fact>]
/// <summary>
/// Shifting a finite pattern makes it start later, with silence before it, and a shift below nought of a finite pattern is refused.
/// </summary>
let ``shifted, a finite note moved three beats later starts at three and moving it earlier is refused`` () =
    let pattern = Pattern.shifted (whole 3) (note 'a' 1 1) |> good
    agree ([], asked (wholeSpan 0 3) pattern)
    agree ([ 'a', wholeSpan 3 4, wholeSpan 3 4, true ], asked (wholeSpan 3 4) pattern |> List.map happening)
    agree (Finite(lengthOf 4 1), Pattern.extent pattern)
    agree (Error ShiftBeforeZero, Pattern.shifted (whole -1) (note 'a' 1 1))

[<Fact>]
/// <summary>
/// A pattern repeated three times is three rounds one after the other, with the round in the path, and nothing after the third.
/// </summary>
let ``repeated, a note three times sounds at nought, one and two in rounds nought to two`` () =
    let pattern = Pattern.repeated (Count.make 3 |> good) (note 'a' 1 1) |> good
    let events = asked (wholeSpan 0 9) pattern
    agree ([ 'a', wholeSpan 0 1; 'a', wholeSpan 1 2; 'a', wholeSpan 2 3 ], events |> List.map (fun event -> event.Value, event.Whole))
    agree ([ [ Round 0L ]; [ Round 1L ]; [ Round 2L ] ], pathsOf events)
    agree ([], asked (wholeSpan 3 9) pattern)
    agree (Finite(lengthOf 3 1), Pattern.extent pattern)

[<Fact>]
/// <summary>
/// The last round of a repeat is asked on its own, and the window that starts where it ends asks nothing.
/// </summary>
let ``repeated, the first and the last round are reached one at a time`` () =
    let pattern = Pattern.repeated (Count.make 3 |> good) (note 'a' 1 1) |> good
    agree ([ [ Round 2L ] ], asked (wholeSpan 2 3) pattern |> pathsOf)
    agree ([], asked (wholeSpan 3 4) pattern)
    agree ([ [ Round 0L ] ], asked (wholeSpan 0 1) pattern |> pathsOf)

[<Fact>]
/// <summary>
/// A pattern of a note and a rest repeated three times sounds at nought, two and four.
/// </summary>
let ``repeated, a note and a rest three times sound at nought, two and four`` () =
    let pattern = Pattern.repeated (Count.make 3 |> good) (Pattern.inOrder [ note 'a' 1 1; gap 1 1 ]) |> good
    agree ([ 'a', whole 0; 'a', whole 2; 'a', whole 4 ], onsetsOf (asked (wholeSpan 0 9) pattern))

[<Fact>]
/// <summary>
/// The grid of a pattern is the greatest length that divides every leaf, found from the data and scaled through a fit.
/// </summary>
let ``grid, the natural step is the gcd of the lengths of the leaves`` () =
    agree (Some(lengthOf 1 2), Pattern.grid (Pattern.inOrder [ note 'a' 1 2; gap 3 2 ]))
    agree (Some(lengthOf 3 2), Pattern.grid (Pattern.fitted (lengthOf 3 1) (Pattern.inOrder [ note 'a' 1 1; note 'b' 1 1 ]) |> good))
    agree (Some(lengthOf 1 6), Pattern.grid (Pattern.together [ note 'a' 1 2; note 'b' 1 3 ]))
    agree (None, Pattern.grid (Pattern.inOrder<char> []))

[<Fact>]
/// <summary>
/// The empty pattern asks nothing anywhere, has no extent and no grid, and cannot be repeated for ever.
/// </summary>
let ``the empty pattern asks nothing and has no length`` () =
    let nothing = Pattern.inOrder<char> []
    agree ([], asked (wholeSpan -5 5) nothing)
    agree (Empty, Pattern.extent nothing)
    agree (Error NoLength, Pattern.forever nothing)
    agree (nothing, Pattern.together<char> [])
    agree (Ok nothing, Pattern.shifted (whole 2) nothing)

[<Fact>]
/// <summary>
/// One event, asked in a window of any size round it, is one event; a negative window asks the negative rounds.
/// </summary>
let ``one note is one event and a negative window is asked like any other`` () =
    agree ([ 'a', wholeSpan 0 1, wholeSpan 0 1, true ], asked (wholeSpan -3 7) (note 'a' 1 1) |> List.map happening)
    agree ([], asked (wholeSpan -3 0) (note 'a' 1 1))

[<Fact>]
/// <summary>
/// The makers keep the tree flat: an in-order inside an in-order, a one-element list and the empty parts disappear, and the
/// result is the same pattern as when written flat.
/// </summary>
let ``the makers flatten nested lists and drop empty parts`` () =
    let flat = Pattern.inOrder [ note 'a' 1 1; note 'b' 1 1; note 'c' 1 1 ]
    agree (flat, Pattern.inOrder [ note 'a' 1 1; Pattern.inOrder [ note 'b' 1 1; note 'c' 1 1 ] ])
    agree (flat, Pattern.inOrder [ Pattern.inOrder []; note 'a' 1 1; note 'b' 1 1; Pattern.together []; note 'c' 1 1 ])
    agree (note 'a' 1 1, Pattern.inOrder [ note 'a' 1 1 ])
    agree (note 'a' 1 1, Pattern.together [ note 'a' 1 1 ])
    agree (Pattern.together [ note 'a' 1 1; note 'b' 1 1; note 'c' 1 1 ], Pattern.together [ note 'a' 1 1; Pattern.together [ note 'b' 1 1; note 'c' 1 1 ] ])

[<Fact>]
/// <summary>
/// A shift of nothing changes nothing, shifts add up, and a pattern fitted twice is fitted once to the last length.
/// </summary>
let ``the makers collapse a shift of nothing, two shifts and two fits`` () =
    let one = note 'a' 1 1
    agree (Ok one, Pattern.shifted (whole 0) one)
    agree (Pattern.shifted (whole 3) one, Pattern.shifted (whole 1) one |> good |> Pattern.shifted (whole 2))
    agree (Pattern.fitted (lengthOf 3 1) one, Pattern.fitted (lengthOf 2 1) one |> good |> Pattern.fitted (lengthOf 3 1))

[<Fact>]
/// <summary>
/// An endless pattern cannot be fitted, repeated or made to repeat for ever, and an in-order stops at the first endless child.
/// </summary>
let ``the makers refuse an endless pattern where a length is needed`` () =
    let endless = Pattern.forever (note 'a' 1 1) |> good
    agree (Error EndlessPattern, Pattern.fitted (lengthOf 2 1) endless)
    agree (Error EndlessPattern, Pattern.repeated (Count.make 2 |> good) endless)
    agree (Error EndlessPattern, Pattern.forever endless)
    agree (Pattern.inOrder [ note 'b' 1 1; endless ], Pattern.inOrder [ note 'b' 1 1; endless; note 'c' 1 1 ])
    agree (Endless, Pattern.extent (Pattern.inOrder [ note 'b' 1 1; endless ]))
    agree ([ 'b', whole 0; 'a', whole 1; 'a', whole 2 ], onsetsOf (asked (wholeSpan 0 3) (Pattern.inOrder [ note 'b' 1 1; endless ])))

[<Fact>]
/// <summary>
/// Two patterns built separately from the same pieces are equal and have the same hash, and one different value makes them different.
/// </summary>
let ``two builds of one pattern are equal and hash alike`` () =
    let build letter = Pattern.together [ Pattern.forever (Pattern.inOrder [ note letter 1 1; gap 1 2 ]) |> good; Pattern.shifted (rat 1 3) (note 'z' 1 4) |> good ]
    agree (build 'a', build 'a')
    agree ((build 'a').GetHashCode(), (build 'a').GetHashCode())
    differ (build 'a', build 'b')
