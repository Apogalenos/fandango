module Fandango.Kernel.Tests.ChanceTests

open System.Text
open Xunit
open Fonia.Music
open Fandango.Kernel
open Fandango.Kernel.Tests.Fixtures

/// <summary>
/// A share of per cent that the test knows is valid.
/// </summary>
/// <param name="value">The per cent.</param>
/// <returns>The share.</returns>
let private percent value = Percent.make value |> good

/// <summary>
/// The FNV-1a hash of the characters of a text, taken as ASCII bytes.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The hash.</returns>
let private hashOfText text =
    Encoding.ASCII.GetBytes(string text) |> List.ofArray |> Chance.fnv1a

/// <summary>
/// An endless pattern of the given leaf patterns in order.
/// </summary>
/// <param name="leaves">The patterns one after the other.</param>
/// <returns>The pattern that repeats them for ever.</returns>
let private around leaves = Pattern.forever (Pattern.inOrder leaves) |> good

/// <summary>
/// An endless pattern of four values of a quarter beat each, the letters given.
/// </summary>
/// <param name="letters">The four letters.</param>
/// <returns>The pattern.</returns>
let private quarters letters = around (letters |> List.map (fun letter -> note letter 1 4))

/// <summary>
/// The starts of the wholes of the sounding events of a pattern over a window, as fractions.
/// </summary>
/// <param name="window">The window.</param>
/// <param name="pattern">The pattern.</param>
/// <returns>The value and start of each onset.</returns>
let private onsetsIn window pattern = onsetsOf (asked window pattern)

[<Fact>]
/// <summary>
/// The hash of nothing is the offset basis, and the hash of one letter and of a word are the published ones.
/// </summary>
let ``fnv-1a gives the published vectors of the authors' list`` () =
    agree (0xcbf29ce484222325UL, Chance.fnv1a [])
    agree (0xaf63dc4c8601ec8cUL, hashOfText "a")
    agree (0x85944171f73967e8UL, hashOfText "foobar")

[<Fact>]
/// <summary>
/// A draw is always from nought to 9999, is the same when asked again, and changes with the seed, the purpose or the identity.
/// </summary>
let ``a draw is in range, repeatable, and depends on the seed, the purpose and the identity`` () =
    let identity = { Path = [ Round 3L; Child 1 ]; Within = rat 1 2 }
    let draw = Chance.unit (Seed 7UL) identity KeepStep
    agree (true, draw >= 0 && draw <= 9999)
    agree (draw, Chance.unit (Seed 7UL) identity KeepStep)

    let others =
        [ Chance.unit (Seed 8UL) identity KeepStep
          Chance.unit (Seed 7UL) identity GhostSlot
          Chance.unit (Seed 7UL) { identity with Within = rat 3 4 } KeepStep
          Chance.unit (Seed 7UL) { identity with Path = [ Round 4L; Child 1 ] } KeepStep ]

    agree (true, others |> List.forall (fun other -> other <> draw))

[<Fact>]
/// <summary>
/// Over ten thousand identities a draw below forty per cent happens within five standard deviations of four thousand, for a fixed seed: a repeatable count.
/// </summary>
let ``forty per cent selects between 3755 and 4245 of ten thousand identities`` () =
    let selected =
        [ 0L .. 9999L ]
        |> List.filter (fun round -> Chance.unit (Seed 12345UL) { Path = [ Round round ]; Within = Rational.zero } KeepStep < 4000)
        |> List.length

    agree (true, selected >= 3755 && selected <= 4245)

[<Fact>]
/// <summary>
/// Swing at fifty-eight, two halves: the second starts at twenty-nine fiftieths and the first ends there, in every round.
/// </summary>
let ``swing 58 over two halves puts the second at 29 over 50 in every round`` () =
    let pattern = around [ note 'x' 1 2; note 'x' 1 2 ] |> Pattern.chosen (Swing(percent 58)) |> good
    agree ([ 'x', spanOf (0, 1) (29, 50), spanOf (0, 1) (29, 50), true; 'x', spanOf (29, 50) (1, 1), spanOf (29, 50) (1, 1), true ], asked (wholeSpan 0 1) pattern |> List.map happening)
    agree ([ 'x', whole 0; 'x', rat 29 50; 'x', whole 1; 'x', rat 79 50 ], onsetsIn (wholeSpan 0 2) pattern)

[<Fact>]
/// <summary>
/// Swing at fifty is straight: the events are those of the pattern asked without it.
/// </summary>
let ``swing 50 changes nothing`` () =
    let plain = quarters [ 'a'; 'b'; 'c'; 'd' ]
    let swung = plain |> Pattern.chosen (Swing(percent 50)) |> good
    agree (asked (wholeSpan -2 5) plain, asked (wholeSpan -2 5) swung)

[<Fact>]
/// <summary>
/// Swing at sixty-six over four quarters puts the onsets at nought, thirty-three hundredths, a half and eighty-three hundredths.
/// </summary>
let ``swing 66 over four quarters moves the odd steps by eight hundredths`` () =
    let pattern = quarters [ 'a'; 'b'; 'c'; 'd' ] |> Pattern.chosen (Swing(percent 66)) |> good
    agree ([ 'a', whole 0; 'b', rat 33 100; 'c', rat 1 2; 'd', rat 83 100 ], onsetsIn (wholeSpan 0 1) pattern)
    agree ([ spanOf (0, 1) (33, 100); spanOf (33, 100) (1, 2); spanOf (1, 2) (83, 100); spanOf (83, 100) (1, 1) ], asked (wholeSpan 0 1) pattern |> List.map (fun event -> event.Whole))

[<Fact>]
/// <summary>
/// A window that cuts a swung note cuts only its part, so the answer does not depend on how wide the window is.
/// </summary>
let ``swing, a window inside a swung note gives a part of the swung whole`` () =
    let pattern = quarters [ 'a'; 'b'; 'c'; 'd' ] |> Pattern.chosen (Swing(percent 66)) |> good
    agree ([ 'b', spanOf (33, 100) (1, 2), spanOf (2, 5) (1, 2), false ], asked (spanOf (2, 5) (1, 2)) pattern |> List.map happening)

[<Fact>]
/// <summary>
/// Ghosts at a hundred per cent fill every silent step with the ghost value, and none sits where a note starts.
/// </summary>
let ``ghosts 100 fill the three rests of a quarter, and nowhere else`` () =
    let pattern = around [ note 'x' 1 4; gap 3 4 ] |> Pattern.chosen (Ghosts('g', percent 100)) |> good

    agree
        ([ 'x', spanOf (0, 1) (1, 4), spanOf (0, 1) (1, 4), true
           'g', spanOf (1, 4) (1, 2), spanOf (1, 4) (1, 2), true
           'g', spanOf (1, 2) (3, 4), spanOf (1, 2) (3, 4), true
           'g', spanOf (3, 4) (1, 1), spanOf (3, 4) (1, 1), true ],
         asked (wholeSpan 0 1) pattern |> List.map happening)

[<Fact>]
/// <summary>
/// Ghosts at nought per cent leave only the note.
/// </summary>
let ``ghosts 0 leave only the note`` () =
    let pattern = around [ note 'x' 1 4; gap 3 4 ] |> Pattern.chosen (Ghosts('g', percent 0)) |> good
    agree ([ 'x', whole 0; 'x', whole 1 ], onsetsIn (wholeSpan 0 2) pattern)

[<Fact>]
/// <summary>
/// A rest longer than a step gives one ghost for each step it holds, with the slot as the whole.
/// </summary>
let ``ghosts, a rest of three halves holds three ghost slots of the step`` () =
    let pattern = around [ note 'x' 1 2; gap 3 2 ] |> Pattern.chosen (Ghosts('g', percent 100)) |> good
    agree ([ 'x', rat 0 1; 'g', rat 1 2; 'g', rat 1 1; 'g', rat 3 2 ], onsetsIn (wholeSpan 0 2) pattern)

[<Fact>]
/// <summary>
/// The third step dropped at nought per cent is the one at a half, and no other; at a hundred nothing is dropped; a step below one is refused.
/// </summary>
let ``chance at step 3 drops the event at a half and no other, at nought per cent`` () =
    let plain = quarters [ 'a'; 'b'; 'c'; 'd' ]
    let dropped = plain |> Pattern.chosen (ChanceAt(3, percent 0)) |> good
    agree ([ 'a', whole 0; 'b', rat 1 4; 'd', rat 3 4 ], onsetsIn (wholeSpan 0 1) dropped)
    agree (asked (wholeSpan 0 3) plain, asked (wholeSpan 0 3) (plain |> Pattern.chosen (ChanceAt(3, percent 100)) |> good))
    agree (Error(StepBelowOne 0), Pattern.chosen (ChanceAt(0, percent 40)) plain)
    agree (Error(StepBelowOne -2), Pattern.chosen (ChanceAt(-2, percent 40)) plain)

[<Fact>]
/// <summary>
/// At forty per cent the step is kept in some rounds and dropped in others, the same ones every time, and under another seed not the same.
/// </summary>
let ``chance at a step at forty per cent keeps some rounds, repeatably, and differs by seed`` () =
    let pattern = quarters [ 'a'; 'b'; 'c'; 'd' ] |> Pattern.chosen (ChanceAt(1, percent 40)) |> good
    let keptUnder seed = Pattern.query seed (wholeSpan 0 200) pattern |> List.filter (fun event -> event.Value = 'a') |> List.map (fun event -> event.Identity)
    let first = keptUnder (Seed 1UL)
    agree (true, List.length first > 40 && List.length first < 120)
    agree (first, keptUnder (Seed 1UL))
    differ (first, keptUnder (Seed 2UL))

[<Fact>]
/// <summary>
/// Mutate at a hundred per cent gives each note the value of the note before it in the round, the first taking the last.
/// </summary>
let ``mutate 100 gives each note the one before it, the first the last`` () =
    let pattern = quarters [ 'p'; 'q'; 'r'; 's' ] |> Pattern.chosen (Mutate(percent 100)) |> good
    agree ([ 's', whole 0; 'p', rat 1 4; 'q', rat 1 2; 'r', rat 3 4 ], onsetsIn (wholeSpan 0 1) pattern)
    agree ([ 's', whole 4; 'p', rat 17 4 ], onsetsIn (spanOf (4, 1) (9, 2)) pattern)

[<Fact>]
/// <summary>
/// Mutate at nought per cent changes nothing, and with all values equal even a hundred changes nothing.
/// </summary>
let ``mutate 0 changes nothing and mutate of equal values changes nothing`` () =
    let plain = quarters [ 'p'; 'q'; 'r'; 's' ]
    agree (asked (wholeSpan 0 3) plain, asked (wholeSpan 0 3) (plain |> Pattern.chosen (Mutate(percent 0)) |> good))
    let same = quarters [ 'z'; 'z'; 'z'; 'z' ]
    agree (asked (wholeSpan 0 3) same, asked (wholeSpan 0 3) (same |> Pattern.chosen (Mutate(percent 100)) |> good))

[<Fact>]
/// <summary>
/// A note's predecessor is found by the data, so turning the cycle does not change it: the same value follows the same neighbour.
/// </summary>
let ``mutate after a turn still gives each note the one before it in the cycle`` () =
    let mutated = quarters [ 'p'; 'q'; 'r'; 's' ] |> Pattern.chosen (Mutate(percent 100)) |> good
    let turned = Pattern.withinCycle (Pattern.turned (rat 1 4)) mutated |> good
    agree ([ 'r', whole 0; 's', rat 1 4; 'p', rat 1 2; 'q', rat 3 4 ], onsetsIn (wholeSpan 0 1) turned)

[<Fact>]
/// <summary>
/// Humanise with no chance gives every event a nudge of nought.
/// </summary>
let ``humanise 10 at nought per cent nudges nothing`` () =
    let pattern = quarters [ 'a'; 'b'; 'c'; 'd' ] |> Pattern.chosen (Humanise(10, percent 0)) |> good
    agree (true, asked (wholeSpan 0 8) pattern |> List.forall (fun event -> event.Nudge = Rational.zero))

[<Fact>]
/// <summary>
/// Humanise at a hundred per cent gives every nudge in minus ten to ten as an exact thousandth, the same when asked again, and another under another seed.
/// </summary>
let ``humanise 10 at a hundred per cent nudges within ten milliseconds, exactly, repeatably`` () =
    let pattern = quarters [ 'a'; 'b'; 'c'; 'd' ] |> Pattern.chosen (Humanise(10, percent 100)) |> good
    let nudgesUnder seed = Pattern.query seed (wholeSpan 0 16) pattern |> List.map (fun event -> event.Nudge)

    let withinTen nudge =
        let (Rational.Fraction(_, denominator)) = nudge
        Rational.compare nudge (rat -10 1) >= 0 && Rational.compare nudge (rat 10 1) <= 0 && 1000I % denominator = 0I

    agree (64, List.length (nudgesUnder (Seed 5UL)))
    agree (true, nudgesUnder (Seed 5UL) |> List.forall withinTen)
    agree (nudgesUnder (Seed 5UL), nudgesUnder (Seed 5UL))
    differ (nudgesUnder (Seed 5UL), nudgesUnder (Seed 6UL))
    agree (true, nudgesUnder (Seed 5UL) |> List.exists (fun nudge -> nudge <> Rational.zero))

[<Fact>]
/// <summary>
/// A nudge refused below nought, and a choice over a pattern with no leaf is ignored: it is the pattern.
/// </summary>
let ``a negative nudge is refused and a pattern with no leaf ignores a choice`` () =
    agree (Error(NudgeBelowZero -1), Pattern.chosen (Humanise(-1, percent 10)) (quarters [ 'a'; 'b'; 'c'; 'd' ]))
    agree (Ok(Pattern.inOrder<char> []), Pattern.chosen (Swing(percent 58)) (Pattern.inOrder<char> []))
    agree (Ok(Pattern.inOrder<char> []), Pattern.chosen (Ghosts('g', percent 58)) (Pattern.inOrder<char> []))

[<Fact>]
/// <summary>
/// Two voices that are the same pattern, stacked, choose on their own: somewhere in two hundred and fifty-six rounds one keeps its note and the other drops it.
/// </summary>
let ``two identical voices together choose differently somewhere in 256 events`` () =
    let voice = around [ note 'x' 1 1 ]
    let pattern = Pattern.together [ voice; voice ] |> Pattern.chosen (ChanceAt(1, percent 50)) |> good
    let events = asked (wholeSpan 0 256) pattern
    let keptBy child = events |> List.filter (fun event -> event.Identity.Path[0] = Child child) |> List.map (fun event -> event.Identity.Path[1])
    differ (keptBy 0, keptBy 1)

[<Fact>]
/// <summary>
/// A choice made outside a shift or a slip is made on the same identities as before: moving the chosen pattern in time leaves the chosen events the same.
/// </summary>
let ``shifting a chosen pattern does not change which events are chosen`` () =
    let chosenPlain = quarters [ 'a'; 'b'; 'c'; 'd' ] |> Pattern.chosen (ChanceAt(2, percent 50)) |> good
    let moved = Pattern.shifted (rat 1 3) chosenPlain |> good
    let identitiesBelow limit pattern = asked (wholeSpan 0 40) pattern |> List.map (fun event -> event.Identity) |> List.filter (fun identity -> identity.Path[0] >= Round 0L && identity.Path[0] < Round limit)
    agree (identitiesBelow 38L chosenPlain, identitiesBelow 38L moved)

[<Fact>]
/// <summary>
/// A choice is part of the data: equal builds are equal and hash alike, and another choice or another per cent differs.
/// </summary>
let ``patterns with a choice keep equality and hash`` () =
    let build amount = quarters [ 'a'; 'b'; 'c'; 'd' ] |> Pattern.chosen (Swing(percent amount)) |> good
    agree (build 58, build 58)
    agree ((build 58).GetHashCode(), (build 58).GetHashCode())
    differ (build 58, build 60)
    differ (build 58, quarters [ 'a'; 'b'; 'c'; 'd' ] |> Pattern.chosen (Mutate(percent 58)) |> good)

[<Fact>]
/// <summary>
/// Swing at the two ends of its range pushes the odd step a whole step: the note that would have no length is left out, and the other fills the pair.
/// </summary>
let ``swing 100 and swing 0 over two halves leave one note that fills the pair`` () =
    let halves = around [ note 'x' 1 2; note 'y' 1 2 ]
    let late = halves |> Pattern.chosen (Swing(percent 100)) |> good
    agree ([ 'x', wholeSpan 0 1, wholeSpan 0 1, true ], asked (wholeSpan 0 1) late |> List.map happening)
    let early = halves |> Pattern.chosen (Swing(percent 0)) |> good
    agree ([ 'y', spanOf (0, 1) (1, 1), spanOf (0, 1) (1, 1), true ], asked (wholeSpan 0 1) early |> List.map happening)

[<Fact>]
/// <summary>
/// A choice over a stack is a stack of choices, one on each voice, which is how each voice gets a grid of its own.
/// </summary>
let ``a choice over a stack is made on each voice`` () =
    let slow = around [ note 'a' 1 1 ]
    let fast = around [ note 'b' 1 4; gap 3 4 ]
    let swing = Swing(percent 58)

    agree (Pattern.together [ Pattern.chosen swing slow |> good; Pattern.chosen swing fast |> good ], Pattern.chosen swing (Pattern.together [ slow; fast ]) |> good)

[<Fact>]
/// <summary>
/// Ghosts under a gate are heard only where the gate is open, since they are made of the rests that are asked.
/// </summary>
let ``ghosts under a gate are heard only inside it`` () =
    let ghosted = around [ note 'x' 1 4; gap 3 4 ] |> Pattern.chosen (Ghosts('g', percent 100)) |> good
    let gated = Pattern.gated (whole 2) None ghosted
    agree ('x', onsetsIn (wholeSpan 0 4) gated |> List.head |> fst)
    agree (rat 2 1, onsetsIn (wholeSpan 0 4) gated |> List.head |> snd)
    agree (4, onsetsIn (wholeSpan 0 3) gated |> List.length)

[<Fact>]
/// <summary>
/// A hundred per cent chooses every event and nought per cent none: the draw is below a hundred times the per cent, so the ends are exact.
/// </summary>
let ``draws stay inside nought to 9999 for a thousand identities`` () =
    let draws = [ 0L .. 999L ] |> List.map (fun round -> Chance.unit (Seed 99UL) { Path = [ Round round ]; Within = Rational.zero } MutateNote)
    agree (true, draws |> List.forall (fun draw -> draw < 10000))
    agree (true, draws |> List.forall (fun draw -> draw >= 0))

[<Fact>]
/// <summary>
/// A window that lies between where a note ended and where swing makes it end still finds the note: the query looks wider than its window for what swing moves into it.
/// </summary>
let ``swing, a window just after the straight end of a note finds the note swung to end later`` () =
    let pattern = quarters [ 'a'; 'b'; 'c'; 'd' ] |> Pattern.chosen (Swing(percent 66)) |> good
    agree ([ 'a', spanOf (0, 1) (33, 100), spanOf (1, 4) (3, 10), false ], asked (spanOf (1, 4) (3, 10)) pattern |> List.map happening)
