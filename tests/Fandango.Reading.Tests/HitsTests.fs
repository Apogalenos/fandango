module Fandango.Reading.Tests.HitsTests

open Xunit
open FsCheck
open FsCheck.FSharp
open Fandango.Reading
open Fandango.Reading.Tests.Fixtures

/// <summary>
/// What each step of a text of hits with one bar means, with the places left out.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The subdivisions of the steps of the first bar.</returns>
let private firstBar text =
    good (HitsReader.read text) |> meanings |> List.head

/// <summary>
/// The steps of a bar of one-hit or one-gap steps, written out by hand.
/// </summary>
/// <param name="pattern">One letter for each step: x for a hit and a dot for nothing.</param>
/// <returns>The meanings.</returns>
let private oneEach pattern =
    pattern |> Seq.map (fun letter -> match letter with | 'x' -> [ Hit ] | _ -> [ Gap ]) |> List.ofSeq

[<Fact>]
/// <summary>
/// Four hits on four steps, with their places counted by hand.
/// </summary>
let ``x x x x reads to four steps of one hit`` () =
    let expected =
        [ barOf
              1
              [ stepOf 1 1 1 "x" [ Hit ]
                stepOf 1 2 3 "x" [ Hit ]
                stepOf 1 3 5 "x" [ Hit ]
                stepOf 1 4 7 "x" [ Hit ] ] ]

    same(Ok expected, HitsReader.read "x x x x")

[<Fact>]
/// <summary>
/// The clap of the approved lines: nothing, a hit, nothing, a hit.
/// </summary>
let ``dot x dot x reads to two gaps and two hits`` () =
    let expected =
        [ barOf
              1
              [ stepOf 1 1 1 "." [ Gap ]
                stepOf 1 2 3 "x" [ Hit ]
                stepOf 1 3 5 "." [ Gap ]
                stepOf 1 4 7 "x" [ Hit ] ] ]

    same(Ok expected, HitsReader.read ". x . x")

[<Fact>]
/// <summary>
/// The open hat of the approved lines.
/// </summary>
let ``the open hat reads to eight steps`` () =
    same(oneEach ".x.x.x.x", firstBar ". x . x . x . x")

[<Fact>]
/// <summary>
/// The closed hat of the approved lines.
/// </summary>
let ``the closed hat reads to sixteen steps`` () =
    same(oneEach "xx.xxx.xxx.xxx.x" |> List.length, 16)
    same(oneEach "xx.xxx.xxx.xxx.x", firstBar "x x . x x x . x x x . x x x . x")

[<Fact>]
/// <summary>
/// Letters written together share one step: a roll of four hits in the last step.
/// </summary>
let ``three dots then xxxx reads to a roll of four hits in the last step`` () =
    same([ [ Gap ]; [ Gap ]; [ Gap ]; [ Hit; Hit; Hit; Hit ] ], firstBar ". . . xxxx")

[<Fact>]
/// <summary>
/// The stabs of the approved lines: sixteen steps with a hit on the fourth and on the eleventh.
/// </summary>
let ``the stabs read to sixteen steps with two hits`` () =
    same(oneEach "...x......x.....", firstBar ". . . x . . . . . . x . . . . .")

[<Fact>]
/// <summary>
/// Hits and nothing may be mixed in a step: the step is shared equally by what is written.
/// </summary>
let ``x dot x dot together read to four subdivisions of one step`` () =
    same([ [ Hit; Gap; Hit; Gap ] ], firstBar "x.x.")

[<Fact>]
/// <summary>
/// The rhythm of the approved lines, written with its dots.
/// </summary>
let ``x dot x dot with spaces reads to four steps`` () =
    same(oneEach "x.x.", firstBar "x . x .")

[<Fact>]
/// <summary>
/// A single dot written alone is one step of nothing, and a lone x one step of one hit.
/// </summary>
let ``a lone dot and a lone x are one step each`` () =
    same([ [ Gap ] ], firstBar ".")
    same([ [ Hit ] ], firstBar "x")

[<Fact>]
/// <summary>
/// Bars are separated by a divider and may differ in length; steps of different widths live side by side.
/// </summary>
let ``bars of different lengths each keep their own steps`` () =
    let expected = [ [ [ Hit ]; [ Gap ] ]; [ [ Hit; Hit ] ]; [ [ Gap ]; [ Gap ]; [ Hit ] ] ]
    same(expected, good (HitsReader.read "x . | xx | . . x") |> meanings)

[<Fact>]
/// <summary>
/// A divider needs no blanks, and the second bar's place counts the characters before it.
/// </summary>
let ``a divider without spaces separates the bars and keeps the places`` () =
    let bars = good (HitsReader.read "x.|.x")
    same([ 1; 4 ], bars |> List.collect _.Steps |> List.map _.Place.Character)
    same([ 1; 2 ], bars |> List.collect _.Steps |> List.map _.Place.Bar)

[<Fact>]
/// <summary>
/// Blanks before, after and between steps change nothing but the characters where the tokens start.
/// </summary>
let ``leading, trailing and repeated spaces are ignored`` () =
    let steps = good (HitsReader.read "  x   .  xx  ") |> List.head |> _.Steps
    same([ 3; 7; 10 ], steps |> List.map _.Place.Character)
    same([ [ Hit ]; [ Gap ]; [ Hit; Hit ] ], steps |> List.map _.Reading)

[<Fact>]
/// <summary>
/// An empty text is one fault at the first character.
/// </summary>
let ``an empty text of hits is a fault`` () =
    same(Error [ faultOf 1 1 1 "" EmptyText None ], HitsReader.read "")

[<Fact>]
/// <summary>
/// A bar with nothing in it is a fault at the divider that ends it.
/// </summary>
let ``an empty bar of hits is a fault`` () =
    same(Error [ faultOf 2 1 7 "|" EmptyBar None ], HitsReader.read "x x | | x")

[<Fact>]
/// <summary>
/// A note in a text of hits is a fault that names the sign, with no spelling near it.
/// </summary>
let ``a note in a text of hits is a note sign in hits`` () =
    same(Error [ faultOf 1 1 1 "a1" (NoteSignInHits 'a') None ], HitsReader.read "a1")

[<Fact>]
/// <summary>
/// A mark after a hit is a note's mark, and a fault in a text of hits.
/// </summary>
let ``an accent after a hit is a note sign in hits`` () =
    same(Error [ faultOf 1 2 3 "x!" (NoteSignInHits '!') None ], HitsReader.read "x x! x")

[<Fact>]
/// <summary>
/// A digit and each mark of a note are signs of the text of notes.
/// </summary>
let ``digits and the three marks are note signs in hits`` () =
    let kinds = HitsReader.read "x1 x^ x~" |> Result.mapError (List.map _.Kind)
    same(Error [ NoteSignInHits '1'; NoteSignInHits '^'; NoteSignInHits '~' ], kinds)

[<Fact>]
/// <summary>
/// A letter that is in neither text is a stray character.
/// </summary>
let ``a letter that is in neither text is a stray character`` () =
    same(Error [ faultOf 1 1 1 "xo" (StrayCharacter 'o') None ], HitsReader.read "xo")

[<Fact>]
/// <summary>
/// A capital X is not an approved sign: it is stray, and the nearest spelling is the small letter.
/// </summary>
let ``a capital x is near a small x`` () =
    same(Error [ faultOf 1 2 3 "x.X." (StrayCharacter 'X') (Some "x.x.") ], HitsReader.read "x x.X.")

[<Fact>]
/// <summary>
/// A text with three mistakes gives exactly three faults, each with its bar, step and character.
/// </summary>
let ``a text of hits with three mistakes gives three faults with their places`` () =
    let expected =
        [ faultOf 1 3 5 "q" (StrayCharacter 'q') None
          faultOf 2 1 11 "c3" (NoteSignInHits 'c') None
          faultOf 2 3 16 "X" (StrayCharacter 'X') (Some "x") ]

    same(Error expected, HitsReader.read "x . q x | c3 . X | x")

[<Fact>]
/// <summary>
/// A token with a note's sign and a stray letter is one fault: the first character that is wrong.
/// </summary>
let ``a token with two wrong characters is one fault`` () =
    same(Error 1, HitsReader.read "x1?" |> Result.mapError List.length)

[<Fact>]
/// <summary>
/// A text of notes is not a text of hits: every note step is a fault, but the rests are steps of nothing in both.
/// </summary>
let ``a text of notes read as hits has a fault for each note`` () =
    let places = HitsReader.read "a1 . c2" |> Result.mapError (List.map _.Place.Character)
    same(Error [ 1; 6 ], places)

[<Fact>]
/// <summary>
/// A nearest spelling is offered only if the reader itself accepts it.
/// </summary>
let ``every nearest spelling offered in hits reads without a fault`` () =
    for text in [ "X"; "x.X."; "XX" ] do
        match HitsReader.read text with
        | Error [ { Nearest = Some nearest } ] -> Assert.True(Result.isOk (HitsReader.read nearest), $"{text} offers {nearest}")
        | other -> Assert.Fail $"{text} gave {other}"

[<Fact>]
/// <summary>
/// Reading is a pure function: the same text read twice gives the same answer.
/// </summary>
let ``reading the same text of hits twice gives the same answer`` () =
    for text in [ "x x . x"; ". . . xxxx"; "x | | q"; "" ] do
        same(HitsReader.read text, HitsReader.read text)

/// <summary>
/// Generates a valid token of a text of hits: a run of x and dots.
/// </summary>
/// <returns>The generator.</returns>
let private anyHitToken () =
    Gen.nonEmptyListOf (Gen.elements [ 'x'; '.' ]) |> Gen.map (List.truncate 6 >> List.map string >> String.concat "")

[<Fact>]
/// <summary>
/// Joining two valid bars with a divider reads to the two bars read alone, in order.
/// </summary>
let ``two valid bars of hits joined with a divider read to the two bars`` () =
    let property (first, second) =
        let write tokens = String.concat " " tokens
        let alone text = good (HitsReader.read text) |> meanings
        alone $"{write first} | {write second}" = alone (write first) @ alone (write second)

    let pair = Gen.zip (Gen.nonEmptyListOf (anyHitToken ())) (Gen.nonEmptyListOf (anyHitToken ()))
    Check.One(Config.QuickThrowOnFailure.WithMaxTest 200, Prop.forAll (Arb.fromGen pair) property)

[<Fact>]
/// <summary>
/// The number of steps read is the number of tokens, and each step's token is found in the text where its place says.
/// </summary>
let ``steps of hits read equal tokens written and each stands where its place says`` () =
    let property bars =
        let text = bars |> List.map (String.concat " ") |> String.concat " | "
        let steps = good (HitsReader.read text) |> List.collect _.Steps

        List.length steps = tokensIn text
        && steps |> List.forall (fun step -> text.Substring(step.Place.Character - 1, String.length step.Token) = step.Token)
        && steps |> List.forall (fun step -> List.length step.Reading = String.length step.Token)

    let bars = Gen.nonEmptyListOf (Gen.nonEmptyListOf (anyHitToken ()))
    Check.One(Config.QuickThrowOnFailure.WithMaxTest 200, Prop.forAll (Arb.fromGen bars) property)

[<Fact>]
/// <summary>
/// A text of ten thousand steps reads without overflowing the stack, and gives ten thousand steps.
/// </summary>
let ``a text of ten thousand hit steps reads without overflowing the stack`` () =
    let text = String.replicate 2499 "x . xx x | " + "x . xx x"
    same(10000, good (HitsReader.read text) |> List.collect _.Steps |> List.length)
