module Fandango.Reading.Tests.SentenceTests

open Xunit
open Fandango.Reading
open Fandango.Reading.Tests.Fixtures

/// <summary>
/// The sentences of every fault of a text of notes.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The sentences, or nothing when the text has no fault.</returns>
let private sentencesOfNotes text =
    match NotesReader.read text with
    | Ok _ -> []
    | Error faults -> faults |> List.map Fault.sentence

/// <summary>
/// The sentences of every fault of a text of hits.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The sentences, or nothing when the text has no fault.</returns>
let private sentencesOfHits text =
    match HitsReader.read text with
    | Ok _ -> []
    | Error faults -> faults |> List.map Fault.sentence

[<Fact>]
/// <summary>
/// The three faults of a text with three mistakes are three plain sentences, each with its place.
/// </summary>
let ``three mistakes give three sentences with their places`` () =
    let expected =
        [ "h3: no note starts with the letter h at bar 1, step 2, character 4."
          "fz3: z is neither a sharp (s) nor a flat (b) at bar 2, step 2, character 12; did you mean fs3?"
          "a: the octave is missing at bar 2, step 3, character 16; did you mean a3?" ]

    same(expected, sentencesOfNotes "a1 h3 | c2 fz3 a | e2")

[<Fact>]
/// <summary>
/// The shape of the proposal, a token, what is wrong, the place and the nearest spelling, for a note that Fonia does not name.
/// </summary>
let ``es3 says that no note is spelled es and offers f3`` () =
    same([ "es3: no note is spelled es at bar 1, step 1, character 1; did you mean f3?" ], sentencesOfNotes "es3")

[<Fact>]
/// <summary>
/// A note out of range says so and offers the highest octave that fits.
/// </summary>
let ``gs9 says it is out of range and offers gs8`` () =
    same([ "gs9: the note is out of range at bar 1, step 1, character 1; did you mean gs8?" ], sentencesOfNotes "gs9")

[<Fact>]
/// <summary>
/// A capital letter is an unknown letter, with the small one near it.
/// </summary>
let ``a capital letter is near the small one in its sentence`` () =
    same([ "Cs4: no note starts with the letter C at bar 1, step 1, character 1; did you mean cs4?" ], sentencesOfNotes "Cs4")

[<Fact>]
/// <summary>
/// A mark that is not one of the three is named, and the note without it is offered.
/// </summary>
let ``an unknown mark is named and the note without it is offered`` () =
    same([ "a1?: ? is not a mark of a note (!, ^ or ~) at bar 1, step 1, character 1; did you mean a1?" ], sentencesOfNotes "a1?")

[<Fact>]
/// <summary>
/// A mark with no note is a sentence with no suggestion.
/// </summary>
let ``a mark with no note says so`` () =
    same([ "!a1: the mark ! has no note before it at bar 1, step 1, character 1." ], sentencesOfNotes "!a1")

[<Fact>]
/// <summary>
/// A hit in a text of notes says which text holds what.
/// </summary>
let ``a hit in a text of notes says what a text of notes holds`` () =
    same([ "x: x is a hit, and a text of notes holds notes and dots only at bar 1, step 1, character 1." ], sentencesOfNotes "x")

[<Fact>]
/// <summary>
/// A character of neither text says so.
/// </summary>
let ``a stray character says it belongs to neither text`` () =
    same([ "?: ? belongs to neither a text of notes nor a text of hits at bar 1, step 2, character 4." ], sentencesOfNotes "a1 ?")

[<Fact>]
/// <summary>
/// An empty text is a sentence of its own, with a capital letter and no token.
/// </summary>
let ``an empty text is a sentence of its own`` () =
    same([ "The text is empty at bar 1, step 1, character 1." ], sentencesOfNotes "")

[<Fact>]
/// <summary>
/// An empty bar is a sentence of its own, at the divider that ends it.
/// </summary>
let ``an empty bar is a sentence of its own`` () =
    same([ "The bar is empty at bar 2, step 1, character 6." ], sentencesOfNotes "a1 | | c2")

[<Fact>]
/// <summary>
/// A note in a text of hits says which text holds what.
/// </summary>
let ``a note in a text of hits says what a text of hits holds`` () =
    same([ "a1: a belongs to a text of notes, and a text of hits holds x and dots only at bar 1, step 1, character 1." ], sentencesOfHits "a1")

[<Fact>]
/// <summary>
/// A capital X in a text of hits offers the small x.
/// </summary>
let ``a capital x in hits is near the small x in its sentence`` () =
    same([ "X: X belongs to neither a text of notes nor a text of hits at bar 1, step 1, character 1; did you mean x?" ], sentencesOfHits "X")

[<Fact>]
/// <summary>
/// Every sentence ends with a full stop or a question mark and names the bar, the step and the character, whatever the kind of fault.
/// </summary>
let ``every sentence ends properly and gives its place`` () =
    let texts = [ ""; "|"; "h3 es3 fz3 a gs9 a1? !a1 x ? A3 .." ]

    for sentence in (texts |> List.collect sentencesOfNotes) @ (sentencesOfHits "a1 xo X x!" ) do
        Assert.True(sentence.EndsWith "." || sentence.EndsWith "?", sentence)
        Assert.Contains(" at bar ", sentence)
        Assert.Contains(", step ", sentence)
        Assert.Contains(", character ", sentence)
