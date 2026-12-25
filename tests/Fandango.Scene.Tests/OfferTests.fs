module Fandango.Scene.Tests.OfferTests

open Xunit
open Fandango.Reading
open Fandango.Scene

/// <summary>
/// A cursor at the end of the first line.
/// </summary>
/// <param name="column">How many characters along the line.</param>
/// <returns>The cursor.</returns>
let private at column = { Line = 0; Column = column }

/// <summary>
/// The offers for a token in a text of notes, the cursor at its end.
/// </summary>
/// <param name="typed">The token.</param>
/// <returns>The offers.</returns>
let private notes typed =
    [ typed ] |> Offer.complete NoteText (at typed.Length)

/// <summary>
/// The offers for a token in a text of hits, the cursor at its end.
/// </summary>
/// <param name="typed">The token.</param>
/// <returns>The offers.</returns>
let private hits typed =
    [ typed ] |> Offer.complete HitText (at typed.Length)

/// <summary>
/// The text an offer inserts once each hole is filled with its example.
/// </summary>
/// <param name="offer">The offer.</param>
/// <returns>The filled text.</returns>
let private filled offer =
    offer.Holes
    |> List.fold
        (fun text hole ->
            let written = string text
            written.Substring(0, hole.At) + hole.Text + written.Substring(hole.At + String.length hole.Text))
        offer.Insert

[<Fact>]
/// <summary>
/// After a, the offers are notes that start with a, and the first is the octave the reader supplies.
/// </summary>
let ``after a the offers begin with the notes that start with a`` () =
    let offered = notes "a"
    Assert.NotEmpty offered
    Assert.Equal("a3", offered[0].Insert)
    Assert.True(offered |> List.forall (fun offer -> offer.Insert.StartsWith "a"))

[<Fact>]
/// <summary>
/// cs3 is one of the offers after c.
/// </summary>
let ``cs3 is among the offers after c`` () =
    Assert.Contains(notes "c", fun offer -> offer.Insert = "cs3")

[<Fact>]
/// <summary>
/// A prefix keeps only the spellings that start with it.
/// </summary>
let ``a prefix keeps only the spellings that start with it`` () =
    let offered = notes "cs"
    Assert.Contains(offered, fun offer -> offer.Insert = "cs3")
    Assert.DoesNotContain(offered, fun offer -> offer.Insert = "c3")
    Assert.DoesNotContain(offered, fun offer -> offer.Insert = "d3")

[<Fact>]
/// <summary>
/// h starts no note, and the reader names no nearest spelling, so none is invented.
/// </summary>
let ``h offers no note and the reader names no nearest spelling`` () =
    match NotesReader.read "h" with
    | Error [ fault ] -> Assert.Equal(None, fault.Nearest)
    | other -> failwith $"h was not the one fault the reader gives: {other}"

    Assert.Empty(notes "h")

[<Fact>]
/// <summary>
/// A token the reader refuses offers the nearest spelling the reader names, first.
/// </summary>
let ``a refused token offers the reader's nearest spelling first`` () =
    match NotesReader.read "fz3" with
    | Error [ fault ] -> Assert.Equal(Some "fs3", fault.Nearest)
    | other -> failwith $"fz3 was not the one fault the reader gives: {other}"

    let offered = notes "fz3"
    Assert.Equal("fs3", offered[0].Insert)

[<Fact>]
/// <summary>
/// An accent is offered on a note that is already written.
/// </summary>
let ``an accent is offered after a note`` () =
    Assert.Contains(notes "a3", fun offer -> offer.Insert = "a3!")

[<Fact>]
/// <summary>
/// An accent is not offered in a text of hits.
/// </summary>
let ``an accent is not offered after a hit`` () =
    Assert.DoesNotContain(hits "x", fun offer -> offer.Insert.Contains '!')
    Assert.DoesNotContain(hits "", fun offer -> offer.Insert.Contains '!')

[<Fact>]
/// <summary>
/// xxxx is an offer in a text of hits and not in a text of notes.
/// </summary>
let ``xxxx is an offer of hits and not of notes`` () =
    Assert.Contains(hits "x", fun offer -> offer.Insert = "xxxx")
    Assert.DoesNotContain(notes "", fun offer -> offer.Insert.Contains 'x')

[<Fact>]
/// <summary>
/// No offer uses a sign outside the approved set of its text.
/// </summary>
let ``no offer uses a sign outside the approved set`` () =
    let noteSigns = "abcdefgbs.0123456789!^~"
    let hitSigns = "x."

    Assert.True(notes "" |> List.forall (fun offer -> offer.Insert |> Seq.forall noteSigns.Contains))
    Assert.True(hits "" |> List.forall (fun offer -> offer.Insert |> Seq.forall hitSigns.Contains))

[<Fact>]
/// <summary>
/// Filling each hole with its example text gives a text the reader accepts.
/// </summary>
let ``a hole filled with its example parses`` () =
    notes "c"
    |> List.iter (fun offer -> Assert.Equal(Ok true, NotesReader.read (filled offer) |> Result.map (fun _ -> true)))

    hits ""
    |> List.iter (fun offer -> Assert.Equal(Ok true, HitsReader.read (filled offer) |> Result.map (fun _ -> true)))

[<Fact>]
/// <summary>
/// The same cursor and the same lines give the same offers.
/// </summary>
let ``asking for offers twice gives the same offers`` () =
    Assert.Equal<Offer list>(notes "cs", notes "cs")

[<Fact>]
/// <summary>
/// A fret, a tracker cell and a string name are not offered.
/// </summary>
let ``a fret a tracker cell and a string name are not offered`` () =
    let inserts = (notes "" |> List.map _.Insert) @ (hits "" |> List.map _.Insert)
    Assert.DoesNotContain(inserts, fun insert -> insert.Contains "fret" || insert.Contains "__" || insert.Contains "HighE")
