module Fandango.Reading.Tests.DamageTests

open Xunit
open FsCheck
open FsCheck.FSharp
open Fandango.Reading
open Fandango.Reading.Tests.Fixtures

let private validNotes =
    [ "a1! . a1 c2 . a1^ e2~ . a1 . g1! a1^ . c2 e2~ d2"
      "a1! . c2! e2 . a1^ g2~ . a1 . e2! a1^ . d2 c2~ g1"
      "a1! . a1 c2 . a1^ e2~ | a1! . c2! e2 . a1^ g2~"
      "a1 . c1 . e1"
      "c3 . e3 . g3 . a3 . c4 . b3 ."
      "e4 . g4 b4"
      "cs3 bb3 b3 a1~~ . . gs7!^"
      "a1 b1 c2 | d2 | e2 f2" ]

let private validHits =
    [ "x x x x"
      ". x . x"
      ". x . x . x . x"
      "x x . x x x . x x x . x x x . x"
      ". . . xxxx"
      ". . . x . . . . . . x . . . . ."
      "x.x. | xx.. . | x" ]

/// <summary>
/// One way to damage a text at one place.
/// </summary>
type Damage =
    | Remove
    | Double
    | Exchange

let private strangers = [ 'a'; 'b'; 's'; 'x'; '1'; '9'; '.'; '|'; ' '; '!'; '^'; '~'; '?'; '#'; 'h'; 'X'; '-'; 'é'; '\t' ]

/// <summary>
/// A text with one character removed, doubled or exchanged for the one after it.
/// </summary>
/// <param name="damage">How to damage it.</param>
/// <param name="index">Where, counted from nought; a place beyond the text leaves it unchanged.</param>
/// <param name="text">The text.</param>
/// <returns>The damaged text.</returns>
let private damaged damage index text =
    let characters = List.ofSeq text

    let changed =
        match damage, List.splitAt (min index (List.length characters)) characters with
        | Remove, (before, _ :: after) -> before @ after
        | Double, (before, character :: after) -> before @ character :: character :: after
        | Exchange, (before, first :: second :: after) -> before @ second :: first :: after
        | _, (before, after) -> before @ after

    changed |> List.map string |> String.concat ""

/// <summary>
/// Whether a reading is sound: a value, or faults that are not none and whose places lie inside the text, with their tokens where they say.
/// </summary>
/// <param name="text">The text that was read.</param>
/// <param name="reading">What the reader gave.</param>
/// <returns>True when it is sound.</returns>
let private isSound text reading =
    let length = String.length text

    let placed fault =
        let { Fault.Place = place; Fault.Token = token } = fault

        place.Bar >= 1
        && place.Step >= 1
        && place.Character >= 1
        && place.Character <= length + 1
        && text.Substring(place.Character - 1, String.length token) = token

    match reading with
    | Ok _ -> true
    | Error [] -> false
    | Error faults -> faults |> List.forall placed

/// <summary>
/// Every text that one damage makes from a text at every place, read by a reader, none of which may throw or be unsound.
/// </summary>
/// <param name="reader">The reader.</param>
/// <param name="damage">The damage.</param>
/// <param name="text">The valid text.</param>
/// <returns>True when every damaged text reads soundly.</returns>
let private everyPlaceReadsSoundly reader damage text =
    [ 0 .. String.length text ]
    |> List.forall (fun index ->
        let hurt = damaged damage index text
        isSound hurt (reader hurt))

/// <summary>
/// Runs a property over a valid text, a place in it and a replacement stranger, for a number of generated cases.
/// </summary>
/// <param name="texts">The valid texts to damage.</param>
/// <param name="holds">The property, from the text, the place and the stranger.</param>
let private overDamage texts holds =
    let cases =
        gen {
            let! text = Gen.elements texts
            let! index = Gen.choose (0, String.length text)
            let! stranger = Gen.elements strangers
            return text, index, stranger
        }

    Check.One(Config.QuickThrowOnFailure.WithMaxTest 300, Prop.forAll (Arb.fromGen cases) (fun (text, index, stranger) -> holds text index stranger))

[<Fact>]
/// <summary>
/// The valid texts of the tests are valid: the damage starts from texts that read.
/// </summary>
let ``the texts that are damaged read without a fault before the damage`` () =
    same(true, validNotes |> List.forall (fun text -> Result.isOk (NotesReader.read text)))
    same(true, validHits |> List.forall (fun text -> Result.isOk (HitsReader.read text)))

[<Fact>]
/// <summary>
/// Removing any one character of any valid text of notes never throws and always gives a value or sound faults.
/// </summary>
let ``every valid text of notes with one character removed reads soundly`` () =
    same(true, validNotes |> List.forall (everyPlaceReadsSoundly NotesReader.read Remove))

[<Fact>]
/// <summary>
/// Doubling any one character of any valid text of notes never throws and always gives a value or sound faults.
/// </summary>
let ``every valid text of notes with one character doubled reads soundly`` () =
    same(true, validNotes |> List.forall (everyPlaceReadsSoundly NotesReader.read Double))

[<Fact>]
/// <summary>
/// Exchanging any two neighbouring characters of any valid text of notes never throws and always gives a value or sound faults.
/// </summary>
let ``every valid text of notes with two characters exchanged reads soundly`` () =
    same(true, validNotes |> List.forall (everyPlaceReadsSoundly NotesReader.read Exchange))

[<Fact>]
/// <summary>
/// Removing any one character of any valid text of hits never throws and always gives a value or sound faults.
/// </summary>
let ``every valid text of hits with one character removed reads soundly`` () =
    same(true, validHits |> List.forall (everyPlaceReadsSoundly HitsReader.read Remove))

[<Fact>]
/// <summary>
/// Doubling any one character of any valid text of hits never throws and always gives a value or sound faults.
/// </summary>
let ``every valid text of hits with one character doubled reads soundly`` () =
    same(true, validHits |> List.forall (everyPlaceReadsSoundly HitsReader.read Double))

[<Fact>]
/// <summary>
/// Exchanging any two neighbouring characters of any valid text of hits never throws and always gives a value or sound faults.
/// </summary>
let ``every valid text of hits with two characters exchanged reads soundly`` () =
    same(true, validHits |> List.forall (everyPlaceReadsSoundly HitsReader.read Exchange))

[<Fact>]
/// <summary>
/// Generated damage to texts of notes: one character removed.
/// </summary>
let ``generated texts of notes with a character removed read soundly`` () =
    overDamage validNotes (fun text index _ ->
        let hurt = damaged Remove index text
        isSound hurt (NotesReader.read hurt))

[<Fact>]
/// <summary>
/// Generated damage to texts of notes: one character doubled.
/// </summary>
let ``generated texts of notes with a character doubled read soundly`` () =
    overDamage validNotes (fun text index _ ->
        let hurt = damaged Double index text
        isSound hurt (NotesReader.read hurt))

[<Fact>]
/// <summary>
/// Generated damage to texts of notes: one character exchanged for a stranger, or two neighbours exchanged.
/// </summary>
let ``generated texts of notes with a character exchanged read soundly`` () =
    overDamage validNotes (fun text index stranger ->
        let swapped = damaged Exchange index text
        let replaced = damaged Remove index text |> fun rest -> rest.Insert(min index (String.length rest), string stranger)
        isSound swapped (NotesReader.read swapped) && isSound replaced (NotesReader.read replaced))

[<Fact>]
/// <summary>
/// Generated damage to texts of hits: one character removed.
/// </summary>
let ``generated texts of hits with a character removed read soundly`` () =
    overDamage validHits (fun text index _ ->
        let hurt = damaged Remove index text
        isSound hurt (HitsReader.read hurt))

[<Fact>]
/// <summary>
/// Generated damage to texts of hits: one character doubled.
/// </summary>
let ``generated texts of hits with a character doubled read soundly`` () =
    overDamage validHits (fun text index _ ->
        let hurt = damaged Double index text
        isSound hurt (HitsReader.read hurt))

[<Fact>]
/// <summary>
/// Generated damage to texts of hits: one character exchanged for a stranger, or two neighbours exchanged.
/// </summary>
let ``generated texts of hits with a character exchanged read soundly`` () =
    overDamage validHits (fun text index stranger ->
        let swapped = damaged Exchange index text
        let replaced = damaged Remove index text |> fun rest -> rest.Insert(min index (String.length rest), string stranger)
        isSound swapped (HitsReader.read swapped) && isSound replaced (HitsReader.read replaced))

[<Fact>]
/// <summary>
/// Any string at all, made of the signs of both texts and strangers, reads soundly in both readers.
/// </summary>
let ``any string of signs and strangers reads soundly in both readers`` () =
    let texts = Gen.listOf (Gen.elements strangers) |> Gen.map (List.map string >> String.concat "")

    let property text = isSound text (NotesReader.read text) && isSound text (HitsReader.read text)
    Check.One(Config.QuickThrowOnFailure.WithMaxTest 300, Prop.forAll (Arb.fromGen texts) property)

[<Fact>]
/// <summary>
/// A missing text is read as an empty one and throws nothing.
/// </summary>
let ``a missing text reads as an empty text`` () =
    same(Error [ faultOf 1 1 1 "" EmptyText None ], NotesReader.read null)
    same(Error [ faultOf 1 1 1 "" EmptyText None ], HitsReader.read null)

[<Fact>]
/// <summary>
/// A damaged text that still reads is a value: removing the divider between two bars of two steps gives one bar of four steps.
/// </summary>
let ``removing the divider between two bars joins them into one`` () =
    let before = good (NotesReader.read "a1 c2 | e2 g2") |> List.map (fun bar -> List.length bar.Steps)
    let after = good (NotesReader.read (damaged Remove 6 "a1 c2 | e2 g2")) |> List.map (fun bar -> List.length bar.Steps)
    same([ 2; 2 ], before)
    same([ 4 ], after)

[<Fact>]
/// <summary>
/// The check of soundness is not vacuous: it refuses no faults at all, a place outside the text and a token that is not where the place says.
/// </summary>
let ``the soundness check refuses what is not sound`` () =
    let outside = Error [ faultOf 1 1 9 "a" MissingOctave None ]
    let elsewhere = Error [ faultOf 1 1 1 "c" MissingOctave None ]
    same(false, isSound "a" (Error []))
    same(false, isSound "a" outside)
    same(false, isSound "a" elsewhere)
    same(true, isSound "a" (Error [ faultOf 1 1 1 "a" MissingOctave None ]))
