module Fandango.Reading.Tests.NotesTests

open Xunit
open FsCheck
open FsCheck.FSharp
open Fonia.Music
open Fandango.Reading
open Fandango.Reading.Tests.Fixtures

let private acidA = "a1! . a1 c2 . a1^ e2~ . a1 . g1! a1^ . c2 e2~ d2"

let private acidB = "a1! . c2! e2 . a1^ g2~ . a1 . e2! a1^ . d2 c2~ g1"

let private acidAExpected =
    barOf
        1
        [ stepOf 1 1 1 "a1!" (accentedNote A1)
          stepOf 1 2 5 "." Silent
          stepOf 1 3 7 "a1" (sounds A1)
          stepOf 1 4 10 "c2" (sounds C2)
          stepOf 1 5 13 "." Silent
          stepOf 1 6 15 "a1^" (sounds A2)
          stepOf 1 7 19 "e2~" (heldNote 1 E2)
          stepOf 1 8 23 "." Silent
          stepOf 1 9 25 "a1" (sounds A1)
          stepOf 1 10 28 "." Silent
          stepOf 1 11 30 "g1!" (accentedNote G1)
          stepOf 1 12 34 "a1^" (sounds A2)
          stepOf 1 13 38 "." Silent
          stepOf 1 14 40 "c2" (sounds C2)
          stepOf 1 15 43 "e2~" (heldNote 1 E2)
          stepOf 1 16 47 "d2" (sounds D2) ]

let private acidBExpected =
    barOf
        1
        [ stepOf 1 1 1 "a1!" (accentedNote A1)
          stepOf 1 2 5 "." Silent
          stepOf 1 3 7 "c2!" (accentedNote C2)
          stepOf 1 4 11 "e2" (sounds E2)
          stepOf 1 5 14 "." Silent
          stepOf 1 6 16 "a1^" (sounds A2)
          stepOf 1 7 20 "g2~" (heldNote 1 G2)
          stepOf 1 8 24 "." Silent
          stepOf 1 9 26 "a1" (sounds A1)
          stepOf 1 10 29 "." Silent
          stepOf 1 11 31 "e2!" (accentedNote E2)
          stepOf 1 12 35 "a1^" (sounds A2)
          stepOf 1 13 39 "." Silent
          stepOf 1 14 41 "d2" (sounds D2)
          stepOf 1 15 44 "c2~" (heldNote 1 C2)
          stepOf 1 16 48 "g1" (sounds G1) ]

/// <summary>
/// A bar as it should be read when it is the second of a text, its characters moved along and its steps renumbered.
/// </summary>
/// <param name="offset">How many characters it is moved along.</param>
/// <param name="bar">The bar as it reads alone.</param>
/// <returns>The bar as bar two.</returns>
let private movedToBarTwo offset bar =
    let steps =
        bar.Steps
        |> List.map (fun step -> { step with Place = { step.Place with Bar = 2; Character = step.Place.Character + offset } })

    { bar with Number = 2; Steps = steps }

/// <summary>
/// What each step of a text with one bar means, with the places left out.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The meanings of the steps of the first bar.</returns>
let private firstBar text =
    good (NotesReader.read text) |> meanings |> List.head

[<Fact>]
/// <summary>
/// The first acid bar reads to the sixteen steps written out by hand, with their bar, step and character.
/// </summary>
let ``the first acid bar reads to the steps written out by hand`` () =
    same(Ok [ acidAExpected ], NotesReader.read acidA)

[<Fact>]
/// <summary>
/// The second acid bar reads to the sixteen steps written out by hand.
/// </summary>
let ``the second acid bar reads to the steps written out by hand`` () =
    same(Ok [ acidBExpected ], NotesReader.read acidB)

[<Fact>]
/// <summary>
/// The one-line bass of two bars reads to the two bars, the second with its characters after the divider.
/// </summary>
let ``the two acid bars in one line read to two bars`` () =
    let expected = [ acidAExpected; movedToBarTwo 51 acidBExpected ]
    same(Ok expected, NotesReader.read $"{acidA} | {acidB}")

[<Fact>]
/// <summary>
/// A short figure of the approved lines reads to its notes, with a dot for a rest.
/// </summary>
let ``a1 dot c1 dot e1 reads to three notes and two rests`` () =
    same([ sounds A1; Silent; sounds C1; Silent; sounds E1 ], firstBar "a1 . c1 . e1")

[<Fact>]
/// <summary>
/// The twelve-step figure of the approved lines.
/// </summary>
let ``the figure of twelve steps reads to its notes`` () =
    let expected =
        [ sounds C3; Silent; sounds E3; Silent; sounds G3; Silent; sounds A3; Silent; sounds C4; Silent; sounds B3; Silent ]

    same(expected, firstBar "c3 . e3 . g3 . a3 . c4 . b3 .")

[<Fact>]
/// <summary>
/// The call and its answer of the approved lines.
/// </summary>
let ``e4 dot g4 b4 reads to three steps`` () =
    same([ sounds E4; Silent; sounds G4; sounds B4 ], firstBar "e4 . g4 b4")

[<Fact>]
/// <summary>
/// The motif of the approved lines.
/// </summary>
let ``a3 c4 e4 a4 reads to four notes`` () =
    same([ sounds A3; sounds C4; sounds E4; sounds A4 ], firstBar "a3 c4 e4 a4")

[<Fact>]
/// <summary>
/// The ending of the approved lines.
/// </summary>
let ``e4 d4 c4 b3 reads to four notes`` () =
    same([ sounds E4; sounds D4; sounds C4; sounds B3 ], firstBar "e4 d4 c4 b3")

[<Fact>]
/// <summary>
/// The text of the glass lead of the approved lines.
/// </summary>
let ``a4 dot c5 e5 reads to three steps`` () =
    same([ sounds A4; Silent; sounds C5; sounds E5 ], firstBar "a4 . c5 e5")

[<Fact>]
/// <summary>
/// A sharp is an s and a flat is a b after the letter, so that bb3 is B flat 3 and b3 is B 3.
/// </summary>
let ``cs3 bb3 b3 reads to a sharp, a flat and a natural`` () =
    same([ sounds Cs3; sounds Bb3; sounds B3 ], firstBar "cs3 bb3 b3")

[<Fact>]
/// <summary>
/// Every spelling Fonia has for a black key reads to Fonia's note.
/// </summary>
let ``every sharp and flat that Fonia names reads to Fonia's note`` () =
    let expected = [ Cs4; Ds4; Fs4; Gs4; As4; Db4; Eb4; Gb4; Ab4; Bb4 ]
    same(expected |> List.map sounds, firstBar "cs4 ds4 fs4 gs4 as4 db4 eb4 gb4 ab4 bb4")

[<Fact>]
/// <summary>
/// A flat and the sharp of the same key are one note.
/// </summary>
let ``cs3 and db3 read to the same note`` () =
    same(firstBar "cs3", firstBar "db3")

[<Fact>]
/// <summary>
/// One caret is an octave higher, applied to the note itself.
/// </summary>
let ``a1 caret reads to the note a2`` () =
    same(firstBar "a2", firstBar "a1^")

[<Fact>]
/// <summary>
/// Two carets are two octaves higher.
/// </summary>
let ``a1 two carets read to the note a3`` () =
    same([ sounds A3 ], firstBar "a1^^")

[<Fact>]
/// <summary>
/// A tilde holds the note through the next step, and two through the next two.
/// </summary>
let ``a1 two tildes then two rests holds the note through two steps`` () =
    same([ heldNote 2 A1; Silent; Silent ], firstBar "a1~~ . .")

[<Fact>]
/// <summary>
/// An exclamation mark accents the note.
/// </summary>
let ``an exclamation mark accents the note`` () =
    same([ accentedNote C2 ], firstBar "c2!")

[<Fact>]
/// <summary>
/// The marks may follow in any order, and each one counts.
/// </summary>
let ``the marks read the same in any order`` () =
    let expected = [ Sounds { Note = A2; Accented = true; Held = 1 } ]

    for text in [ "a1!^~"; "a1!~^"; "a1^!~"; "a1^~!"; "a1~!^"; "a1~^!" ] do
        same(expected, firstBar text)

[<Fact>]
/// <summary>
/// Bars may hold different numbers of steps.
/// </summary>
let ``bars of different lengths each keep their own steps`` () =
    let bars = good (NotesReader.read "a1 b1 c2 | d2 | e2 f2")
    same([ 3; 1; 2 ], bars |> List.map (fun bar -> List.length bar.Steps))
    same([ 1; 2; 3 ], bars |> List.map _.Number)

[<Fact>]
/// <summary>
/// Blanks before, after and between steps change nothing but the characters where the tokens start.
/// </summary>
let ``leading, trailing and repeated spaces are ignored`` () =
    let steps = good (NotesReader.read "   a1    .   c2   ") |> List.head |> _.Steps
    same([ 4; 10; 14 ], steps |> List.map _.Place.Character)
    same([ sounds A1; Silent; sounds C2 ], steps |> List.map _.Reading)

[<Fact>]
/// <summary>
/// A divider needs no blanks around it.
/// </summary>
let ``a divider without spaces separates the bars`` () =
    same([ [ sounds A1 ]; [ sounds C2 ] ], meanings (good (NotesReader.read "a1|c2")))

[<Fact>]
/// <summary>
/// A tab or a new line is a blank like a space, so that a text may be laid out over several lines.
/// </summary>
let ``tabs and new lines separate steps like spaces`` () =
    same([ sounds A1; sounds C2; sounds E2 ], firstBar "a1\tc2\ne2")

[<Fact>]
/// <summary>
/// The lowest and the highest notes Fonia can spell are in range.
/// </summary>
let ``c0 and g9 are in range`` () =
    same([ sounds C0; sounds G9 ], firstBar "c0 g9")

[<Fact>]
/// <summary>
/// A note above Fonia's last key is a fault that names the highest octave that fits.
/// </summary>
let ``gs9 is out of range and gs8 is near`` () =
    same(Error [ faultOf 1 1 1 "gs9" NoteBeyondRange (Some "gs8") ], NotesReader.read "gs9")

[<Fact>]
/// <summary>
/// An octave mark that takes the note out of range is a fault, and the nearest spelling drops the carets.
/// </summary>
let ``a9 caret is out of range and a8 is near`` () =
    same(Error [ faultOf 1 1 1 "a9^" NoteBeyondRange (Some "a8") ], NotesReader.read "a9^")

[<Fact>]
/// <summary>
/// A two-digit octave is out of range, and so is a number too large for any whole number.
/// </summary>
let ``a ten and an enormous octave are out of range`` () =
    let faults = [ faultOf 1 1 1 "a10" NoteBeyondRange (Some "a8"); faultOf 1 2 5 "a99999999999999999999" NoteBeyondRange (Some "a8") ]
    same(Error faults, NotesReader.read "a10 a99999999999999999999")

[<Fact>]
/// <summary>
/// A text with three mistakes gives exactly three faults, each with its bar, step and character.
/// </summary>
let ``a text with three mistakes gives three faults with their places`` () =
    let expected =
        [ faultOf 1 2 4 "h3" (UnknownNoteLetter 'h') None
          faultOf 2 2 12 "fz3" (UnknownAccidental 'z') (Some "fs3")
          faultOf 2 3 16 "a" MissingOctave (Some "a3") ]

    same(Error expected, NotesReader.read "a1 h3 | c2 fz3 a | e2")

[<Fact>]
/// <summary>
/// An empty text is one fault at the first character.
/// </summary>
let ``an empty text is a fault`` () =
    same(Error [ faultOf 1 1 1 "" EmptyText None ], NotesReader.read "")

[<Fact>]
/// <summary>
/// A text of blanks only holds no step and is empty.
/// </summary>
let ``a text of blanks is empty`` () =
    same(Error [ faultOf 1 1 1 "" EmptyText None ], NotesReader.read "  \t ")

[<Fact>]
/// <summary>
/// A bar with nothing in it is a fault at the divider that ends it.
/// </summary>
let ``a1 divider divider c2 has an empty bar two`` () =
    same(Error [ faultOf 2 1 6 "|" EmptyBar None ], NotesReader.read "a1 | | c2")

[<Fact>]
/// <summary>
/// A divider at the start leaves bar one empty, and one at the end leaves the last bar empty, at the character after the text.
/// </summary>
let ``a divider at either end leaves an empty bar`` () =
    same(Error [ faultOf 1 1 1 "|" EmptyBar None ], NotesReader.read "| a1")
    same(Error [ faultOf 2 1 5 "" EmptyBar None ], NotesReader.read "a1 |")

[<Fact>]
/// <summary>
/// A text of one divider is two empty bars.
/// </summary>
let ``a lone divider is two empty bars`` () =
    same(Error [ faultOf 1 1 1 "|" EmptyBar None; faultOf 2 1 2 "" EmptyBar None ], NotesReader.read "|")

[<Fact>]
/// <summary>
/// A hit letter in a text of notes is a fault that says so, with nothing nearer.
/// </summary>
let ``a hit letter in a text of notes is a fault`` () =
    same(Error [ faultOf 1 1 1 "x" (HitSignInNotes 'x') None ], NotesReader.read "x . a1")

[<Fact>]
/// <summary>
/// A hit letter is not hidden by the notes around it: every one is found.
/// </summary>
let ``every hit letter in a text of notes is found`` () =
    let found = NotesReader.read "x a1 x" |> Result.mapError (List.map _.Place.Character)
    same(Error [ 1; 6 ], found)

[<Fact>]
/// <summary>
/// A letter that is not a note is a fault with no spelling near it, because no letter is nearer than another.
/// </summary>
let ``h3 is an unknown letter with nothing near`` () =
    same(Error [ faultOf 1 1 1 "h3" (UnknownNoteLetter 'h') None ], NotesReader.read "h3")

[<Fact>]
/// <summary>
/// A capital letter, as Fonia spells its typed names, is an unknown letter whose nearest spelling is the small one.
/// </summary>
let ``capital letters are near their small letters`` () =
    let expected = [ faultOf 1 1 1 "A3" (UnknownNoteLetter 'A') (Some "a3"); faultOf 1 2 4 "Cs4" (UnknownNoteLetter 'C') (Some "cs4") ]
    same(Error expected, NotesReader.read "A3 Cs4")

[<Fact>]
/// <summary>
/// A letter with no octave is a fault whose nearest spelling is the same note in octave three.
/// </summary>
let ``a letter with no octave is near octave three`` () =
    same(Error [ faultOf 1 1 1 "a" MissingOctave (Some "a3") ], NotesReader.read "a")

[<Fact>]
/// <summary>
/// A flat or a sharp with no octave is the same fault, and the marks stay.
/// </summary>
let ``a flat and marks with no octave keep their marks in the nearest spelling`` () =
    let expected = [ faultOf 1 1 1 "bb" MissingOctave (Some "bb3"); faultOf 1 2 4 "cs!" MissingOctave (Some "cs3!") ]
    same(Error expected, NotesReader.read "bb cs!")

[<Fact>]
/// <summary>
/// A sign that is not a sharp or a flat where one may stand is near the sharp or the flat that exists.
/// </summary>
let ``fz3 is near fs3 and ez3 is near eb3`` () =
    let expected = [ faultOf 1 1 1 "fz3" (UnknownAccidental 'z') (Some "fs3"); faultOf 1 2 5 "ez3" (UnknownAccidental 'z') (Some "eb3") ]
    same(Error expected, NotesReader.read "fz3 ez3")

[<Fact>]
/// <summary>
/// A sharp that Fonia does not name is a fault near the key's own name.
/// </summary>
let ``es3 is no note and f3 is the nearest`` () =
    same(Error [ faultOf 1 1 1 "es3" (NoSuchNote "es") (Some "f3") ], NotesReader.read "es3")

[<Fact>]
/// <summary>
/// A sharp or flat that crosses an octave names the key in the other octave.
/// </summary>
let ``bs3 is near c4 and cb4 is near b3`` () =
    let expected = [ faultOf 1 1 1 "bs3" (NoSuchNote "bs") (Some "c4"); faultOf 1 2 5 "cb4" (NoSuchNote "cb") (Some "b3") ]
    same(Error expected, NotesReader.read "bs3 cb4")

[<Fact>]
/// <summary>
/// A flat on f is e, and the marks are kept in the nearest spelling.
/// </summary>
let ``fb3 with marks is near e3 with the same marks`` () =
    same(Error [ faultOf 1 1 1 "fb3!^" (NoSuchNote "fb") (Some "e3!^") ], NotesReader.read "fb3!^")

[<Fact>]
/// <summary>
/// A character after a note that is not a mark is a fault, and the nearest spelling leaves it out.
/// </summary>
let ``a sign that is not a mark is near the note without it`` () =
    let expected = [ faultOf 1 1 1 "a1?" (UnknownMark '?') (Some "a1"); faultOf 1 2 5 "a1!?~" (UnknownMark '?') (Some "a1!~") ]
    same(Error expected, NotesReader.read "a1? a1!?~")

[<Fact>]
/// <summary>
/// A letter written after the octave is a mark nobody approved.
/// </summary>
let ``a letter after the octave is an unknown mark`` () =
    same(Error [ faultOf 1 1 1 "a1s" (UnknownMark 's') (Some "a1") ], NotesReader.read "a1s")

[<Fact>]
/// <summary>
/// A mark with no note before it is a fault of its own kind.
/// </summary>
let ``a mark with no note is a fault`` () =
    same(Error [ faultOf 1 1 1 "!a1" (MarkWithoutNote '!') None ], NotesReader.read "!a1")

[<Fact>]
/// <summary>
/// A character that belongs to neither text is a stray character.
/// </summary>
let ``a question mark belongs to neither text`` () =
    same(Error [ faultOf 1 2 4 "?" (StrayCharacter '?') None ], NotesReader.read "a1 ? c2")

[<Fact>]
/// <summary>
/// A dot with something after it is not a rest, and the nearest spelling is the lone dot.
/// </summary>
let ``two dots are a stray dot near one dot`` () =
    same(Error [ faultOf 1 1 1 ".." (StrayCharacter '.') (Some ".") ], NotesReader.read "..")

[<Fact>]
/// <summary>
/// A token with more than one mistake is one fault: the first, in reading order.
/// </summary>
let ``a token with two mistakes is one fault`` () =
    same(Error 1, NotesReader.read "h3?" |> Result.mapError List.length)

[<Fact>]
/// <summary>
/// The reader gives every fault in the order of the text, bar by bar and step by step.
/// </summary>
let ``faults come in the order of the text`` () =
    let places = NotesReader.read "h3 a1 | j4 | k5 m6" |> Result.mapError (List.map (fun fault -> fault.Place.Bar, fault.Place.Step))
    same(Error [ (1, 1); (2, 1); (3, 1); (3, 2) ], places)

[<Fact>]
/// <summary>
/// A nearest spelling is offered only if the reader itself accepts it: every offered spelling reads without a fault.
/// </summary>
let ``every nearest spelling offered reads without a fault`` () =
    let texts = [ "a"; "bb"; "cs!"; "fz3"; "es3"; "bs3^"; "cb4"; "fb3~"; "a1?"; "A3"; "gs9"; "a9^"; "a10"; ".." ]

    for text in texts do
        match NotesReader.read text with
        | Error [ { Nearest = Some nearest } ] -> Assert.True(Result.isOk (NotesReader.read nearest), $"{text} offers {nearest}")
        | other -> Assert.Fail $"{text} gave {other}"

[<Fact>]
/// <summary>
/// Reading is a pure function: the same text read twice gives the same answer, for a good text and for a bad one.
/// </summary>
let ``reading the same text twice gives the same answer`` () =
    for text in [ acidA; acidB; "a1 h3 | | x"; "" ] do
        same(NotesReader.read text, NotesReader.read text)

/// <summary>
/// Generates a valid token of a text of notes: a rest now and then, otherwise a natural note with some marks.
/// </summary>
/// <returns>The generator.</returns>
let private anyNoteToken () =
    let note =
        gen {
            let! letter = Gen.elements [ "a"; "b"; "c"; "d"; "e"; "f"; "g" ]
            let! octave = Gen.elements [ "1"; "2"; "3"; "4"; "5" ]
            let! marks = Gen.elements [ ""; "!"; "~"; "^"; "!~"; "~~" ]
            return letter + octave + marks
        }

    Gen.frequency [ 1, Gen.constant "."; 5, note ]

[<Fact>]
/// <summary>
/// Joining two valid bars with a divider reads to the two bars read alone, in order.
/// </summary>
let ``two valid bars joined with a divider read to the two bars`` () =
    let property (first, second) =
        let write tokens = String.concat " " tokens
        let alone text = meanings (good (NotesReader.read text))
        let joined = meanings (good (NotesReader.read $"{write first} | {write second}"))
        joined = alone (write first) @ alone (write second)

    let pair = Gen.zip (Gen.nonEmptyListOf (anyNoteToken ())) (Gen.nonEmptyListOf (anyNoteToken ()))
    Check.One(Config.QuickThrowOnFailure.WithMaxTest 200, Prop.forAll (Arb.fromGen pair) property)

[<Fact>]
/// <summary>
/// The number of steps read is the number of tokens, and each step's token is found in the text where its place says.
/// </summary>
let ``steps read equal tokens written and each stands where its place says`` () =
    let property bars =
        let text = bars |> List.map (String.concat " ") |> String.concat " | "
        let read = good (NotesReader.read text)
        let steps = read |> List.collect _.Steps

        List.length steps = tokensIn text
        && steps |> List.forall (fun step -> text.Substring(step.Place.Character - 1, String.length step.Token) = step.Token)

    let bars = Gen.nonEmptyListOf (Gen.nonEmptyListOf (anyNoteToken ()))
    Check.One(Config.QuickThrowOnFailure.WithMaxTest 200, Prop.forAll (Arb.fromGen bars) property)

[<Fact>]
/// <summary>
/// A text of ten thousand steps reads without overflowing the stack, and gives ten thousand steps.
/// </summary>
let ``a text of ten thousand steps reads without overflowing the stack`` () =
    let text = String.replicate 2499 "a1! . c2^ e2~ | " + "a1 . c2 e2"
    let steps = good (NotesReader.read text) |> List.collect _.Steps
    same(10000, List.length steps)
