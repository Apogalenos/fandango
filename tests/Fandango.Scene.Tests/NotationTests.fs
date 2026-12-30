module Fandango.Scene.Tests.NotationTests

open Fandango.Scene
open Xunit

let private others = Notation.all |> List.except [ Notation.English ]

let private song =
    "let a = \"c4 . cs4! | bb3+d4~\" |> Notes.on pad\nlet b = \"x . x .\" |> Hits.on hat\nlet page =\n    [ (a_2, ba, v51, ___), (hit, ki, ___, ___)\n      (___, __, ___, ___), (off, __, ___, ___) ]"

/// <summary>
/// The names of the systems are those of the list in the window.
/// </summary>
[<Fact>]
let ``every notation has its name and is found by it`` () =
    Assert.Equal<string list>([ "English"; "Solfège"; "Sargam"; "Iroha"; "Jianpu"; "Arabic" ], Notation.all |> List.map Notation.title)
    Assert.Equal<Notation list>(Notation.all, Notation.all |> List.map (Notation.title >> Notation.titled))
    Assert.Equal(Notation.English, Notation.titled "Klingon")

/// <summary>
/// The names of an octave and of its black keys, by each system.
/// </summary>
/// <param name="name">The system.</param>
/// <param name="expected">The names.</param>
[<Theory>]
[<InlineData("English", "c4 d4 e4 f4 g4 a4 b4 cs4 db4 fs4 bb4")>]
[<InlineData("Solfège", "do4 re4 mi4 fa4 sol4 la4 si4 do♯4 re♭4 fa♯4 si♭4")>]
[<InlineData("Sargam", "Sa4 Re4 Ga4 ma4 Pa4 Dha4 Ni4 re4 re4 Ma4 ni4")>]
[<InlineData("Iroha", "ハ4 ニ4 ホ4 ヘ4 ト4 イ4 ロ4 嬰ハ4 変ニ4 嬰ヘ4 変ロ4")>]
[<InlineData("Jianpu", "1 2 3 4 5 6 7 ♯1 ♭2 ♯4 ♭7")>]
[<InlineData("Arabic", "دو\u200E4 ري\u200E4 مي\u200E4 فا\u200E4 صول\u200E4 لا\u200E4 سي\u200E4 دو\u200E♯4 ري\u200E♭4 فا\u200E♯4 سي\u200E♭4")>]
let ``the notes of an octave have the names of the system`` name expected =
    Assert.Equal(string expected, "c4 d4 e4 f4 g4 a4 b4 cs4 db4 fs4 bb4" |> Notation.told (Notation.titled name))

/// <summary>
/// Numbered notation tells the octave with dots, one for each octave away from the middle one.
/// </summary>
[<Fact>]
let ``the dots of numbered notation tell the octave`` () =
    Assert.Equal("1\u0323\u0323 6\u0323 1 1\u0307 5\u0307\u0307", "c2 a3 c4 c5 g6" |> Notation.told Notation.Jianpu)

/// <summary>
/// Marks, rests, chords and repeats stay as they are, and so does what is no text of notes.
/// </summary>
[<Fact>]
let ``only the notes of a text are renamed`` () =
    Assert.Equal("do4+mi4!~ . | % :2 sol3^", "c4+e4!~ . | % :2 g3^" |> Notation.told Notation.Solfège)

    for text in [ "x . x :2"; "50 70"; "rest"; "a day in b4 the end"; ""; "bar 1 of 2"; "v51" ] do
        Assert.Equal(text, text |> Notation.told Notation.Solfège)

/// <summary>
/// A line of a script is told as the script shows it.
/// </summary>
[<Fact>]
let ``the notes in a line of a script are renamed where it is offered`` () =
    Assert.Equal("let first = \"re2 . fa2\" |> Notes.read", "let first = \"d2 . f2\" |> Notes.read" |> Notation.told Notation.Solfège)

/// <summary>
/// In English what is shown is what is written, to the letter.
/// </summary>
[<Fact>]
let ``in English a script is shown as it is written`` () =
    let gloss = song |> Notation.glossed Notation.English
    Assert.Equal(song, gloss.Display)
    Assert.Empty gloss.Renamed

/// <summary>
/// The notes of a quoted text and of a tracker page are renamed, the page stays in line, and the names of the parts and the hits stay.
/// </summary>
[<Fact>]
let ``a script is shown with its notes renamed`` () =
    let shown = (song |> Notation.glossed Notation.Solfège).Display

    let expected =
        "let a = \"do4 . do♯4! | si♭3+re4~\" |> Notes.on pad\nlet b = \"x . x .\" |> Hits.on hat\nlet page =\n    [ (la2  , ba, v51, ___), (hit  , ki, ___, ___)\n      (___  , __, ___, ___), (off  , __, ___, ___) ]"

    Assert.Equal(expected, shown)

/// <summary>
/// The columns of a page stand under each other in every system.
/// </summary>
[<Fact>]
let ``the columns of a tracker page stay in line`` () =
    let page = "    [ (as2, ba, ___, ___), (___, __, ___, ___)\n      (gs3, ba, ___, ___), (c_1, __, ___, ___) ]"

    for notation in Notation.all do
        let places =
            (page |> Notation.glossed notation).Display.Split '\n'
            |> Array.map (fun line -> [ for index in 0 .. line.Length - 1 do if line[index] = ',' then Notation.columns (line.Substring(0, index)) ])

        Assert.Equal<int list>(places[0], places[1])

/// <summary>
/// A place goes to what is shown and back, at every edge of a note.
/// </summary>
[<Fact>]
let ``every place outside a note is found again`` () =
    for notation in Notation.all do
        let gloss = song |> Notation.glossed notation
        let within place = gloss.Renamed |> List.exists (fun sign -> sign.At < place && place < sign.At + sign.Long)

        for place in [ 0 .. song.Length ] |> List.filter (within >> not) do
            Assert.Equal(place, place |> Notation.shownAt gloss |> Notation.writtenAt gloss)

/// <summary>
/// One letter typed at any place of what is shown, or one taken away, changes only that place of the script, and a renamed note goes as a whole.
/// </summary>
[<Fact>]
let ``what is typed into what is shown is written in English`` () =
    for notation in others do
        let gloss = song |> Notation.glossed notation
        let within place = gloss.Renamed |> List.tryFind (fun sign -> sign.Seat < place && place < sign.Seat + sign.Words.Length)

        for place in 0 .. gloss.Display.Length do
            let text, caret = Notation.typed gloss (gloss.Display.Insert(place, "?")) (place + 1)

            let at =
                match within place with
                | Some sign -> sign.At + sign.Long
                | None -> place |> Notation.writtenAt gloss

            Assert.Equal((song.Insert(at, "?"), at + 1), (text, caret))

        for place in 0 .. gloss.Display.Length - 1 do
            let text, caret = Notation.typed gloss (gloss.Display.Remove(place, 1)) place

            match gloss.Renamed |> List.tryFind (fun sign -> sign.Seat <= place && place < sign.Seat + sign.Words.Length) with
            | Some sign -> Assert.Equal((song.Remove(sign.At, sign.Long), sign.At), (text, caret))
            | None ->
                let at = place |> Notation.writtenAt gloss
                Assert.Equal((song.Remove(at, 1), at), (text, caret))

/// <summary>
/// A note is typed by its English name, and is shown by its other name once it is whole.
/// </summary>
[<Fact>]
let ``a note typed in English is renamed once it is whole`` () =
    let gloss = "let a = \"c4 e4 \" |> Notes.on pad" |> Notation.glossed Notation.Solfège
    Assert.Equal("let a = \"do4 mi4 \" |> Notes.on pad", gloss.Display)
    let half, caret = Notation.typed gloss "let a = \"do4 mi4 g\" |> Notes.on pad" 18
    Assert.Equal(("let a = \"c4 e4 g\" |> Notes.on pad", 16), (half, caret))
    let gloss = half |> Notation.glossed Notation.Solfège
    let whole, _ = Notation.typed gloss "let a = \"do4 mi4 g4\" |> Notes.on pad" 19
    Assert.Equal("let a = \"c4 e4 g4\" |> Notes.on pad", whole)
    Assert.Equal("let a = \"do4 mi4 sol4\" |> Notes.on pad", (whole |> Notation.glossed Notation.Solfège).Display)

/// <summary>
/// The first of two notes that end alike goes alone.
/// </summary>
[<Fact>]
let ``of two notes that end alike one is taken away`` () =
    let gloss = "let a = \"c5 d5\"" |> Notation.glossed Notation.Solfège
    Assert.Equal(("let a = \"d5\"", 9), Notation.typed gloss "let a = \"re5\"" 9)

/// <summary>
/// The keys of a keyboard are named with and without their octave.
/// </summary>
[<Fact>]
let ``a key has a name in every notation`` () =
    Assert.Equal<string list>([ "c4"; "do4"; "Sa4"; "ハ4"; "1"; "دو\u200E4" ], Notation.all |> List.map (fun notation -> 60 |> Notation.pitch notation))
    Assert.Equal<string list>([ "fs"; "fa♯"; "Ma"; "嬰ヘ"; "♯4"; "فا\u200E♯" ], Notation.all |> List.map (fun notation -> 66 |> Notation.key notation))
