module Fandango.Written.Tests.TextTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Pieces
open Fandango.Written.Tests.Fixtures

let private drum = Sounds.tick

/// <summary>
/// The strike, the start and the end of each onset of a part over a window of whole beats.
/// </summary>
/// <param name="stop">The beat the window ends at, from nought.</param>
/// <param name="part">The part.</param>
/// <returns>What each event that sounds strikes, and the whole stretch it occupies.</returns>
let private wholesOf stop part =
    eventsOf 0 stop part
    |> List.choose (fun event ->
        match event with
        | Pattern.Onset ->
            let (Span.Bounds(start, finish)) = event.Whole
            Some(event.Value, start, finish)
        | _ -> None)

/// <summary>
/// Asserts that two lists hold the same items whatever their order.
/// </summary>
/// <param name="expected">The list written by hand.</param>
/// <param name="actual">The list the code gave.</param>
let private sameItems (expected, actual) =
    agree (List.length expected, List.length actual)
    agree (true, expected |> List.forall (fun item -> List.contains item actual))

/// <summary>
/// The faults of a text of notes piped straight into a verb, as the places the reader gave them.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The bar, step and character of each fault, then its sentence.</returns>
let private notesFaults text =
    text
    |> Notes.on pluck
    |> faultsOf
    |> List.map (fun fault ->
        match fault with
        | Unreadable(verb, found, sentence) -> verb, found.Place.Bar, found.Place.Step, found.Place.Character, sentence
        | other -> failwith $"{other}")

[<Fact>]
/// <summary>
/// Four steps of a bar sound on the beats, each one beat long, and the bar repeats.
/// </summary>
let ``a text of notes with a rest gives each note its step of the bar`` () =
    let expected =
        [ for bar in [ 0; 4 ] -> Sounded(bass, A1), whole bar, whole (bar + 1)
          for bar in [ 0; 4 ] -> Sounded(bass, C2), whole (bar + 2), whole (bar + 3)
          for bar in [ 0; 4 ] -> Sounded(bass, E2), whole (bar + 3), whole (bar + 4) ]

    sameItems (expected, "a1 . c2 e2" |> Notes.on bass |> wholesOf 8)

[<Fact>]
/// <summary>
/// Sixteen tokens give steps of a quarter beat.
/// </summary>
let ``sixteen steps are a quarter of a beat each`` () =
    let part = "a1 a1 a1 a1 c2 c2 c2 c2 e2 e2 e2 e2 g2 g2 g2 g2" |> Notes.on bass
    let expected = [ 0..15 ] |> List.map (fun step -> Sounded(bass, List.item (step / 4) [ A1; C2; E2; G2 ]), rat step 4, rat (step + 1) 4)
    sameItems (expected, wholesOf 4 part)

[<Fact>]
/// <summary>
/// A bar separator makes the second bar follow the first, and the two bars repeat together.
/// </summary>
let ``two bars separated by a bar give two bars of the figure`` () =
    let expected =
        [ Sounded(bass, A1), whole 0, whole 4
          Sounded(bass, C2), whole 4, whole 6
          Sounded(bass, E2), whole 6, whole 8
          Sounded(bass, A1), whole 8, whole 12 ]

    sameItems (expected, "a1 | c2 e2" |> Notes.on bass |> wholesOf 12)

[<Fact>]
/// <summary>
/// A note held through the next step sounds for both: a bar of two steps with a mark on the first is one note a bar long.
/// </summary>
let ``a held note on two steps sounds for the whole bar`` () =
    sameItems ([ Sounded(bass, E2), whole 0, whole 4; Sounded(bass, E2), whole 4, whole 8 ], "e2~ ." |> Notes.on bass |> wholesOf 8)

[<Fact>]
/// <summary>
/// A held note sounds over the note that stands in the step after it, and the second note starts at its own step.
/// </summary>
let ``a held note may overlap the note after it`` () =
    let expected = [ Sounded(bass, E2), whole 0, whole 2; Sounded(bass, D2), whole 1, whole 2 ]
    sameItems (expected, "e2~ d2 . ." |> Notes.on bass |> wholesOf 2)

[<Fact>]
/// <summary>
/// Two marks hold a note through two more steps.
/// </summary>
let ``two marks hold a note for three steps`` () =
    sameItems ([ Sounded(bass, E2), whole 0, whole 3; Sounded(bass, E2), whole 4, whole 7 ], "e2~~ . . ." |> Notes.on bass |> wholesOf 8)

[<Fact>]
/// <summary>
/// A note held past the end of the text is cut where the text ends; held across a bar of a text of two bars, it goes on into the second.
/// </summary>
let ``a hold is cut at the end of its text and goes across the end of a bar inside it`` () =
    sameItems ([ Sounded(bass, A1), whole 0, whole 2; Sounded(bass, E2), whole 2, whole 4 ], "a1 e2~" |> Notes.on bass |> wholesOf 4)
    sameItems ([ Sounded(bass, A1), whole 0, whole 2; Sounded(bass, E2), whole 2, whole 6; Sounded(bass, C2), whole 4, whole 6 ], "a1 e2~ | c2 ." |> Notes.on bass |> wholesOf 8)

[<Fact>]
/// <summary>
/// An accent makes the note sound through the accented form of its sound, and an octave mark lifts it.
/// </summary>
let ``an accented note is an accented strike and a caret lifts the octave`` () =
    sameItems ([ Accented(bass, A1), whole 0, whole 2; Sounded(bass, A2), whole 2, whole 4 ], "a1! a1^" |> Notes.on bass |> wholesOf 4)

[<Fact>]
/// <summary>
/// Four hits to a bar sound on the four beats.
/// </summary>
let ``four hits sound on the four beats`` () =
    agree ([ 0..3 ] |> List.map whole, "x x x x" |> Hits.on drum |> beatsOf 0 4)

[<Fact>]
/// <summary>
/// Letters written together share one step: the last step of a bar of four holds four hits of a quarter beat.
/// </summary>
let ``four letters in the last step give a roll of four quarter beats`` () =
    let part = ". . . xxxx" |> Hits.on drum
    agree ([ whole 3; rat 13 4; rat 7 2; rat 15 4 ], beatsOf 0 4 part)
    agree ([ Struck(drum, Normal), whole 3, rat 13 4 ], wholesOf 4 part |> List.truncate 1)

[<Fact>]
/// <summary>
/// A text of two bars is two bars of hits.
/// </summary>
let ``a text of hits of two bars lasts two bars and then repeats`` () =
    agree ([ whole 0; whole 6; whole 8; whole 14 ], "x . | . . x ." |> Hits.on drum |> beatsOf 0 15)

[<Fact>]
/// <summary>
/// Four steps over five beats are a beat and a quarter each, and the cycle is five beats long.
/// </summary>
let ``four steps over five beats put hits at nought and two and a half, then at five and seven and a half`` () =
    let part = "x . x ." |> Hits.over 5<beat> drum
    agree ([ whole 0; rat 5 2; whole 5; rat 15 2 ], beatsOf 0 10 part)
    agree ([ Struck(drum, Normal), whole 0, rat 5 4 ], wholesOf 10 part |> List.truncate 1)

[<Fact>]
/// <summary>
/// Hits over four beats are the hits on a bar.
/// </summary>
let ``a text of hits over four beats is the text on a bar`` () =
    agree ("x . x x" |> Hits.on drum, "x . x x" |> Hits.over 4<beat> drum)

[<Fact>]
/// <summary>
/// Hits over less than a beat are a fault naming the verb, together with the faults of the text.
/// </summary>
let ``hits over no beats are a fault and keep the faults of the text`` () =
    agree ([ BeatsBelowOne("Hits.over", 0) ], "x . x ." |> Hits.over 0<beat> drum |> faultsOf)
    agree (2, "x . q ." |> Hits.over 0<beat> drum |> faultsOf |> List.length)

[<Fact>]
/// <summary>
/// A chord struck on a rhythm sounds all its notes at each hit, each as long as the hit's step.
/// </summary>
let ``a chord on a rhythm sounds its notes together at each hit`` () =
    let part = [ A4; C5; E5 ] |> Chord.on pluck |> Part.rhythm ". . . x . . . . . . x . . . . ."

    let expected =
        [ for start in [ rat 3 4; rat 5 2; rat 19 4; rat 13 2 ] do
              for note in [ A4; C5; E5 ] -> Sounded(pluck, note), start, Rational.add start (rat 1 4) ]

    sameItems (expected, wholesOf 8 part)

[<Fact>]
/// <summary>
/// A rhythm of a bar in place of a chord's own: two bars of rhythm make a cycle of two bars.
/// </summary>
let ``a rhythm of two bars gives the chord a cycle of two bars`` () =
    let part = [ A4; C5 ] |> Chord.on pluck |> Part.rhythm "x . . . | . . . x"
    agree ([ whole 0; whole 7; whole 8 ], beatsOf 0 9 part |> List.distinct)

[<Fact>]
/// <summary>
/// A part that begins with a rest gives its first sounding moment to the rhythm.
/// </summary>
let ``a rhythm strikes what the part strikes first`` () =
    let part = ". c2 e2 ." |> Notes.on bass |> Part.rhythm "x x"
    agree ([ Sounded(bass, C2), whole 0, whole 2; Sounded(bass, C2), whole 2, whole 4 ], wholesOf 4 part)

[<Fact>]
/// <summary>
/// A part with nothing to strike is a fault naming the verb.
/// </summary>
let ``a rhythm over a part that never sounds is a fault`` () =
    agree ([ NothingToStrike "Part.rhythm" ], drum |> Hits.evenly 0<hit> 4<step> |> Part.rhythm "x x" |> faultsOf)

[<Fact>]
/// <summary>
/// A text of hits that cannot be read is a fault of the part and the faults of the part under it are kept.
/// </summary>
let ``a rhythm with a mistake in it carries the mistake`` () =
    let faults = [ A4 ] |> Chord.on pluck |> Part.rhythm "x . y ." |> faultsOf
    agree (1, List.length faults)

[<Fact>]
/// <summary>
/// A text and the typed notes that spell the same music are the same part.
/// </summary>
let ``a text of notes and the typed notes are equal as values`` () =
    agree ("a3 e4 c4 a4" |> Notes.on pluck, [ A3; E4; C4; A4 ] |> Notes.on pluck)
    agree ("a3 e4 c4 a4" |> Notes.over 3<beat> pluck, [ A3; E4; C4; A4 ] |> Notes.over 3<beat> pluck)

[<Fact>]
/// <summary>
/// A text piped straight in is the same part as the text read first.
/// </summary>
let ``a text piped in is the text read first`` () =
    let text = "a1! . a1 c2 . a1^ e2~ . a1 . g1! a1^ . c2 e2~ d2"
    agree (text |> Notes.read |> Notes.on bass, text |> Notes.on bass)
    agree (text |> Notes.read |> Notes.over 3<beat> bass, text |> Notes.over 3<beat> bass)
    agree ([ text |> Notes.read; text |> Notes.read ] |> Notes.inOrder |> Notes.on bass, [ text; text ] |> String.concat " | " |> Notes.on bass)

[<Fact>]
/// <summary>
/// A text of hits that is the even spread is the same part as the spread.
/// </summary>
let ``a text of four hits and the even spread are equal as values`` () =
    agree (drum |> Hits.evenly 4<hit> 4<step>, "x x x x" |> Hits.on drum)
    agree (drum |> Hits.evenly 2<hit> 4<step>, "x . x ." |> Hits.on drum)
    agree (drum |> Hits.evenly 8<hit> 8<step>, "x x x x x x x x" |> Hits.on drum)

[<Fact>]
/// <summary>
/// Named figures put in order are one figure, equal to the text of the same bars.
/// </summary>
let ``figures put in order are the bars of one text`` () =
    let one = "a1 c2" |> Notes.read
    let other = "e2 . g2 ." |> Notes.read
    agree ("a1 c2 | e2 . g2 ." |> Notes.on pluck, [ one; other ] |> Notes.inOrder |> Notes.on pluck)

[<Fact>]
/// <summary>
/// Every fault of a text of notes is carried, each with its bar, step, character and sentence.
/// </summary>
let ``a text of notes with three mistakes carries three faults with places and sentences`` () =
    let expected =
        [ "Notes.on", 1, 2, 4, "h3: no note starts with the letter h at bar 1, step 2, character 4."
          "Notes.on", 2, 2, 12, "fz3: z is neither a sharp (s) nor a flat (b) at bar 2, step 2, character 12; did you mean fs3?"
          "Notes.on", 2, 3, 16, "a: the octave is missing at bar 2, step 3, character 16; did you mean a3?" ]

    agree (expected, notesFaults "a1 h3 | c2 fz3 a | e2")

[<Fact>]
/// <summary>
/// A text read to a named figure carries its faults into the part the figure is played as.
/// </summary>
let ``a faulty named figure carries its fault into the part`` () =
    let figure = "a1 h3" |> Notes.read
    agree (1, figure |> Notes.on pluck |> faultsOf |> List.length)
    agree (1, figure |> Notes.over 3<beat> pluck |> faultsOf |> List.length)

[<Fact>]
/// <summary>
/// A fault of a figure used three times in a list is told once, and the faults of the other figures come with it.
/// </summary>
let ``a faulty figure used three times is told once with the faults of the others`` () =
    let faulty = "a1 h3" |> Notes.read
    let also = "c2 j2" |> Notes.read
    agree (2, [ faulty; faulty; also; faulty ] |> Notes.inOrder |> Notes.on pluck |> faultsOf |> List.length)

[<Fact>]
/// <summary>
/// A text of hits with two mistakes carries two faults with places and sentences.
/// </summary>
let ``a text of hits with two mistakes carries two faults`` () =
    let faults =
        "x y | x q"
        |> Hits.on drum
        |> faultsOf
        |> List.map (fun fault ->
            match fault with
            | Unreadable(verb, found, _) -> verb, found.Place.Bar, found.Place.Step, found.Place.Character
            | other -> failwith $"{other}")

    agree ([ "Hits.on", 1, 2, 3; "Hits.on", 2, 2, 9 ], faults)

[<Fact>]
/// <summary>
/// Texts that cannot be read never throw: an empty text and a text of nothing but a bar are faults.
/// </summary>
let ``an empty text of notes and of hits are faults and not exceptions`` () =
    agree (1, "" |> Notes.on pluck |> faultsOf |> List.length)
    agree (1, "" |> Hits.on drum |> faultsOf |> List.length)
    agree (1, "a1 |" |> Notes.on pluck |> faultsOf |> List.length)

[<Fact>]
/// <summary>
/// Every text of notes written in the approved lines builds a part without a fault, through each verb that takes it.
/// </summary>
let ``every approved text of notes builds a part without a fault`` () =
    let approved =
        [ "a1! . a1 c2 . a1^ e2~ . a1 . g1! a1^ . c2 e2~ d2"
          "a1! . c2! e2 . a1^ g2~ . a1 . e2! a1^ . d2 c2~ g1"
          "a1! . a1 c2 . a1^ e2~ . a1 . g1! a1^ . c2 e2~ d2 | a1! . c2! e2 . a1^ g2~ . a1 . e2! a1^ . d2 c2~ g1"
          "a1! . c2 e2 . g1 a1^ . e2! . a1 c2 . d2 e2~ g1"
          "c3 . e3 . g3 . a3 . c4 . b3 ."
          "a1 . c1 . e1"
          "a3 c4 e4 a4"
          "e4 d4 c4 b3"
          "e4 . g4 b4"
          "a4 . c5 e5" ]

    for text in approved do
        agree (true, (match text |> Notes.on bass with Part.Playable _ -> true | Part.Faulty _ -> false))
        agree (true, (match text |> Notes.over 3<beat> bass with Part.Playable _ -> true | Part.Faulty _ -> false))
        agree (true, (match text |> Notes.read |> Notes.on bass with Part.Playable _ -> true | Part.Faulty _ -> false))

[<Fact>]
/// <summary>
/// Every text of hits written in the approved lines builds a part without a fault, on a bar and over beats.
/// </summary>
let ``every approved text of hits builds a part without a fault`` () =
    let approved = [ "x x x x"; ". x . x"; ". x . x . x . x"; "x x . x x x . x x x . x x x . x"; ". . . xxxx"; "x . x ." ]

    for text in approved do
        agree (true, (match text |> Hits.on drum with Part.Playable _ -> true | Part.Faulty _ -> false))
        agree (true, (match text |> Hits.over 4<beat> drum with Part.Playable _ -> true | Part.Faulty _ -> false))

    agree (true, (match [ A4; C5; E5; G5 ] |> Chord.on pluck |> Part.rhythm ". . . x . . . . . . x . . . . ." with Part.Playable _ -> true | Part.Faulty _ -> false))

[<Fact>]
/// <summary>
/// The two bars of the shorter bass line, in one text and ordered A A B A, are the bars of the two named figures ordered the same way.
/// </summary>
let ``one text of two bars ordered equals two figures ordered`` () =
    let first = "a1! . a1 c2 . a1^ e2~ . a1 . g1! a1^ . c2 e2~ d2"
    let second = "a1! . c2! e2 . a1^ g2~ . a1 . e2! a1^ . d2 c2~ g1"
    let ordered = $"{first} | {second}" |> Notes.on bass |> Part.order [ 1<bar>; 1<bar>; 2<bar>; 1<bar> ]
    let named = [ first |> Notes.read; first |> Notes.read; second |> Notes.read; first |> Notes.read ] |> Notes.inOrder |> Notes.on bass
    agree (beatsOf 0 16 named, beatsOf 0 16 ordered)
