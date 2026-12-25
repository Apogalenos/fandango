module Fandango.Reading.Tests.RepeatTests

open Xunit
open Fonia.Music
open Fandango.Reading
open Fandango.Reading.Tests.Fixtures

/// <summary>
/// The sentences of the faults of a text of notes.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The sentences.</returns>
let private wrongs text =
    match NotesReader.read text with
    | Ok bars -> failwith $"read without a fault: {bars}"
    | Error faults -> faults |> List.map Fault.sentence

/// <summary>
/// A repeat at the end of a bar says what the bar holds that many times, and a percent sign says the bar before again: each text means what it means written out.
/// </summary>
[<Fact>]
let ``a text with repeats means what it means written out`` () =
    let pairs =
        [ "a1 :4", "a1 a1 a1 a1"
          ". a1! c2~ . :2", ". a1! c2~ . . a1! c2~ ."
          "a1 c2 | %", "a1 c2 | a1 c2"
          "a1 :2 | % | % | c2", "a1 a1 | a1 a1 | a1 a1 | c2" ]

    for short, long in pairs do
        same (NotesReader.read long |> good |> meanings, NotesReader.read short |> good |> meanings)

/// <summary>
/// Hits, strengths and pedal texts read the same repeats.
/// </summary>
[<Fact>]
let ``every kind of text reads the repeats`` () =
    same (HitsReader.read ". xx . xx | . xx . xx" |> good |> meanings, HitsReader.read ". xx :2 | %" |> good |> meanings)
    same (StrengthsReader.read "50 70 50 70 | 50 70 50 70" |> good |> meanings, StrengthsReader.read "50 70 :2 | %" |> good |> meanings)
    same (PedalReader.read "x ~ x ~ | x ~ x ~" |> good |> meanings, PedalReader.read "x ~ :2 | %" |> good |> meanings)

/// <summary>
/// A repeated step is numbered where it is played and keeps the character it was written at, so that a light falls on the sign the player typed.
/// </summary>
[<Fact>]
let ``a repeated step keeps the character it was written at`` () =
    let places = NotesReader.read "a1 c2 :2 | %" |> good |> List.collect _.Steps |> List.map _.Place

    same (
        [ placeOf 1 1 1; placeOf 1 2 4; placeOf 1 3 1; placeOf 1 4 4
          placeOf 2 1 1; placeOf 2 2 4; placeOf 2 3 1; placeOf 2 4 4 ],
        places
    )

/// <summary>
/// Sixty-four times is the most, and twice the least.
/// </summary>
[<Fact>]
let ``a bar is repeated from twice to sixty-four times`` () =
    Assert.Equal(64, NotesReader.read "a1 :64" |> good |> List.collect _.Steps |> List.length)
    same ([ ":65: a bar's contents are repeated from 2 to 64 times at bar 1, step 2, character 4; did you mean :64?" ], wrongs "a1 :65")
    same ([ ":1: a bar's contents are repeated from 2 to 64 times at bar 1, step 2, character 4; did you mean :2?" ], wrongs "a1 :1")
    same ([ ":: a bar's contents are repeated from 2 to 64 times at bar 1, step 2, character 4; did you mean :2?" ], wrongs "a1 :")

/// <summary>
/// A repeat out of its place is told with its place, once, whatever else is wrong.
/// </summary>
[<Fact>]
let ``a repeat out of its place is a fault with its place`` () =
    same ([ ":4: a repeat ends its bar at bar 1, step 2, character 4." ], wrongs "a1 :4 c2")
    same ([ ":4: the bar has nothing before the repeat at bar 1, step 1, character 1." ], wrongs ":4")
    same ([ "%: there is no bar before this one at bar 1, step 1, character 1." ], wrongs "% | a1")
    same ([ "%: a % is a bar of its own at bar 2, step 2, character 9." ], wrongs "a1 | c2 %")
    same ([ "h3: no note starts with the letter h at bar 1, step 1, character 1." ], wrongs "h3 :4 | %")

/// <summary>
/// Notes joined by plus signs are one step, each with its own marks.
/// </summary>
[<Fact>]
let ``notes joined by plus signs are one chord`` () =
    let expected =
        Stacked
            [ { Note = A3; Accented = false; Held = 0 }
              { Note = C4; Accented = true; Held = 0 }
              { Note = E4; Accented = false; Held = 2 } ]

    same ([ [ expected; Silent ] ], NotesReader.read "a3+c4!+e4~~ ." |> good |> meanings)

/// <summary>
/// A chord with a mistake is one fault, with the chord as it should have been.
/// </summary>
[<Fact>]
let ``a chord with a mistake says what it should have been`` () =
    same ([ "a3+: a + stands between two notes of a chord at bar 1, step 1, character 1; did you mean a3?" ], wrongs "a3+")
    same ([ "a3++e4: a + stands between two notes of a chord at bar 1, step 1, character 1; did you mean a3+e4?" ], wrongs "a3++e4")
    same ([ "a3+c+e4: the octave is missing at bar 1, step 1, character 1; did you mean a3+c3+e4?" ], wrongs "a3+c+e4")
    same ([ "+: a + stands between two notes of a chord at bar 1, step 1, character 1." ], wrongs "+")

/// <summary>
/// One character taken away, doubled or exchanged anywhere in a text with every new sign never throws, and a fault always lies inside the text or just after it.
/// </summary>
[<Fact>]
let ``damaged repeats and chords never throw`` () =
    let text = "a3+c4~+e4 . :4 | % | f3! :16"
    let signs = [ ":"; "%"; "+"; "|"; " "; "."; "4"; "x" ]

    let damaged =
        [ for at in 0 .. String.length text - 1 do
              text.Remove(at, 1)
              text.Insert(at, string text[at])
              for sign in signs do
                  text.Remove(at, 1).Insert(at, sign) ]

    for wounded in damaged do
        match NotesReader.read wounded with
        | Ok bars -> Assert.NotEmpty bars
        | Error faults -> Assert.All(faults, fun fault -> Assert.InRange(fault.Place.Character, 1, String.length wounded + 1))
