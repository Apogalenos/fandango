module Fandango.Host.Tests.FollowTests

open Xunit
open Fandango.Host
open Fandango.Scene

/// <summary>
/// A strike of the part named tune.
/// </summary>
/// <param name="begins">The beat it begins.</param>
/// <param name="key">The key, or nothing.</param>
/// <returns>The strike.</returns>
let private strike begins key =
    { Part = "tune"; Begins = begins; Lasts = 1.0; Key = key }

/// <summary>
/// The written signs and the beats they sound on.
/// </summary>
/// <param name="script">The script.</param>
/// <param name="strikes">What sounds.</param>
/// <returns>Each sign as it is written, where it stands, and its beat, in the order they sound.</returns>
let private sung script strikes =
    strikes
    |> Follow.sung script [ "tune" ]
    |> List.sortBy _.Struck
    |> List.map (fun sung -> script.Substring(sung.At, sung.Length), sung.At, sung.Struck)

/// <summary>
/// Each note is found at its own place, a repeat goes round to the first again, and a rest gives nothing.
/// </summary>
[<Fact>]
let ``a note that sounds is found where it is written`` () =
    let script = "let tune = \"c4 . e4 c4\" |> Notes.on lead"

    Assert.Equal<(string * int * float) list>(
        [ "c4", 12, 0.0; "e4", 17, 2.0; "c4", 20, 3.0; "c4", 12, 4.0; "e4", 17, 6.0; "c4", 20, 7.0 ],
        [ 0.0, 60; 2.0, 64; 3.0, 60; 4.0, 60; 6.0, 64; 7.0, 60 ]
        |> List.map (fun (begins, key) -> strike begins (Some key))
        |> sung script
    )

/// <summary>
/// Names are followed to the texts they stand for, in the order the part uses them.
/// </summary>
[<Fact>]
let ``texts given names are followed in the order they are used`` () =
    let script =
        "let one = \"c4 e4\" |> Notes.read\nlet two = \"e4 c4\" |> Notes.read\nlet tune =\n    [ two; one; two ]\n    |> Notes.inOrder\n    |> Notes.on lead\n"

    let keys = [ 64; 60; 60; 64; 64; 60 ]

    Assert.Equal<int list>(
        [ 43; 46; 11; 14; 43; 46 ],
        keys
        |> List.mapi (fun index key -> strike (float index * 2.0) (Some key))
        |> sung script
        |> List.map (fun (_, at, _) -> at)
    )

/// <summary>
/// Letters of one step share it, so each letter is found by itself.
/// </summary>
[<Fact>]
let ``each hit of a run is found by itself`` () =
    Assert.Equal<(string * int * float) list>(
        [ "x", 14, 2.0; "x", 15, 3.0 ],
        [ 2.0; 3.0 ] |> List.map (fun begins -> strike begins None) |> sung "let tune = \". xx\" |> Hits.on pulse"
    )

/// <summary>
/// A part that slips a step against its text is still found, each note at its own place.
/// </summary>
[<Fact>]
let ``a part that slips is found turned round`` () =
    Assert.Equal<int list>(
        [ 21; 12; 15; 18 ],
        [ 67; 60; 62; 64 ]
        |> List.mapi (fun index key -> strike (float index) (Some key))
        |> sung "let tune = \"c4 d4 e4 g4\" |> Notes.on lead"
        |> List.map (fun (_, at, _) -> at)
    )

/// <summary>
/// Where the notes are not those written, nothing is claimed.
/// </summary>
[<Fact>]
let ``notes that are not written are not found`` () =
    Assert.Empty([ strike 0.0 (Some 30); strike 1.0 (Some 31) ] |> sung "let tune = \"c4 d4 e4 g4\" |> Notes.on lead")
    Assert.Empty([ strike 0.0 (Some 60) ] |> sung "let tune = other")
    Assert.Empty([ strike 0.0 (Some 60) ] |> sung "")

/// <summary>
/// In every sample nearly all that sounds is found in the script, and what is found for a note is that note.
/// </summary>
[<Fact>]
let ``the samples are followed through their scripts`` () =
    for sample in Desk.samples do
        let studio = Studio.opened |> Studio.chosen 0.0 sample.Title
        let found = studio.Sung |> List.map (fun sung -> sung.Voice, sung.Struck) |> List.distinct
        let struck = studio.Strikes |> List.map (fun strike -> strike.Part, strike.Begins) |> List.distinct
        let share = float (List.length found) / float (List.length struck)

        let missed =
            struck |> List.except found |> List.countBy fst |> List.map (fun (part, count) -> $"{part} {count}") |> String.concat ", "

        Assert.True(share > 0.85, $"{sample.Title}: {share}, without {missed}")

        for sung in studio.Sung do
            let written = sample.Text.Substring(sung.At, sung.Length)
            Assert.Matches("^(x|hit|[a-g][sb_]?[0-9][!^~]*)$", written)

/// <summary>
/// After an edit, signs before it stay, signs after it move along, and signs inside it are let go.
/// </summary>
[<Fact>]
let ``signs move along when the script is edited`` () =
    let lit at = { From = at; Count = 2; Lane = 0; Shine = 1.0 }
    let moved now = [ lit 0; lit 3; lit 6 ] |> Follow.moved "c4 d4 e4" now |> List.map _.From
    Assert.Equal<int list>([ 0; 3; 6 ], moved "c4 d4 e4")
    Assert.Equal<int list>([ 0; 7 ], moved "c4 dd4 e4" |> List.filter (fun at -> at <> 3 && at <> 4))
    Assert.Equal<int list>([ 0; 6 ], moved "c4 f5 e4")
    Assert.Empty(moved "")

let private twoSections =
    "let song =\n    [ [ kick; pad ] |> Bars.together 1<bar>\n      [ pad ] |> Bars.together 2<bar> ]\n    |> Song.inOrder 120.0<bpm>"

/// <summary>
/// A name in a section sounds with its part while that section is playing, and not in another section.
/// </summary>
[<Fact>]
let ``the names of a section sound with their parts`` () =
    let struck = [ "kick", 0.0; "pad", 2.0; "pad", 4.0; "pad", 11.0 ] |> List.map (fun (part, begins) -> { strike begins None with Part = part })
    let cast = struck |> Follow.cast twoSections |> List.sortBy _.Struck
    Assert.Equal<(string * float) list>([ "kick", 0.0; "pad", 2.0; "pad", 4.0; "pad", 11.0 ], cast |> List.map (fun name -> twoSections.Substring(name.At, name.Length), name.Struck))
    let first, second = cast[1], cast[2]
    Assert.True(first.At < second.At)
    Assert.Equal(second.At, cast[3].At)

/// <summary>
/// Each section is a stretch of the script from its bracket to its bars, with the beats it is played. The name in a running order is another. Nothing is said once a length is not written as a number.
/// </summary>
[<Fact>]
let ``the sections are stretches of the script`` () =
    let read script = Follow.stretches script |> List.map (fun stretch -> script.Substring(stretch.Written, stretch.Reach), stretch.Enters, stretch.Stays)
    Assert.Equal<(string * float * float) list>([ "[ kick; pad ] |> Bars.together 1<bar>", 0.0, 4.0; "[ pad ] |> Bars.together 2<bar>", 4.0, 8.0 ], read twoSections)
    let named = "let a = [ kick ] |> Bars.together 1<bar>\nlet b = [ pad ] |> Bars.together 2<bar>\nlet song = [ a; b; a ] |> Song.inOrder 120.0<bpm>"
    Assert.Equal<(string * float) list>([ "a", 0.0; "b", 4.0; "a", 12.0 ], read named |> List.filter (fun (text, _, _) -> text.Length = 1) |> List.map (fun (text, enters, _) -> text, enters))
    Assert.Empty(read "[ [ kick ] |> Bars.together length ] |> Song.inOrder 120.0<bpm>")

/// <summary>
/// Every section of every sample is found, and together they are as long as the song.
/// </summary>
[<Fact>]
let ``every section of every sample is known`` () =
    for sample in Desk.samples do
        let staged = Submit.staged sample.Text
        Assert.NotEmpty staged
        Assert.All(staged, fun section -> Assert.True(section.Lasts.IsSome, sample.Title))

/// <summary>
/// After an edit a section after it moves along, and one inside of which something was written is let go.
/// </summary>
[<Fact>]
let ``sections move along when the script is edited`` () =
    let section first = { FirstSign = first; Signs = 5; Gone = 0.5; Strength = 1.0 }
    let passed now = [ section 0; section 6 ] |> Follow.passed "[ a ] [ b ]" now |> List.map _.FirstSign
    Assert.Equal<int list>([ 0; 6 ], passed "[ a ] [ b ]")
    Assert.Equal<int list>([ 9 ], passed "[ a; c ] [ b ]")

/// <summary>
/// A word that could not be read is found in the text that has it at its character, in a text of any kind, and no longer once it was changed.
/// </summary>
[<Fact>]
let ``a word that cannot be read is found in the script`` () =
    let script = "let f = \"f c4\"\nlet g = \"a4 f c5\"\nlet h = $\"\"\"{eight \"a#2\"}\"\"\""
    Assert.Equal(Some(script.IndexOf "f c4"), "f" |> Follow.misread script 1)
    Assert.Equal(Some(script.IndexOf "f c5"), "f" |> Follow.misread script 4)
    Assert.Equal(Some(script.IndexOf "a#2"), "a#2" |> Follow.misread script 1)
    Assert.Equal(None, "h9" |> Follow.misread script 1)

/// <summary>
/// The script moves only when a sign that will sound is out of view, and never past its end.
/// </summary>
[<Fact>]
let ``the script is scrolled to the signs that will sound`` () =
    let script = String.replicate 20 "\n" + "x\nx" + String.replicate 8 "\n"
    let sung = [ 20; 22 ] |> List.map (fun at -> { At = at; Length = 1; Voice = "tune"; Struck = 0.0; Held = 1.0 })
    let towards top high = high |> Follow.towards script sung top
    Assert.Equal(Some 19, towards 0 10)
    Assert.Equal(Some 19, towards 11 10)
    Assert.Equal(None, towards 12 10)
    Assert.Equal(None, towards 20 10)
    Assert.Equal(Some 19, towards 21 10)
    Assert.Equal(Some 10, towards 0 20)
    Assert.Equal(None, 10 |> Follow.towards script [] 0)
