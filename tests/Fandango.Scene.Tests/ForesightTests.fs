module Fandango.Scene.Tests.ForesightTests

open Xunit
open Fandango.Reading
open Fandango.Scene

let private learnt = Lesson.songs |> Foresight.from

/// <summary>
/// The guesses at the place a script marks with a caret sign.
/// </summary>
/// <param name="script">The script, with the sign ‸ where the caret stands.</param>
/// <returns>The guesses.</returns>
let private guesses script =
    let script = string script
    Foresight.at learnt (script.Replace("‸", "")) (script.IndexOf '‸')

/// <summary>
/// The script once the first guess is taken, with the caret sign after what was written.
/// </summary>
/// <param name="script">The script, with the caret sign.</param>
/// <returns>The script. The same one, when there is no guess.</returns>
let private taken script =
    let script = string script

    match guesses script with
    | [] -> script
    | first :: _ ->
        let caret = script.IndexOf '‸'
        script.Substring(0, caret - first.Drops) + first.Adds + "‸" + script.Substring(caret + 1)

let private sounds =
    "let lead = Synth.saw Port.pitch\nlet bass = Synth.sine Port.pitch\nlet pulse = Synth.sine Port.pitch\n"

/// <summary>
/// An empty script is not a blank wall: the first line and a small song are offered.
/// </summary>
[<Fact>]
let ``an empty script offers a first line and a small song`` () =
    let found = guesses "‸"
    Assert.StartsWith("let lead =", (List.head found).Adds)
    Assert.Contains("A small song", found |> List.map _.Label)

/// <summary>
/// After a text of notes that is read, what fits is offered, before a letter is typed.
/// </summary>
[<Fact>]
let ``the next step is offered from what the line holds`` () =
    let first script = script |> guesses |> List.head |> _.Adds
    Assert.Equal("|> Notes.inOrder", first (sounds + "let a = \"a1 . c2 e2\" |> Notes.read\nlet melody = [ a; a ] ‸"))
    Assert.Equal(" |> Notes.on bass", first (sounds + "let bassline = [ \"a1 . c2 e2\" |> Notes.read ] |> Notes.inOrder‸"))
    Assert.Equal("Hits.on pulse", first (sounds + "let kick = \"x . . . x . . .\" |> ‸"))
    Assert.Equal("pulse", first (sounds + "let kick = \"x . . . x . . .\" |> Hits.on ‸"))
    Assert.EndsWith("<bpm>", first (sounds + "let kick = \"x . x .\" |> Hits.on pulse\n[ [ kick ] |> Bars.together 1<bar> ]\n|> Song.inOrder ‸"))

/// <summary>
/// Steps that take something else than what the line holds are not offered.
/// </summary>
[<Fact>]
let ``no step is offered that does not fit`` () =
    let verbs script = guesses script |> List.map _.Label |> String.concat " "
    Assert.DoesNotContain("Song.", verbs (sounds + "let kick = \"x . . . x . . .\" ‸"))
    Assert.DoesNotContain("Notes.", verbs (sounds + "let kick = \"x . . . x . . .\" |> Hits.on pulse ‸"))
    Assert.DoesNotContain("Hits.", verbs (sounds + "let melody = \"a4 . c5 e5\" ‸"))

/// <summary>
/// What is being typed narrows the guesses, and only the word at the caret is replaced.
/// </summary>
[<Fact>]
let ``typing narrows the guesses`` () =
    let found = guesses (sounds + "let kick = \"x . . . x . . .\" |> hi‸")
    Assert.Equal<Guess list>([ { Label = "Hits.on pulse"; Adds = "Hits.on pulse"; Drops = 2; Past = 0 } ], found)
    Assert.Empty(guesses (sounds + "let kick = \"x . . . x . . .\" |> zz‸"))

/// <summary>
/// The parts of the script are brought together in the song, as long as the longest.
/// </summary>
[<Fact>]
let ``the end of the song names the parts of the script`` () =
    let script =
        "let pulse = Synth.sine Port.pitch\nlet boom = \"x . . . | x . . . | x . . . | x . x .\" |> Hits.on pulse\nlet clap = \". . x .\" |> Hits.on pulse\n\n‸"

    let first = guesses script |> List.head
    Assert.StartsWith("[ [ boom; clap ] |> Bars.together 4<bar> ]\n|> Song.inOrder ", first.Adds)

/// <summary>
/// A script that ends in a song asks for nothing more.
/// </summary>
[<Fact>]
let ``nothing is offered after the end of the song`` () =
    for sample in Desk.samples do
        Assert.Empty(guesses (sample.Text.TrimEnd() + "‸"))

/// <summary>
/// The example songs' own names are not needed: a sound with another name gets its line.
/// </summary>
[<Fact>]
let ``a sound with a name of its own is given a line`` () =
    let found = guesses "let growl = Synth.saw Port.pitch\n\n‸"
    Assert.Contains(found, fun guess -> guess.Adds.EndsWith "on growl")

/// <summary>
/// A bar begun is finished as the bar before it goes, in notes the script uses.
/// </summary>
[<Fact>]
let ``a bar of notes is finished in the rhythm and the key of the script`` () =
    let first = guesses "let tune = \"a1 . c2 e2 | g1 . ‸" |> List.head
    let signs = Tunes.barred first.Adds |> List.concat
    Assert.Equal(2, List.length signs)
    Assert.DoesNotContain(".", signs)

    let rest = guesses "let tune = \"a1 . c2 e2 | g1 ‸" |> List.head
    Assert.StartsWith(". ", rest.Adds)

/// <summary>
/// A bar of hits goes on as the bar before it.
/// </summary>
[<Fact>]
let ``a bar of hits goes on as the one before`` () =
    let first = guesses "let kick = \"x . . x . . x . | x . . ‸" |> List.head
    Assert.Equal("x . . x .", first.Adds)

/// <summary>
/// Whatever is offered inside a text can be read, at every place of every text of the example songs.
/// </summary>
[<Fact>]
let ``every sign offered inside a text can be read`` () =
    let texts = [ "a1 . c2 e2 | g2 . e2 c2", NoteText; "x . . x . . x . | x x . x", HitText; "a4! c5~ | b", NoteText ]
    let heard = { Own = []; Others = [ "a1 . c2 e2 | f2 . d2 b1"; "x . x . | x x . ." ] }

    for text, writing in texts do
        for cut in 0 .. String.length text do
            let inside = text.Substring(0, cut)

            for dropped, added in Tunes.next writing heard false inside do
                let whole = (inside.Substring(0, cut - dropped) + added).TrimEnd '"'

                match writing with
                | NoteText -> Assert.True(NotesReader.read whole |> Result.isOk, whole)
                | HitText -> Assert.True(HitsReader.read whole |> Result.isOk, whole)

/// <summary>
/// From nothing, taking the first guess again and again writes a song to its end.
/// </summary>
[<Fact>]
let ``taking the first guess again and again writes a whole song`` () =
    let song =
        "‸"
        |> Seq.unfold (fun script ->
            match taken script with
            | same when same = script -> None
            | next -> Some(next, next))
        |> Seq.truncate 80
        |> Seq.last

    Assert.EndsWith("<bpm>‸", song)
    Assert.DoesNotContain("Song.toWav", song)

/// <summary>
/// A script cut short, or damaged, anywhere never throws, and never offers more than six things.
/// </summary>
[<Fact>]
let ``any place of any script can be asked`` () =
    for text, stride in List.append (Lesson.songs |> List.map (fun song -> song, 7)) (Desk.samples |> List.map (fun song -> song.Text, 61)) do
        for caret in 0..stride .. String.length text do
            Assert.True(List.length (Foresight.at learnt text caret) <= 6)
            Assert.True(List.length (Foresight.at learnt (text.Substring(0, caret)) caret) <= 6)

    for damaged in [ "]"; ")"; "|>"; "let"; "let ="; "= ="; "[ [ ["; "\""; "\"\"\""; "let a = [ ; ; ]"; "|> |>"; "let a = (" ] do
        for caret in -1 .. String.length damaged + 1 do
            Foresight.at learnt damaged caret |> ignore

/// <summary>
/// Nothing is offered in a remark, nor in front of what a line already says.
/// </summary>
[<Fact>]
let ``nothing is offered in a remark or before written text`` () =
    Assert.Empty(guesses "// a remark ‸")
    Assert.Empty(guesses "‸let bass = 1")

/// <summary>
/// The habits of the person come before those of the example songs.
/// </summary>
[<Fact>]
let ``what the person does is offered first`` () =
    let own =
        "let hat = Synth.saw Port.pitch\nlet hats = \"x . x .\" |> Hits.on hat |> Part.ghosts 40<pct>\n" |> Habits.ofScript

    let script = "let hat = Synth.saw Port.pitch\nlet beat = \"x . x .\" |> Hits.on hat "

    let first learnt =
        Foresight.at learnt script (String.length script) |> List.head |> _.Adds

    Assert.Equal("|> Part.ghosts 40<pct>", learnt |> Foresight.knowing own |> first)

/// <summary>
/// Habits written as lines come back the same, and a damaged line is left out.
/// </summary>
[<Fact>]
let ``habits written down come back the same`` () =
    let simple = "let hat = Synth.saw Port.pitch\nlet hats = \"x . x .\" |> Hits.on hat |> Part.swing 60<pct>" |> Habits.ofScript
    Assert.Equal<Habits>(simple, simple |> Habits.lines |> Habits.ofLines)
    Assert.Equal<Habits>(Habits.none, [ ""; "given"; "given\ta\t\tb\tmany"; "other\ta\tb\tc\t1" ] |> Habits.ofLines)

/// <summary>
/// A script that has not changed teaches nothing new.
/// </summary>
[<Fact>]
let ``the same script is learnt from once`` () =
    let habits = Lesson.songs |> List.head |> Habits.ofScript
    Assert.Equal<Habits>(Habits.none, habits |> Habits.beyond habits)
    Assert.Equal<Habits>(habits, habits |> Habits.beyond Habits.none)

/// <summary>
/// Before the script has a sound of its own, notes are offered an instrument, and hits are not.
/// </summary>
[<Fact>]
let ``without a sound the notes are offered an instrument`` () =
    let learnt = Lesson.songs |> Foresight.from
    let offered text = Foresight.at learnt text (String.length text) |> List.map _.Adds
    Assert.Contains("|> Notes.on Synths.warmBass", offered "let a = \"a1 . c2 e2\" |> Notes.read ")
    Assert.DoesNotContain(offered "let a = \"x . x .\" |> Hits.on ", (fun text -> text.Contains "Synths" || text.Contains "Acoustic"))

/// <summary>
/// The first element of a list of figures is a bar of notes, read.
/// </summary>
[<Fact>]
let ``an empty list of figures is offered a first bar`` () =
    let learnt = Lesson.songs |> Foresight.from
    let text = "let melody = [ "
    let first = Foresight.at learnt text (String.length text) |> List.head
    Assert.StartsWith("\"", first.Adds)
    Assert.EndsWith("\" |> Notes.read", first.Adds)

/// <summary>
/// The words the kinds are kept under stay what they were, so habits kept earlier are still read.
/// </summary>
[<Fact>]
let ``habits kept earlier are still read`` () =
    let lines =
        [ "notes"; "hits"; "words"; "figure"; "part"; "section"; "sound"; "song"; "note"; "file"; "nothing"; "unsaid"; "many many figure" ]
        |> List.map (fun kind -> $"after\t{kind}\tPart.swing\tPart.ghosts\t2")

    Assert.Equal<string Set>(Set.ofList lines, lines |> Habits.ofLines |> Habits.lines |> Set.ofList)
    Assert.Equal<Habits>(Habits.none, [ "after\tnonesuch\t\tPart.swing\t1" ] |> Habits.ofLines)
