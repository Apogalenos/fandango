module Fandango.Host.Tests.MemoryTests

open System.IO
open Xunit
open Fandango.Host
open Fandango.Scene

/// <summary>
/// Does something with the path of a file in a new folder, which is taken away afterwards.
/// </summary>
/// <param name="act">What is done.</param>
let private withFile act =
    let folder = Directory.CreateTempSubdirectory "fandango-memory"

    try
        act (Path.Combine(folder.FullName, "deeper", "habits.txt"))
    finally
        folder.Delete true

let private one = Habits.ofScript "let hat = Synth.saw Port.pitch\nlet hats = \"x . x .\" |> Hits.on hat |> Part.swing 60<pct>"

/// <summary>
/// What is kept is there again in the next session, and adds up.
/// </summary>
[<Fact>]
let ``habits are kept between two sessions`` () =
    withFile (fun path ->
        Assert.Equal<Habits>(Habits.none, (Memory.inFile path).Recall())
        (Memory.inFile path).Keep one
        Assert.Equal<Habits>(one, (Memory.inFile path).Recall())
        (Memory.inFile path).Keep one
        Assert.Equal<Habits>(one |> Habits.adding 1 one, (Memory.inFile path).Recall()))

/// <summary>
/// A place that cannot be written or read holds nothing, and nothing is thrown.
/// </summary>
[<Fact>]
let ``a memory that cannot be reached counts as empty`` () =
    withFile (fun path ->
        Directory.CreateDirectory path |> ignore
        (Memory.inFile path).Keep one
        Assert.Equal<Habits>(Habits.none, (Memory.inFile path).Recall()))

/// <summary>
/// An example song that is played teaches nothing. What the person adds to it does, once.
/// </summary>
[<Fact>]
let ``only what the person wrote is learnt`` () =
    let pupil = Pupil.taughtBy (Memory.inFile "")
    let song = "let hat = Synth.saw Port.pitch\nlet hats = \"x . x .\" |> Hits.on hat"
    let pupil, fresh = pupil |> Pupil.opened song |> Pupil.played song
    Assert.Equal<Habits>(Habits.none, fresh)
    let pupil, fresh = pupil |> Pupil.played (song + " |> Part.swing 60<pct>")
    Assert.Equal<Map<string, int>>(Map [ "60<pct>", 1 ], fresh |> Habits.after (Cue.Given "Part.swing"))
    let _, fresh = pupil |> Pupil.played (song + " |> Part.swing 60<pct>")
    Assert.Equal<Habits>(Habits.none, fresh)

/// <summary>
/// The names of the notes are kept beside the habits. They are the English ones until others are chosen, and where nothing can be read.
/// </summary>
[<Fact>]
let ``the notation is kept between two sessions`` () =
    withFile (fun path ->
        Assert.Equal(Notation.English, (Memory.inFile path).Reads())
        (Memory.inFile path).Choose Notation.Solfège
        Assert.Equal(Notation.Solfège, (Memory.inFile path).Reads())
        Assert.Equal<Habits>(Habits.none, (Memory.inFile path).Recall()))

/// <summary>
/// The sliders of each song are kept by themselves in a file of JSON, and a song that has none is not in it.
/// </summary>
[<Fact>]
let ``the sliders on show are kept between two sessions`` () =
    withFile (fun path ->
        let file = Path.Combine(string (Path.GetDirectoryName path), "sliders.json")
        Assert.Equal<string list>([], (Memory.inFile path).Kept "Copper Orchard")
        (Memory.inFile path).Hold "Copper Orchard" [ "bass · volume"; "lead · cutoff" ]
        (Memory.inFile path).Hold "/songs/a \"b\".fandango" [ "é · level 2" ]
        Assert.Equal<string list>([ "bass · volume"; "lead · cutoff" ], (Memory.inFile path).Kept "Copper Orchard")
        Assert.Equal<string list>([ "é · level 2" ], (Memory.inFile path).Kept "/songs/a \"b\".fandango")
        use json = System.Text.Json.JsonDocument.Parse(File.ReadAllText file)
        Assert.Equal(2, json.RootElement.EnumerateObject() |> Seq.length)
        (Memory.inFile path).Hold "Copper Orchard" []
        Assert.DoesNotContain("Copper", File.ReadAllText file))

/// <summary>
/// A file of sliders that is damaged holds as much as can be read of it, and nothing is thrown.
/// </summary>
[<Fact>]
let ``damaged sliders count as none`` () =
    withFile (fun path ->
        let file = Path.Combine(string (Path.GetDirectoryName path), "sliders.json")
        Directory.CreateDirectory(string (Path.GetDirectoryName path)) |> ignore

        for text, kept in [ "", []; "{ \"a\": [", []; "[1]", []; "{ \"a\": 1 }", []; "{ \"a\": [1, \"b\"] }", [ "b" ] ] do
            File.WriteAllText(file, text)
            Assert.Equal<string list>(kept, (Memory.inFile path).Kept "a"))
