module Fandango.Host.Tests.ShelfTests

open System.Collections.Concurrent
open System.IO
open System.Text.RegularExpressions
open Xunit
open Fandango.Host
open Fandango.Scene

/// <summary>
/// The lines of a script that no person is to see in Fandango: those that stand above a script, and the one that writes a file of sound.
/// </summary>
/// <param name="script">What an editor shows.</param>
/// <returns>The lines. None, in a script as it should be shown.</returns>
let unwanted script =
    (string script).Split '\n'
    |> Array.filter (fun line -> Regex.IsMatch(line, @"^\s*(//\s*)?(#|open\b|Fandango \d)|Song\.toWav"))
    |> List.ofArray

let private kept =
    "#r \"nuget: Fandango, 0.4.0-local.3\"\n\nopen System\nopen System.IO\nopen Fonia\nopen Fonia.Music\nopen Fandango\n\n"
    + "let song = [ [ a ] |> Bars.together 1<bar> ] |> Song.inOrder 120.0<bpm>\n\nsong |> Song.toWav \"kept.wav\"\n"

let files =
    let song = SongFile.written { Opens = [ "open Fonia.Patch" ]; Body = "let song = 1\n" }

    [ "/songs/Rain.fandango", song
      "/songs/Ready.fandango", song.Replace("// open", "open").Replace("// #r", "#r")
      "/songs/Kept.fsx", kept ]

/// <summary>
/// A shelf that keeps its songs in memory.
/// </summary>
/// <param name="songs">The songs it begins with, by path.</param>
/// <returns>The shelf, and what it holds.</returns>
let inMemory songs =
    let held = ConcurrentDictionary(Map.ofList songs)

    { Load =
        fun path ->
            match held.TryGetValue path with
            | true, text -> SongFile.read text |> Result.mapError ShelfFault.Strange
            | false, _ -> Error ShelfFault.Missing
      Store =
        fun path score ->
            held[path] <- SongFile.written score
            Ok()
      Songs = fun _ -> held.Keys |> Seq.sort |> List.ofSeq
      Own = fun () -> held.Keys |> Seq.filter (fun path -> path.EndsWith ".fsx") |> Seq.map (fun path -> "Kept", SongFile.read held[path] |> Result.defaultValue { Opens = []; Body = held[path] }) |> List.ofSeq },
    held

/// <summary>
/// Does something in a new folder, which is taken away afterwards.
/// </summary>
/// <param name="act">What is done.</param>
let private withFolder act =
    let folder = Directory.CreateTempSubdirectory "fandango-shelf"

    try
        act folder.FullName
    finally
        folder.Delete true

let private shelf = Shelf.onDisk ()

/// <summary>
/// A song that needs nothing above it.
/// </summary>
/// <param name="script">The script.</param>
/// <returns>The song.</returns>
let private scored script = { Opens = []; Body = script }

/// <summary>
/// A song saved over another takes its place whole, and nothing is left beside it.
/// </summary>
[<Fact>]
let ``a song is saved and opened again`` () =
    withFolder (fun folder ->
        let path = Path.Combine(folder, "Rain ♯1.fandango")
        Assert.Equal(Error ShelfFault.Missing, shelf.Load path)
        Assert.Equal(Ok(), shelf.Store path (scored "let first = 1\nlet more = 2\n"))
        Assert.Equal(Ok(), shelf.Store path (scored "let é = 1\n"))
        Assert.Equal(Ok(scored "let é = 1\n"), shelf.Load path)
        Assert.StartsWith("// Fandango 1\n// #r \"nuget: Fandango\"\n// open Fonia\n", File.ReadAllText path)
        Assert.Equal<string list>([ path ], Directory.GetFiles folder |> List.ofArray)
        Assert.Equal<string list>([ path ], shelf.Songs folder))

/// <summary>
/// A link to a song stays a link when the song is saved through it.
/// </summary>
[<Fact>]
let ``saving through a link keeps the link`` () =
    withFolder (fun folder ->
        let path, link = Path.Combine(folder, "Rain.fandango"), Path.Combine(folder, "Link.fandango")
        shelf.Store path (scored "let a = 1") |> ignore
        File.CreateSymbolicLink(link, path) |> ignore
        Assert.Equal(Ok(), shelf.Store link (scored "let a = 2"))
        Assert.Equal(Ok(scored "let a = 2"), shelf.Load path)
        Assert.NotNull((FileInfo link).LinkTarget))

/// <summary>
/// What cannot be opened or saved gives its reason as a sentence, and nothing is thrown.
/// </summary>
[<Fact>]
let ``a song that cannot be opened or saved says why`` () =
    withFolder (fun folder ->
        let sound = Path.Combine(folder, "sound.fandango")
        File.WriteAllBytes(sound, [| 0xFFuy; 0xFEuy; 0x00uy; 0xD8uy |])
        Assert.Equal(Error(ShelfFault.Strange FileFault.NotText), shelf.Load sound)
        Assert.Equal(Error ShelfFault.Nowhere, shelf.Store (Path.Combine(folder, "nowhere", "a.fandango")) (scored ""))
        Assert.True(shelf.Load folder |> Result.isError)
        Assert.True(shelf.Store folder (scored "") |> Result.isError)
        Assert.True(shelf.Load "" |> Result.isError)
        Assert.Empty(shelf.Songs(Path.Combine(folder, "nowhere")))
        Assert.Equal("sound.fandango is not a Fandango song.", ShelfFault.Strange FileFault.NotText |> Shelf.said sound))

/// <summary>
/// A typed name gets the ending of a song, and a tilde is the person's own folder.
/// </summary>
[<Fact>]
let ``a typed path is made whole`` () =
    Assert.Equal("Rain.fandango", Shelf.pointed " Rain ")
    Assert.Equal("Rain.txt", Shelf.pointed "Rain.txt")
    Assert.EndsWith("/songs/Rain.fandango", Shelf.pointed "~/songs/Rain")
    Assert.False((Shelf.pointed "~/songs/Rain").StartsWith '~')

/// <summary>
/// A person's own script is offered without the lines above it, and they are kept for playing it.
/// </summary>
[<Fact>]
let ``a script for F# Interactive is offered without its first lines and its last`` () =
    withFolder (fun folder ->
        let own = Directory.CreateDirectory(Path.Combine(folder, "songs", "private"))
        File.WriteAllText(Path.Combine(own.FullName, "kept.fsx"), kept)

        match Shelf.own folder with
        | [ "Kept", score ] ->
            Assert.Empty(unwanted score.Body)
            Assert.StartsWith("let song", score.Body)
            Assert.Equal<string list>([ "open System"; "open System.IO" ], score.Opens)
        | others -> failwith $"{others}"

        Assert.Equal(kept, File.ReadAllText(Path.Combine(own.FullName, "kept.fsx"))))

/// <summary>
/// The songs of the repository show no line that belongs to the file and not to the song.
/// </summary>
[<Fact>]
let ``no example song shows its first lines or writes a file of sound`` () =
    for title, score in Desk.songs do
        Assert.True(List.isEmpty (unwanted score.Body), $"{title}: {unwanted score.Body}")
        Assert.Contains("open Fonia.Patch", score.Opens)

/// <summary>
/// Only a song that the desk offers is prepared before it is played: a file from elsewhere runs nothing until it is asked to, whatever its name.
/// </summary>
[<Fact>]
let ``only a song of the list is prepared ahead`` () =
    let title, score = List.head Desk.songs
    let listed = score |> Paper.unfiled title
    Assert.Equal(Some score, listed |> Shelf.ahead Desk.songs score.Body)
    Assert.Equal(None, score |> Paper.filed $"/elsewhere/{title}.fandango" |> Shelf.ahead Desk.songs score.Body)
    Assert.Equal(None, Paper.blank |> Shelf.ahead Desk.songs "")
