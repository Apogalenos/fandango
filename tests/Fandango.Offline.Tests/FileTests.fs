module Fandango.Offline.Tests.FileTests

open System
open System.IO
open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Pieces

/// <summary>
/// Runs a check in a folder made for it under the test's own output directory, and removes the folder after.
/// </summary>
/// <param name="check">The check, given the folder's path.</param>
let inFolder check =
    let folder = Path.Combine(AppContext.BaseDirectory, "written-" + Guid.NewGuid().ToString("N"))
    Directory.CreateDirectory folder |> ignore

    try
        check folder
    finally
        Directory.Delete(folder, true)

let private small = [ [ [ A3; E4 ] |> Notes.on Sounds.pluck ] |> Bars.together 1<bar> ] |> Song.inOrder 120.0<bpm>

[<Fact>]
/// <summary>
/// A good song is written, and the file is a WAV file with a RIFF header.
/// </summary>
let ``a good song writes a file that starts with a RIFF header`` () =
    inFolder (fun folder ->
        let path = Path.Combine(folder, "small.wav")
        Assert.Equal(Ok(), Song.toWav path small |> Result.mapError (fun faults -> $"{faults}"))
        Assert.Equal("RIFF", Text.Encoding.ASCII.GetString(File.ReadAllBytes path, 0, 4)))

[<Fact>]
/// <summary>
/// A folder that does not exist is a typed fault with the path.
/// </summary>
let ``a missing folder is a fault with the path`` () =
    inFolder (fun folder ->
        let path = Path.Combine(folder, "missing", "small.wav")
        Assert.Equal(Error [ DirectoryMissing path ], Song.toWav path small))

[<Fact>]
/// <summary>
/// An empty path is its own fault.
/// </summary>
let ``an empty path is a fault`` () =
    Assert.Equal(Error [ PathEmpty ], Song.toWav "" small)

[<Fact>]
/// <summary>
/// The faults of the song and of the path are reported together.
/// </summary>
let ``a bad tempo and an empty path are reported together`` () =
    let bad = [ [ [ A3; E4 ] |> Notes.on Sounds.pluck ] |> Bars.together 1<bar> ] |> Song.inOrder 0.0<bpm>
    Assert.Equal(Error [ PathEmpty; TempoNotAbove 0.0 ], Song.toWav "  " bad)

[<Fact>]
/// <summary>
/// A path that is a folder cannot be written as a file, and the fault says so without an exception.
/// </summary>
let ``a path that is a folder is a fault`` () =
    inFolder (fun folder ->
        match Song.toWav folder small with
        | Error [ NotAllowedHere _ ] | Error [ NotStored _ ] -> ()
        | other -> failwith $"{other}")
