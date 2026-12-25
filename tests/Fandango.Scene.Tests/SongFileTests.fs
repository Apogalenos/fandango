module Fandango.Scene.Tests.SongFileTests

open Xunit
open Fandango.Scene

let private head =
    "// Fandango 1\n// #r \"nuget: Fandango\"\n// open Fonia\n// open Fonia.Music\n// open Fandango\n\n"

/// <summary>
/// A song that needs nothing above it but what every song has.
/// </summary>
/// <param name="script">The script.</param>
/// <returns>The song.</returns>
let private scored script = { Opens = []; Body = script }

/// <summary>
/// What is saved is what is opened again, to the letter.
/// </summary>
/// <param name="script">The script.</param>
[<Theory>]
[<InlineData("")>]
[<InlineData("\n")>]
[<InlineData("\n\nlet a = 1")>]
[<InlineData("let a = 1\n\n\n")>]
[<InlineData("// open the window\nlet a = 1\n")>]
[<InlineData("// Fandango 1\nlet a = \"é ♯ 🎵\"")>]
let ``a script comes back from its file as it was`` script =
    Assert.Equal(head + script, script |> scored |> SongFile.written)
    Assert.Equal(Ok(scored script), script |> scored |> SongFile.written |> SongFile.read)

/// <summary>
/// A file whose first lines were uncommented to run it opens as the same song.
/// </summary>
[<Fact>]
let ``a file made ready for F# Interactive opens as the same song`` () =
    let ready = (SongFile.written (scored "let a = 1\n")).Replace("// #r", "#r").Replace("// open", "open")
    Assert.Equal(Ok(scored "let a = 1\n"), SongFile.read ready)
    Assert.Equal(Ok(scored "let a = 1\n"), ready.Replace("nuget: Fandango", "nuget: Fandango, 0.3.0") |> SongFile.read)

/// <summary>
/// Every line above a script is taken off it and kept beside it, and nothing else is.
/// </summary>
[<Fact>]
let ``the lines above a script are kept apart from it`` () =
    let read opens script text = Assert.Equal(Ok { Opens = opens; Body = script }, SongFile.read text)
    read [ "open System" ] "let a = 1" "// Fandango 1\nopen Fonia\nopen System\n\nlet a = 1"
    read [ "open Fonia.Patch"; "open Fandango.Tracker" ] "let a = 1" (head.TrimEnd '\n' + "\n// open Fonia.Patch\n\nopen Fandango.Tracker\n\nlet a = 1")
    read [ "open System" ] "// open System.IO\nlet a = 1" "#r \"nuget: Fandango, 0.4.0\"\n\nopen System\nopen Fonia\n\n// open System.IO\nlet a = 1"
    read [] "let a = 1" "let a = 1"
    read [] "\nlet a = 1" "\nlet a = 1"
    read [] "// Fandango is fun\nlet a = 1" "// Fandango is fun\nlet a = 1"
    read [] "" ""
    read [] "let a = 1\nlet b = 2" "\uFEFF// Fandango 1\r\n// open Fonia\r\n\r\nlet a = 1\r\nlet b = 2"

/// <summary>
/// The last line that writes a file of sound is taken off, alone on its line or at the end of a pipeline, and only there.
/// </summary>
[<Fact>]
let ``a song does not end by writing a file of sound`` () =
    let body text = SongFile.read text |> Result.map _.Body
    Assert.Equal(Ok "let song = 1\n", body "let song = 1\n\nsong |> Song.toWav \"a.wav\"\n")
    Assert.Equal(Ok "[ a ]\n|> Song.inOrder 120.0<bpm>\n", body "[ a ]\n|> Song.inOrder 120.0<bpm>\n|> Song.toWav \"a.wav\"")
    Assert.Equal(Ok "let a = \"Song.toWav\"", body "let a = \"Song.toWav\"")

/// <summary>
/// A file of a later format, or one that is not text, is refused with its reason.
/// </summary>
[<Fact>]
let ``what cannot be opened says why`` () =
    Assert.Equal(Error(FileFault.Newer 2), SongFile.read "// Fandango 2\nlet a = 1")
    Assert.Equal(Error FileFault.NotText, SongFile.read "RIFF\000\000WAVE")

/// <summary>
/// A damaged file gives a script or a reason, and nothing is thrown.
/// </summary>
[<Fact>]
let ``a damaged file never throws`` () =
    let whole = SongFile.written (scored "let a = 1\n")

    for index in 0 .. whole.Length - 1 do
        for damaged in [ whole.Remove(index, 1); whole.Insert(index, string whole[index]); whole.Remove(index, 1).Insert(index, "\n") ] do
            match SongFile.read damaged with
            | Ok score -> Assert.DoesNotContain('\r', score.Body)
            | Error(FileFault.Newer format) -> Assert.True(format > 1)
            | Error FileFault.NotText -> failwith "It is text."

/// <summary>
/// Each example song is a file as the window writes one.
/// </summary>
[<Fact>]
let ``the example songs are files of this format`` () =
    for title, sample in Desk.songs do
        use stream = typeof<Sheet>.Assembly.GetManifestResourceStream(title + SongFile.ending)
        use reader = new System.IO.StreamReader(stream)
        Assert.Equal(reader.ReadToEnd(), SongFile.written sample)

/// <summary>
/// A song is changed when its script is no longer what was opened or saved.
/// </summary>
[<Fact>]
let ``a song knows whether it has been saved`` () =
    let paper = scored "let a = 1\n" |> Paper.filed "/songs/Rain.fandango"
    Assert.Equal("Rain", Paper.called paper)
    Assert.False(paper |> Paper.changed "let a = 1\r\n")
    Assert.True(paper |> Paper.changed "let a = 2\n")
    Assert.False(Paper.blank |> Paper.changed "")
    Assert.Equal("New song", Paper.called Paper.blank)
    Assert.Equal(None, (scored "let a = 1" |> Paper.filed "/songs/kept.fsx").Place)
