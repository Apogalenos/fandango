module Fandango.Host.Tests.CompletionTests

open System
open System.IO
open Xunit
open Fandango.Scene
open Fandango.Host

/// <summary>
/// A caret inside a text of notes asks for the offers of that text, and not for names.
/// </summary>
[<Fact>]
let ``a caret inside a text of notes asks for the offers`` () =
    let text = "\"a"
    let expected = [ "a" ] |> Offer.complete NoteText { Line = 0; Column = 1 } |> List.map _.Label

    match Completion.asked text (String.length text) with
    | Music rows -> Assert.Equal(String.concat "\n" expected, rows |> List.map _.Shown |> String.concat "\n")
    | Asked.Names -> Assert.Equal("offers", "names")

/// <summary>
/// A caret inside a text of hits asks for the offers of hits.
/// </summary>
[<Fact>]
let ``a caret inside a text of hits asks for the hit offers`` () =
    let text = "\"x\" |> Hits.on"
    let at = text.IndexOf 'x' + 1
    let expected = [ "x" ] |> Offer.complete HitText { Line = 0; Column = 1 } |> List.map _.Label

    match Completion.asked text at with
    | Music rows -> Assert.Equal(String.concat "\n" expected, rows |> List.map _.Shown |> String.concat "\n")
    | Asked.Names -> Assert.Equal("offers", "names")

/// <summary>
/// A caret after a dot, outside a music text, asks the compiler.
/// </summary>
[<Fact>]
let ``a caret after a name asks for names`` () =
    let text = "let melody = [ A3 ] |> Notes."

    match Completion.asked text (String.length text) with
    | Asked.Names -> Assert.Equal(0, Completion.typed text (String.length text))
    | Music _ -> Assert.Equal("names", "offers")

/// <summary>
/// The script the compiler reads carries the opens the editor does not show.
/// </summary>
[<Fact>]
let ``the script the compiler reads opens Fandango`` () =
    let script, lines = Completion.prepared [] [ "open Fonia.Patch" ] "let melody = []"
    Assert.Contains("open Fonia", script)
    Assert.Contains("open Fonia.Music", script)
    Assert.Contains("open Fandango\nopen Fonia.Patch\nlet melody", script)
    Assert.Contains("let melody = []", script)
    Assert.True(lines > 0)

/// <summary>
/// The compiler this program carries answers with the names that follow a dot, and again after the text changes.
/// </summary>
[<Fact>]
let ``the compiler answers with the names after a dot`` () =
    let names = Names.fromCompiler ()

    let after text =
        match names.Ask { Opens = []; Text = text; Offset = String.length text } |> Async.RunSynchronously with
        | Offered found -> found
        | Overtaken -> [ "overtaken" ]
        | Unavailable reason -> [ reason ]

    let first = after "let melody = [ A3 ] |> Notes."
    let again = after "let melody = [ A4 ] |> Notes."
    names.Close()
    Assert.Contains("read", first)
    Assert.Contains("read", again)

/// <summary>
/// What has been typed keeps the names that begin with it first, then those that hold it, whatever the case.
/// </summary>
[<Fact>]
let ``what has been typed narrows the names`` () =
    let names = [ "A0"; "Compare"; "Part"; "parts" ]
    Assert.Equal<string list>([ "Part"; "parts"; "Compare" ], names |> Names.narrowed "par")
    Assert.Equal<string list>(names, names |> Names.narrowed "")
    Assert.Empty([] |> Names.narrowed "par")

/// <summary>
/// A word begun is answered with the names in reach, those of the song and those of the lines above it, and the words of the language. A module of a song that is not finished answers too.
/// </summary>
[<Fact>]
let ``a word begun is answered with the names of the song and of the language`` () =
    let names = Names.fromCompiler ()

    let at text =
        match names.Ask { Opens = [ "open Fonia.Synth" ]; Text = text; Offset = String.length text } |> Async.RunSynchronously with
        | Offered found -> found
        | Overtaken -> [ "overtaken" ]
        | Unavailable reason -> [ reason ]

    let begun = at "let melody = [ A3 ] |> Notes.read\nlet other = m"
    let module' = at "let sound = Synth."
    names.Close()
    Assert.Contains("melody", begun)
    Assert.Contains("Synth", begun)
    Assert.Contains("match", begun)
    Assert.Contains("saw", module')
    Assert.DoesNotContain("match", module')
