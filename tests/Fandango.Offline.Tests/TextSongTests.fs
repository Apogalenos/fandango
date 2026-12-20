module Fandango.Offline.Tests.TextSongTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Oracle
open Fandango.Pieces

let private a = "a1! . a1 c2 . a1^ e2~ . a1 . g1! a1^ . c2 e2~ d2" |> Notes.read

let private b = "a1! . c2! e2 . a1^ g2~ . a1 . e2! a1^ . d2 c2~ g1" |> Notes.read

let private bass = [ a; a; b; a ] |> Notes.inOrder |> Notes.on Sounds.bass

let private kick = "x x x x" |> Hits.on Sounds.tick

let private clap = ". x . x" |> Hits.on Sounds.tick

let private openHat = ". x . x . x . x" |> Hits.on Sounds.tick

let private hats = "x x . x x x . x x x . x x x . x" |> Hits.on Sounds.tick

let private stabs = [ A4; C5; E5; G5 ] |> Chord.on Sounds.pluck |> Part.rhythm ". . . x . . . . . . x . . . . ."

let private pad = [ A4; C5; E5; G5 ] |> Chord.on Sounds.pluck

let private roll = ". . . xxxx" |> Hits.on Sounds.tick |> Part.from 2<bar>

let private build = [ bass; kick; clap |> Part.from 2<bar>; openHat |> Part.from 2<bar>; hats |> Part.from 3<bar>; stabs |> Part.from 4<bar> ] |> Bars.together 4<bar>

let private breakdown = [ bass; pad; roll ] |> Bars.together 2<bar>

let private back = [ bass; kick; clap; openHat; hats; stabs |> Part.from 2<bar> ] |> Bars.together 3<bar>

let private song = [ build; breakdown; back ] |> Song.inOrder 126.0<bpm>

/// <summary>
/// The samples of a phrase rendered by hand through Fonia.
/// </summary>
/// <param name="phrase">The phrase.</param>
/// <returns>The samples.</returns>
let private handSamples phrase =
    Oracle.rendered 2.0<s> phrase |> Result.defaultWith (fun fault -> failwith $"{fault}")

[<Fact>]
/// <summary>
/// The song of the approved form, with its bass read from two texts and ordered A A B A and its hits read from texts, equals the hand piece bit for bit.
/// </summary>
let ``the song written with texts equals the hand piece bit for bit`` () =
    match Song.rendered song with
    | Ok samples -> Assert.Equal(Ok(), Oracle.sameSamples (handSamples (WholeSong.acidShape ())) samples |> Result.mapError (fun difference -> $"{difference}"))
    | Error faults -> failwith $"{faults}"

[<Fact>]
/// <summary>
/// Another order of the figures is another song: the comparison is not vacuous.
/// </summary>
let ``another order of the figures is not the hand piece`` () =
    let other = [ b; a; b; a ] |> Notes.inOrder |> Notes.on Sounds.bass
    let build = [ other; kick; clap |> Part.from 2<bar>; openHat |> Part.from 2<bar>; hats |> Part.from 3<bar>; stabs |> Part.from 4<bar> ] |> Bars.together 4<bar>

    match [ build; breakdown; back ] |> Song.inOrder 126.0<bpm> |> Song.rendered with
    | Ok samples -> Assert.True(Result.isError (Oracle.sameSamples (handSamples (WholeSong.acidShape ())) samples))
    | Error faults -> failwith $"{faults}"

[<Fact>]
/// <summary>
/// A song of three parts each with one mistake in its text reports exactly three faults together, each with its place and its sentence, when the file is asked for.
/// </summary>
let ``a song with three mistakes in three parts reports three faults together`` () =
    let figure = "a1 . h3 e2" |> Notes.read
    let drums = "x x . q" |> Hits.on Sounds.tick
    let chord = [ A4 ] |> Chord.on Sounds.pluck |> Part.rhythm "x . z ."
    let section = [ figure |> Notes.on Sounds.bass; drums; chord ] |> Bars.together 2<bar>

    FileTests.inFolder (fun folder ->
        let path = System.IO.Path.Combine(folder, "faulty.wav")

        match [ section ] |> Song.inOrder 126.0<bpm> |> Song.toWav path with
        | Error faults ->
            let found =
                faults
                |> List.map (fun fault ->
                    match fault with
                    | InPart(Unreadable(verb, read, sentence)) -> verb, read.Place.Bar, read.Place.Step, read.Place.Character, sentence
                    | other -> failwith $"{other}")

            Assert.Equal<(string * int * int * int * string) list>(
                [ "Notes.read", 1, 3, 6, "h3: no note starts with the letter h at bar 1, step 3, character 6."
                  "Hits.on", 1, 4, 7, "q: q belongs to neither a text of notes nor a text of hits at bar 1, step 4, character 7."
                  "Part.rhythm", 1, 3, 5, "z: z belongs to neither a text of notes nor a text of hits at bar 1, step 3, character 5." ],
                found
            )
        | Ok() -> failwith "a song with mistakes was written")

[<Fact>]
/// <summary>
/// A faulty text never throws and no file is written for it.
/// </summary>
let ``a faulty text writes no file`` () =
    FileTests.inFolder (fun folder ->
        let path = System.IO.Path.Combine(folder, "none.wav")
        Assert.True(Result.isError ([ [ "a1 h3" |> Notes.on Sounds.bass ] |> Bars.together 1<bar> ] |> Song.inOrder 126.0<bpm> |> Song.toWav path))
        Assert.False(System.IO.File.Exists path))
