module Fandango.Offline.Tests.WholeSongTests

open System
open System.IO
open Xunit
open Fonia
open Fonia.Music
open Fonia.Wav
open Fandango
open Fandango.Oracle
open Fandango.Pieces

/// <summary>
/// The moments of the test song.
/// </summary>
type Moment =
    | Intro
    | Verse
    | Chorus
    | Breakdown
    | Outro

let private bass = [ A1; A1; C2; E2 ] |> Notes.on Sounds.bass

let private kick = Sounds.tick |> Hits.evenly 4<hit> 4<step>

let private hats = Sounds.tick |> Hits.evenly 8<hit> 8<step>

let private pad = [ A3; C4; E4 ] |> Chord.on Sounds.pluck

let private stabs = [ E4; A4 ] |> Notes.on Sounds.pluck |> Part.shift 0.5<beat>

/// <summary>
/// The section of each moment of the song, as the approved form has it.
/// </summary>
/// <param name="moment">The moment.</param>
/// <returns>The section.</returns>
let private arrange moment =
    match moment with
    | Intro -> [ bass; hats ] |> Bars.together 1<bar>
    | Verse -> [ bass; kick; hats ] |> Bars.together 2<bar>
    | Chorus -> [ bass; kick; hats; stabs ] |> Bars.together 2<bar>
    | Breakdown -> [ bass; pad ] |> Bars.together 1<bar>
    | Outro -> [ hats ] |> Bars.together 1<bar>

let private song =
    [ Intro; Verse; Chorus; Verse; Breakdown; Outro ] |> List.map arrange |> Song.inOrder 126.0<bpm>

let private swapped =
    [ Intro; Verse; Outro; Verse; Breakdown; Chorus ] |> List.map arrange |> Song.inOrder 126.0<bpm>

/// <summary>
/// The samples of a phrase rendered by hand through Fonia.
/// </summary>
/// <param name="phrase">The phrase.</param>
/// <returns>The samples.</returns>
let private handSamples phrase =
    Oracle.rendered 2.0<s> phrase |> Result.defaultWith (fun fault -> failwith $"{fault}")

/// <summary>
/// The bytes Fonia writes for samples.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The bytes of the file.</returns>
let private handBytes samples =
    Recording.create 48000 [| samples |]
    |> Result.mapError (fun fault -> $"{fault}")
    |> Result.bind (fun recording -> WavWriter.write recording Float32 |> Result.mapError (fun fault -> $"{fault}"))
    |> Result.defaultWith (fun fault -> failwith $"{fault}")

[<Fact>]
/// <summary>
/// The song of five moments in the approved form renders to the bits of the song written by hand.
/// </summary>
let ``the whole song equals the hand piece bit for bit`` () =
    match Song.rendered song with
    | Ok samples -> Assert.Equal(Ok(), Oracle.sameSamples (handSamples (WholeSong.nineBars ())) samples |> Result.mapError (fun difference -> $"{difference}"))
    | Error faults -> failwith $"{faults}"

[<Fact>]
/// <summary>
/// The file the song writes is the file Fonia writes for the hand piece's samples, byte for byte.
/// </summary>
let ``the file of the whole song equals the bytes of Fonia's writer`` () =
    let expected = handBytes (handSamples (WholeSong.nineBars ()))

    FileTests.inFolder (fun folder ->
        let path = Path.Combine(folder, "song.wav")
        Assert.Equal(Ok(), Song.toWav path song |> Result.mapError (fun faults -> $"{faults}"))
        Assert.True(expected.Span.SequenceEqual(ReadOnlySpan<byte>(File.ReadAllBytes path))))

[<Fact>]
/// <summary>
/// The same moments in another order render differently: the comparison is not vacuous.
/// </summary>
let ``swapping two sections changes the samples`` () =
    match Song.rendered song, Song.rendered swapped with
    | Ok first, Ok second -> Assert.True(Result.isError (Oracle.sameSamples first second))
    | _ -> failwith "a render failed"

[<Fact>]
/// <summary>
/// The swapped song also equals its own hand piece.
/// </summary>
let ``the swapped song equals its hand piece bit for bit`` () =
    match Song.rendered swapped with
    | Ok samples -> Assert.Equal(Ok(), Oracle.sameSamples (handSamples (WholeSong.nineBarsSwapped ())) samples |> Result.mapError (fun difference -> $"{difference}"))
    | Error faults -> failwith $"{faults}"

[<Fact>]
/// <summary>
/// Writing the song twice gives the same bytes.
/// </summary>
let ``rendering twice gives the same bytes`` () =
    match Song.bytes song, Song.bytes song with
    | Ok first, Ok second -> Assert.True(first.Span.SequenceEqual second.Span)
    | _ -> failwith "a render failed"
