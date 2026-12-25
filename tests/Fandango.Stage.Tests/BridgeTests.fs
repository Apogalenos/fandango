module Fandango.Stage.Tests.BridgeTests

open System
open Xunit
open Fonia
open Fonia.Engine
open Fonia.Music
open Fonia.Patch
open Fandango
open Fandango.Oracle
open Fandango.Pieces
open Fandango.Stage

let private rate = 48000

/// <summary>
/// The value of a result, or a test that fails with the fault.
/// </summary>
/// <param name="result">The result.</param>
/// <returns>The value.</returns>
let private good result =
    match result with
    | Ok found -> found
    | Error fault -> failwith $"{fault}"

/// <summary>
/// What an engine renders.
/// </summary>
/// <param name="count">How many samples.</param>
/// <param name="engine">The engine, with its events.</param>
/// <returns>The samples.</returns>
let private rendered count engine =
    let lent = Lent.make 512 1 engine |> good

    [ 0 .. 512 .. count - 1 ]
    |> List.mapFold
        (fun running at ->
            let block = Array.zeroCreate (min 512 (count - at))
            let moved, _ = Advance.advance lent block.Length (Memory block) running |> good
            block, moved)
        engine
    |> fst
    |> Array.concat

/// <summary>
/// A song's bars prepared one by one and joined.
/// </summary>
/// <param name="song">The song.</param>
/// <returns>The numbers given, the sounds of each bar that were new, and the events of each bar.</returns>
let private bars song =
    let track = song |> Track.cut [ [ "tune" ] ] |> Result.bind (Track.timed rate) |> good

    [ 0 .. track.Bars - 1 ]
    |> List.collect (fun bar -> track |> Track.passages bar |> List.map (fun passage -> track |> Track.start bar, passage))
    |> List.mapFold
        (fun numbering (at, passage) ->
            let after, sounds, events = numbering |> Bridge.joined at (passage |> Making.ofPassage rate (Track.bar track) |> good)
            (sounds, events), after)
        Bridge.unnumbered

let private song =
    let section notes low bars =
        [ notes |> Notes.on Sounds.pluck
          low |> Notes.on Sounds.bass
          low |> Notes.on Synths.tightBass ]
        |> Bars.together bars

    [ section [ A3; E4; C4 ] [ A1; E2 ] 2<bar>; section [ G3; D4 ] [ G1 ] 1<bar> ] |> Song.inOrder 120.0<bpm>

/// <summary>
/// The bars one after the other are the samples of the whole song, bit for bit.
/// </summary>
[<Fact>]
let ``bars joined one by one sound as the whole song does`` () =
    let engine, count, _ =
        song
        |> Lowered.song
        |> Result.mapError string
        |> Result.bind (Score.compile 48000<Hz> >> Result.mapError string)
        |> good
        |> Fonia.Score.prepare 0.1<s>
        |> good

    let joined, _ = bars song
    let made = joined |> List.collect fst |> List.fold (fun held sound -> held |> Definitions.register sound |> good) Definitions.empty

    let sent =
        Engine.create rate 64 0.005 made
        |> good
        |> Engine.withBusCapacity 16
        |> good
        |> Engine.enter (joined |> List.collect snd)

    let whole = rendered (int count) engine
    Assert.True(whole |> Array.exists (fun sample -> abs sample > 0.01f))
    Assert.Equal(Ok(), sent |> rendered (int count) |> Oracle.sameSamples whole)

/// <summary>
/// The second bar is the first again: the engine holds its sounds, its notes are numbered on, and it stands two seconds later.
/// </summary>
[<Fact>]
let ``a bar heard again brings no new sound and new notes`` () =
    let twice = [ [ [ A3; E4 ] |> Notes.on Sounds.pluck ] |> Bars.together 2<bar> ] |> Song.inOrder 120.0<bpm>
    let joined, _ = bars twice

    let started events =
        events
        |> List.choose (fun event ->
            match event.Event with
            | StartInstance(sound, note, _) -> Some(int64 event.At, sound, note)
            | _ -> None)

    Assert.Equal<int list>([ 1; 0 ], joined |> List.map (fst >> List.length))

    Assert.Equal<(int64 * DefinitionId * InstanceId) list>(
        [ 0L, DefinitionId 1L, InstanceId 1L
          48000L, DefinitionId 1L, InstanceId 2L
          96000L, DefinitionId 1L, InstanceId 3L
          144000L, DefinitionId 1L, InstanceId 4L ],
        joined |> List.collect (snd >> started)
    )

    let sequences = joined |> List.collect (snd >> List.map _.Sequence)
    Assert.Equal<int64 list>(List.distinct sequences, sequences)
