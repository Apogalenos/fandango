module Fandango.Stage.Tests.VoicesTests

open System
open Xunit
open Fonia
open Fonia.Engine
open Fonia.Music
open Fandango
open Fandango.Stage

/// <summary>
/// The first bar of a song of a few overlapping notes, joined to an engine that has sounded nothing.
/// </summary>
/// <returns>The engine, and when each voice begins and is gone.</returns>
let private begun () =
    let plucked = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck
    let parts = [ [ A3; E4; C4; G4 ] |> Notes.on plucked; [ C3; G3 ] |> Notes.on Synths.darkPad ]

    match [ parts |> Bars.together 1<bar> ] |> Song.inOrder 120.0<bpm> |> Track.cut [ [ "lead"; "pad" ] ] |> Result.map (Track.timed 48000) with
    | Ok(Ok track) ->
        let makings = track |> Track.passages 0 |> List.choose (Making.ofPassage 48000 (Track.bar track) >> Result.toOption)

        let _, sounds, events =
            makings
            |> List.fold
                (fun (numbering, sounds, events) making ->
                    let after, fresh, sent = numbering |> Bridge.joined 4800L making
                    after, sounds @ fresh, events @ sent)
                (Bridge.unnumbered, [], [])

        let held = sounds |> List.fold (fun table sound -> table |> Result.bind (Definitions.register sound)) (Ok Definitions.empty) |> Result.defaultValue Definitions.empty

        match held |> Engine.createDelivering WithVoices 48000 64 0.005 with
        | Ok engine -> engine |> Engine.enter events, makings |> List.collect (Voices.spans 4800L)
        | Error fault -> failwith $"{fault}"
    | other -> failwith $"{other}"

/// <summary>
/// At every block of a bar, before it, in it and after its last fade, as many voices are counted as Fonia holds. No voice ends with a block, for Fonia lets go of those at once.
/// </summary>
[<Fact>]
let ``the voices counted are those Fonia sounds`` () =
    let engine, spans = begun ()

    match Lent.make 481 8 engine with
    | Error fault -> failwith $"{fault}"
    | Ok lent ->
        let output = Memory(Array.zeroCreate 481)

        let onward engine =
            match engine |> Advance.advance lent 481 output with
            | Ok(next, _) -> next
            | Error fault -> failwith $"{fault}"

        let engines = [ 1..1200 ] |> List.scan (fun engine _ -> onward engine) engine |> List.tail
        let fonias = engines |> List.map (Engine.table >> VoiceTable.count)
        let ours = engines |> List.map (fun engine -> spans |> Voices.sounding (int64 (Engine.clock engine) - 1L))
        Assert.Equal<int list>(fonias, ours)
        Assert.Equal((0, 0), (List.head ours, List.last ours))
        Assert.True(List.max ours >= 3)

/// <summary>
/// Voices with a place that move are the heaviest there are, so the trial is made of nothing else.
/// </summary>
/// <param name="channels">The channels of the output.</param>
[<Theory>]
[<InlineData 2>]
[<InlineData 8>]
let ``every voice of the trial has a place and moves`` channels =
    match Room.assumed channels with
    | Error fault -> failwith $"{fault}"
    | Ok layout ->
        let events = 48000 |> Voices.crowd layout |> snd |> List.map _.Event
        let begun = events |> List.choose (fun event -> match event with StartPlaced(_, note, _, _) -> Some note | StartInstance(_, note, _) -> failwith $"{note} has no place" | _ -> None)
        let moved = events |> List.choose (fun event -> match event with RampPlace(note, _, _) -> Some note | _ -> None) |> Set.ofList
        Assert.Equal(96, begun |> List.distinct |> List.length)
        Assert.Equal<Set<InstanceId>>(Set.ofList begun, moved)

/// <summary>
/// The voices a machine can sound follow from the time a trial takes: twice as slow is half as many, there is always room for one, and nothing stands in the way of a fast one.
/// </summary>
[<Fact>]
let ``a slower machine can sound fewer voices`` () =
    let taking seconds =
        let calls = ref 0

        let clock () =
            calls := !calls + 1
            seconds * float !calls

        Room.assumed 8
        |> Result.toOption
        |> Option.bind (fun layout -> 48000 |> Voices.possible clock layout)

    Assert.Equal<int option list>([ Some 1638; Some 163; Some 81; Some 1 ], [ 0.001; 0.01; 0.02; 100.0 ] |> List.map taking)
