namespace Fandango.Stage

open System
open Fonia
open Fonia.Engine
open Fonia.Music
open Fonia.Place
open Fonia.Primitives
open Fandango

module Voices =

    let private copies = 24

    let private block = 1024

    let private stretch = 2

    let private passes = 32

    let private spared = 0.8

    /// <summary>
    /// When each voice of a passage begins and is gone.
    /// </summary>
    /// <param name="at">The sample at which the bar of the passage starts.</param>
    /// <param name="making">The passage, its events counted from the start of the bar.</param>
    /// <returns>The first sample of each voice and the one after its last, its fade included.</returns>
    /// <example><code>Making.nothing |> Voices.spans 0L</code></example>
    let spans at making =
        let ends = Placing.endings making

        making.Events
        |> List.choose (fun event ->
            match event.Event with
            | StartInstance(_, note, _)
            | StartPlaced(_, note, _, _) ->
                let gone = ends |> Map.tryFind note |> Option.map int64 |> Option.defaultValue making.Lasts
                Some(at + int64 event.At, at + gone)
            | _ -> None)

    /// <summary>
    /// How many voices sound at a sample.
    /// </summary>
    /// <param name="sample">The sample.</param>
    /// <param name="spans">When each voice begins and is gone.</param>
    /// <returns>The number.</returns>
    /// <example><code>[ 0L, 100L; 50L, 200L ] |> Voices.sounding 60L</code></example>
    let sounding sample spans =
        spans |> List.filter (fun (from, until) -> from <= sample && sample < until) |> List.length

    /// <summary>
    /// One long note on each of four usual instruments, every one of which goes round the listener.
    /// </summary>
    /// <returns>The song.</returns>
    let private choir () =
        let pluck = Synth.saw Port.pitch |> Filter.lowPassAt 2000.0<Hz> (Q 1.0) |> Synth.envelope Envelope.pluck

        [ [ [ A1 ] |> Notes.on Synths.tightBass |> Part.circle 1<bar>
            [ C4 ] |> Notes.on Synths.darkPad |> Part.circle 1<bar>
            [ C5 ] |> Notes.on Synths.arpKeys |> Part.circle 1<bar>
            [ A3 ] |> Notes.on pluck |> Part.circle 1<bar> ]
          |> Bars.together 1<bar> ]
        |> Song.inOrder 60.0<bpm>

    /// <summary>
    /// Many voices that begin together, each with a place, and each on its way round the listener.
    /// </summary>
    /// <param name="layout">Where the loudspeakers stand.</param>
    /// <param name="rate">The samples a second.</param>
    /// <returns>The sounds, and the events of ninety-six notes as the player is sent them. None, when the song is refused.</returns>
    /// <example><code>Room.assumed 8 |> Result.map (fun layout -> 48000 |> Voices.crowd layout)</code></example>
    let crowd layout rate =
        choir ()
        |> Track.cut [ [ "bass"; "pad"; "keys"; "pluck" ] ]
        |> Result.toOption
        |> Option.bind (Track.timed rate >> Result.toOption)
        |> Option.map (fun track ->
            let beat = float (Track.bar track) / 4.0

            let _, sounds, events =
                track
                |> Track.entries 0
                |> List.choose (fun entry ->
                    entry.Passage
                    |> Making.ofPassage rate (Track.bar track)
                    |> Result.toOption
                    |> Option.map (Placing.placed (Room.standing layout) beat (Track.beatOf 0) (track |> Track.ways 0 entry)))
                |> List.replicate copies
                |> List.concat
                |> List.fold
                    (fun (numbering, sounds, events) making ->
                        let after, fresh, sent = numbering |> Bridge.joined 0L making
                        after, fresh @ sounds, sent @ events)
                    (Bridge.unnumbered, [], [])

            sounds, events)
        |> Option.defaultValue ([], [])

    /// <summary>
    /// An engine with many voices about to begin together.
    /// </summary>
    /// <param name="layout">Where the loudspeakers stand.</param>
    /// <param name="rate">The samples a second.</param>
    /// <returns>The engine and the number of its voices, or nothing when Fonia refuses.</returns>
    let private crowded layout rate =
        let sounds, events = rate |> crowd layout

        let voices =
            events
            |> List.filter (fun event ->
                match event.Event with
                | StartPlaced _ -> true
                | _ -> false)
            |> List.length

        sounds
        |> List.fold (fun table sound -> table |> Result.bind (Definitions.register sound)) (Ok Definitions.empty)
        |> Result.toOption
        |> Option.bind (Engine.createDelivering WithVoices rate (max 1 voices) 0.005 >> Result.toOption)
        |> Option.map (Engine.enter events >> fun engine -> engine, voices)

    /// <summary>
    /// One block made and placed on the loudspeakers.
    /// </summary>
    /// <param name="clock">Tells the time in seconds, from any start.</param>
    /// <param name="lent">The buffers of the engine.</param>
    /// <param name="mixed">What the voices without a place are mixed into.</param>
    /// <param name="heard">The samples of every loudspeaker.</param>
    /// <param name="listening">Where the listener is.</param>
    /// <param name="engine">The engine.</param>
    /// <param name="placing">The renderer of the loudspeakers.</param>
    /// <returns>The seconds it took to make the block, those it took to place it, the engine and the renderer after it, or nothing when Fonia refuses.</returns>
    let private onward clock lent mixed heard listening (engine, placing) =
        let began = clock ()

        engine
        |> Advance.advance lent block mixed
        |> Result.toOption
        |> Option.bind (fun (after, _) ->
            let made = clock ()

            let placed =
                Lent.stores lent
                |> Seq.fold
                    (fun state store ->
                        state
                        |> Option.bind (fun (from, renderer) ->
                            let samples = DryStore.frames store * Array.length heard / block

                            match SpeakerRenderer.renderStore renderer store listening (Span(heard, from, samples)) with
                            | Rendering.Rendered next -> Some(from + samples, next)
                            | Rendering.Refused _ -> None))
                    (Some(0, placing))

            Lent.clearStores lent
            let ended = clock ()
            placed |> Option.map (fun (_, renderer) -> made - began, ended - made, (after, renderer)))

    /// <summary>
    /// How long each of several short stretches of sound takes, one after another, once the voices have begun.
    /// </summary>
    /// <param name="onward">Makes and places one block.</param>
    /// <param name="start">What the first block goes on from.</param>
    /// <returns>The seconds of each stretch: of making it, or of placing it when that takes longer. None, when Fonia refuses.</returns>
    /// <remarks>A player makes the voices on one thread and places them on another, so the slower of the two is what holds it back.</remarks>
    let private trials onward start =
        let along from =
            [ 1..stretch ]
            |> List.fold
                (fun reached _ ->
                    reached
                    |> Option.bind (fun (making, placing, state) ->
                        onward state |> Option.map (fun (made, placed, next) -> making + made, placing + placed, next)))
                (Some(0.0, 0.0, from))
            |> Option.map (fun (making, placing, next) -> max making placing, next)

        onward start
        |> Option.map (fun (_, _, begun) -> begun |> Seq.unfold along |> Seq.truncate passes |> List.ofSeq)
        |> Option.defaultValue []

    /// <summary>
    /// How many voices this machine can sound in time when every one has a place and moves, found by sounding many of them, unheard, for a moment.
    /// </summary>
    /// <param name="clock">Tells the time in seconds, from any start.</param>
    /// <param name="layout">Where the loudspeakers stand.</param>
    /// <param name="rate">The samples a second of the output.</param>
    /// <returns>The number. Nothing, when Fonia refuses the trial.</returns>
    /// <remarks>
    /// Voices with a place are the heaviest there are, and the more loudspeakers, the heavier. Only sounding is timed, not the beginning of the notes, which takes much longer than a block of them. The quickest stretch counts, for the first ones run code that is not warm yet and others are disturbed, and a fifth of the time is left free.
    /// </remarks>
    /// <example><code>Room.assumed 2 |> Result.map (fun layout -> 48000 |> Voices.possible (fun () -> 0.0) layout)</code></example>
    let possible clock layout rate =
        match rate |> crowded layout, layout |> Room.placed rate (int64 (block * (stretch * passes + 1))) with
        | None, _
        | _, Error _ -> None
        | Some(engine, voices), Ok(listening, placing) ->
            Lent.make block 8 engine
            |> Result.toOption
            |> Option.bind (fun lent ->
                let heard = Array.zeroCreate (block * Layout.channelCount layout)

                match (engine, placing) |> trials (onward clock lent (Memory(Array.zeroCreate block)) heard listening) with
                | [] -> None
                | times ->
                    let lasts = float (stretch * block) / float rate
                    Some(float voices * lasts * spared / max 1e-6 (List.min times) |> int |> max 1))
