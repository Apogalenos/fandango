namespace Fandango.Stage

open Fonia.Engine
open Fonia.Place
open Fonia.Primitives
open Fandango.Kernel

module Placing =

    let private everywhere = Point.saturated 0.0 1.0 0.0

    let private steps = 4.0

    let private quickSteps = 8.0

    /// <summary>
    /// A spot as Fonia counts it: to the right, upwards, and towards the back.
    /// </summary>
    /// <param name="spot">The spot.</param>
    /// <returns>The point.</returns>
    let private pointOf spot = Point.saturated spot.Right spot.Above -spot.Front

    /// <summary>
    /// The sample at which each note of a passage is gone.
    /// </summary>
    /// <param name="making">The passage.</param>
    /// <returns>The samples, by the notes that are let go. A note that is not has none.</returns>
    /// <example><code>Making.nothing |> Placing.endings</code></example>
    let endings making =
        let fades = making.Timbres |> List.map (fun voice -> voice.Local, ReleasePolicy.duration voice.Ready.Release) |> Map.ofList

        let sounds =
            making.Events
            |> List.choose (fun event ->
                match event.Event with
                | StartInstance(sound, note, _) -> Some(note, sound)
                | _ -> None)
            |> Map.ofList

        making.Events
        |> List.choose (fun event ->
            match event.Event with
            | ReleaseInstance note ->
                let fade = sounds |> Map.tryFind note |> Option.bind (fun sound -> Map.tryFind sound fades) |> Option.defaultValue 0L<sample>
                Some(note, event.At + fade)
            | _ -> None)
        |> Map.ofList

    /// <summary>
    /// The notes of a passage that go through a bus, which Fonia does not place.
    /// </summary>
    /// <param name="making">The passage.</param>
    /// <returns>The notes.</returns>
    let private routed making =
        making.Events
        |> List.choose (fun event ->
            match event.Event with
            | RouteInstance(note, Bus _) -> Some note
            | _ -> None)
        |> Set.ofList

    /// <summary>
    /// The moves that carry a note along its way, one after another for as long as it is heard and moves.
    /// </summary>
    /// <param name="beat">The samples of a beat.</param>
    /// <param name="start">The beat of the song that the bar starts at.</param>
    /// <param name="way">The way.</param>
    /// <param name="note">The note.</param>
    /// <param name="from">The sample of the bar it starts at.</param>
    /// <param name="until">The sample it is gone at.</param>
    /// <returns>The moves, each at its sample. None, when the way stays in one place.</returns>
    let private carried beat start way note from until =
        match Way.still way with
        | true -> []
        | false ->
            let share =
                match way.Arrival, Voyage.lasting way.Voyage < 4.0 with
                | None, false -> steps
                | Some _, _
                | None, true -> quickSteps

            let step = beat / share |> int64 |> max 1L
            let spot at = way |> Way.at (start + float at / beat)

            [ int64 from .. step .. int64 until - 1L ]
            |> List.filter (fun at -> spot at <> spot (at + step))
            |> List.map (fun at -> at * 1L<sample>, RampPlace(note, pointOf (spot (at + step)), step * 1L<sample>))

    /// <summary>
    /// A passage with every note put where it is heard from.
    /// </summary>
    /// <param name="loudspeakers">How many loudspeakers there are.</param>
    /// <param name="beat">The samples of a beat.</param>
    /// <param name="start">The beat of the song that the bar starts at.</param>
    /// <param name="ways">The beat each note is struck at and the way it goes, or none when they come from every loudspeaker alike.</param>
    /// <param name="making">The passage, its events counted from the start of the bar.</param>
    /// <returns>The passage.</returns>
    /// <remarks>
    /// Fonia keeps the power of a sound the same wherever it is, and gives a sound without a place to the loudspeakers in front. On one or two loudspeakers those are all there are. On more, such a sound is put straight above, which a ring of loudspeakers shares alike. All is made three decibels louder, so that on two loudspeakers a sound without a place is as loud as it is on one.
    /// </remarks>
    /// <example><code>Making.nothing |> Placing.placed 2 24000.0 0.0 []</code></example>
    let placed loudspeakers beat start ways making =
        let ends = endings making
        let through = routed making

        let wayAt at =
            match ways with
            | [] -> None
            | _ ->
                let struck = start + float at / beat
                ways |> List.minBy (fun (beat, _) -> abs (beat - struck)) |> snd |> Some

        let started sound note arguments at =
            match wayAt at, Set.contains note through, loudspeakers > 2 with
            | _, true, _
            | None, false, false -> [ StartInstance(sound, note, arguments) ]
            | None, false, true -> [ StartPlaced(sound, note, arguments, everywhere) ]
            | Some found, false, _ -> [ StartPlaced(sound, note, arguments, found |> Way.at (start + float at / beat) |> pointOf) ]

        let levelled note =
            match loudspeakers > 1 with
            | true -> [ SetLevel(TargetInstance note, sqrt 2.0f) ]
            | false -> []

        let moved note at =
            match wayAt at, Set.contains note through with
            | Some found, false -> carried beat start found note at (ends |> Map.tryFind note |> Option.defaultValue (making.Lasts * 1L<sample>))
            | Some _, true
            | None, _ -> []

        let events =
            making.Events
            |> List.collect (fun event ->
                match event.Event with
                | StartInstance(sound, note, arguments) ->
                    let first = started sound note arguments event.At @ levelled note |> List.map (fun one -> event.At, event.Sequence, one)
                    first @ (moved note event.At |> List.map (fun (at, one) -> at, event.Sequence, one))
                | other -> [ event.At, event.Sequence, other ])
            |> List.sortBy (fun (at, sequence, _) -> at, sequence)
            |> List.mapi (fun index (at, _, one) -> { At = at; Sequence = int64 index + 1L; Event = one })

        { making with Events = events }
