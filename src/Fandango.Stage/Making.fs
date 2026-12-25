namespace Fandango.Stage

open Fonia
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fandango

/// <summary>
/// A sound of a passage, ready for the engine.
/// </summary>
type Voiced =
    {
        /// The number the passage's own events know it by.
        Local: DefinitionId
        /// The sound as Fonia wrote it, by which two sounds are known to be the same.
        Written: Fonia.Patch.Patch
        /// The sound compiled.
        Ready: Definition<Plan>
    }

/// <summary>
/// A passage prepared: its sounds, and its events counted from the start of the bar.
/// </summary>
type Making =
    {
        /// The sounds.
        Timbres: Voiced list
        /// The events, by the numbers of the passage alone.
        Events: Scheduled<DefinitionKey> list
        /// The samples after the start of the bar at which nothing of it sounds any more.
        Lasts: int64
    }

module Making =

    let nothing = { Timbres = []; Events = []; Lasts = 0L }

    /// <summary>
    /// The sounds of a compiled phrase, each with what the engine makes of it.
    /// </summary>
    /// <param name="compiled">The phrase.</param>
    /// <param name="made">What the engine made of its sounds.</param>
    /// <returns>The sounds.</returns>
    let private voiced compiled made =
        compiled.Sounds
        |> List.choose (fun written ->
            made
            |> Definitions.find written.WrittenKey
            |> Option.map (fun found ->
                { Local = written.WrittenKey.Id
                  Written = written.WrittenPatch
                  Ready = found }))

    /// <summary>
    /// The passage prepared from its compiled phrase.
    /// </summary>
    /// <param name="rate">The rate.</param>
    /// <param name="before">The samples before the bar, which are taken off every event.</param>
    /// <param name="compiled">The phrase.</param>
    /// <returns>The passage, or what Fonia refused.</returns>
    let private counted rate before compiled =
        let (SampleRate.Hertz hertz) = rate

        match Score.definitions hertz compiled.Sounds, Score.schedule rate compiled.Events with
        | Ok made, Ok events ->
            let voices = voiced compiled made
            let fades = voices |> List.map (fun voice -> int64 (ReleasePolicy.duration voice.Ready.Release))
            let ends = events |> List.map (fun event -> int64 event.At - before)

            Ok
                { Timbres = voices
                  Events = events |> List.map (fun event -> { event with At = event.At - before * 1L<sample> })
                  Lasts = List.fold max 0L ends + List.fold max 0L fades }
        | Error faults, _ -> Error(faults |> List.map string)
        | _, Error faults -> Error(faults |> List.map string)

    /// <summary>
    /// A passage prepared for the engine.
    /// </summary>
    /// <param name="rate">The samples a second.</param>
    /// <param name="before">The samples a bar lasts at the passage's tempo, for the passage is written as the second bar.</param>
    /// <param name="passage">The passage.</param>
    /// <returns>The passage prepared, or every fault in words.</returns>
    /// <remarks>This is the slow step: the instruments are computed here. No passage depends on another, so many are prepared at once.</remarks>
    /// <example><code>passage |> Making.ofPassage 48000 96000L</code></example>
    let ofPassage rate before passage =
        passage.Struck
        |> Lower.events (passage.Tempo * 1.0<bpm>)
        |> Result.mapError (List.map string)
        |> Result.bind (Score.compile (rate * 1<Hz>) >> Result.mapError (List.map string))
        |> Result.bind (fun compiled ->
            SampleRate.create rate
            |> Result.mapError (string >> List.singleton)
            |> Result.bind (fun found -> compiled |> counted found before))
