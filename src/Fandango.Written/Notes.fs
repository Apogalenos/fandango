namespace Fandango

open Fonia.Music
open Fandango.Kernel

module Notes =

    /// <summary>
    /// Notes played on a sound, sharing one bar equally, the bar repeating.
    /// </summary>
    /// <param name="sound">The sound that plays them.</param>
    /// <param name="notes">The notes, in order.</param>
    /// <returns>The part, or a fault when there are no notes.</returns>
    /// <example><code>[ A3; E4; C4; A4 ] |> Notes.on sound</code></example>
    let on sound notes =
        match notes with
        | [] -> Part.failed [ NoNotes "Notes.on" ]
        | _ ->
            Length.make (Units.share (List.length notes))
            |> Result.map (fun step -> notes |> List.map (fun note -> Pattern.value (Sounded(sound, note)) step) |> Pattern.inOrder)
            |> Result.bind Pattern.forever
            |> Part.refused "Notes.on"
            |> Part.ofResult

module Chord =

    /// <summary>
    /// Notes played together on a sound for a bar, the bar repeating.
    /// </summary>
    /// <param name="sound">The sound that plays them.</param>
    /// <param name="notes">The notes.</param>
    /// <returns>The part, or a fault when there are no notes.</returns>
    /// <example><code>[ A4; C5; E5 ] |> Chord.on sound</code></example>
    let on sound notes =
        match notes with
        | [] -> Part.failed [ NoNotes "Chord.on" ]
        | _ ->
            Length.make Time.beatsPerBar
            |> Result.map (fun bar -> notes |> List.map (fun note -> Pattern.value (Sounded(sound, note)) bar) |> Pattern.together)
            |> Result.bind Pattern.forever
            |> Part.refused "Chord.on"
            |> Part.ofResult

module Hits =

    /// <summary>
    /// Hits spread as evenly as the steps allow over one bar, the bar repeating.
    /// </summary>
    /// <param name="hits">How many of the steps sound.</param>
    /// <param name="steps">How many equal steps the bar has.</param>
    /// <param name="sound">The sound that is struck.</param>
    /// <returns>The part, or a fault when the hits are below nought, above the steps, or the steps below one.</returns>
    /// <example><code>sound |> Hits.evenly 5&lt;hit&gt; 16&lt;step&gt;</code></example>
    let evenly hits steps sound =
        let sounding = Units.hitsOf hits
        let count = Units.stepsOf steps

        match sounding >= 0 && count >= 1 && sounding <= count with
        | false -> Part.failed [ HitsOutOfRange(sounding, count) ]
        | true ->
            Length.make (Units.share count)
            |> Result.map (fun step ->
                List.init count (fun index ->
                    match (index * sounding) % count < sounding with
                    | true -> Pattern.value (Struck sound) step
                    | false -> Pattern.rest step)
                |> Pattern.inOrder)
            |> Result.bind Pattern.forever
            |> Part.refused "Hits.evenly"
            |> Part.ofResult
