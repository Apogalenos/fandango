namespace Fandango

open Fonia
open Fonia.Music
open Fandango.Kernel

module Lower =

    let private hitPitch = C1

    /// <summary>
    /// One event that sounds, as the beat it starts at and the phrase it plays.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>The beat and the phrase, or the fault when a time is too large to be a float.</returns>
    let private placed event =
        let (Span.Bounds(start, stop)) = event.Part

        Time.toFloat start
        |> Result.bind (fun at ->
            Time.toFloat (Rational.subtract stop start)
            |> Result.map (fun length ->
                let phrase =
                    match event.Value with
                    | Strike.Sounded(sound, note) -> Phrase.note sound note (length * 1.0<beat>)
                    | Strike.Struck sound -> Phrase.hit sound hitPitch

                at * 1.0<beat>, phrase))
        |> Result.mapError (fun _ -> TimeBeyondFloat)

    /// <summary>
    /// Every result of a list as one result: all the values, or all the faults.
    /// </summary>
    /// <param name="results">The results.</param>
    /// <returns>The values when every result is good, otherwise every fault in order.</returns>
    let private together results =
        let faults =
            results
            |> List.choose (fun outcome ->
                match outcome with
                | Error fault -> Some fault
                | Ok _ -> None)

        match faults with
        | [] -> Ok(results |> List.choose Result.toOption)
        | _ -> Error faults

    /// <summary>
    /// A stretch of a pattern of strikes as a Fonia phrase at a tempo.
    /// </summary>
    /// <param name="seed">The seed of the piece's chance.</param>
    /// <param name="window">The stretch of beats.</param>
    /// <param name="bpm">The tempo in beats a minute.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The phrase, with a note for each onset cut at the end of the window, or every fault.</returns>
    /// <example><code>[ A3; E4 ] |> Notes.on sound |> function Part.Playable pattern -> Lower.span (Seed 0UL) window 120.0&lt;bpm&gt; pattern | Part.Faulty _ -> failwith "faulty"</code></example>
    let span seed window bpm pattern =
        Pattern.query seed window pattern
        |> List.filter (fun event -> Pattern.``|Onset|_|`` event |> Option.isSome)
        |> List.map placed
        |> together
        |> Result.map (fun pairs -> Phrase.at pairs |> Phrase.tempo bpm)
