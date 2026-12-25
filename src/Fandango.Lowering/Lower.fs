namespace Fandango

open Fonia
open Fonia.Music
open Fandango.Kernel

module Lower =

    /// <summary>
    /// The sound of a hit at a level: a soft hit is the sound made soft by Fonia's own strength.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="level">The level.</param>
    /// <returns>The sound to strike.</returns>
    let private struckAt sound level =
        match level with
        | Normal -> sound
        | Soft -> Strength.soft sound

    /// <summary>
    /// The beat an event starts at, moved by its nudge: milliseconds become beats at the tempo, and a start before nought is held at nought.
    /// </summary>
    /// <param name="bpm">The tempo in beats a minute.</param>
    /// <param name="nudge">The nudge in exact milliseconds.</param>
    /// <param name="at">The beat the event starts at.</param>
    /// <returns>The beat to start at, or the fault when the nudge is too large to be a float.</returns>
    let private nudged bpm nudge at =
        match nudge = Rational.zero with
        | true -> Ok at
        | false -> Time.toFloat nudge |> Result.map (fun milliseconds -> max 0.0 (at + milliseconds / 1000.0 * bpm / 60.0))

    /// <summary>
    /// One event that sounds, as the beat it starts at and the phrase it plays.
    /// </summary>
    /// <param name="bpm">The tempo in beats a minute.</param>
    /// <param name="play">The phrase of the event, given how long it sounds.</param>
    /// <param name="event">The event.</param>
    /// <returns>The beat and the phrase, or the fault when a time is too large to be a float.</returns>
    let private placed bpm play event =
        let (Span.Bounds(start, stop)) = event.Part

        Time.toFloat start
        |> Result.bind (nudged bpm event.Nudge)
        |> Result.bind (fun at ->
            Time.toFloat (Rational.subtract stop start)
            |> Result.map (fun length -> at * 1.0<beat>, play (length * 1.0<beat>)))
        |> Result.mapError (fun _ -> TimeBeyondFloat)

    /// <summary>
    /// One event that sounds with what is still to steer it: a nudged note already has its own steerings on it, so that they move with it.
    /// </summary>
    /// <param name="bpm">The tempo in beats a minute.</param>
    /// <param name="play">The phrase of the event, given how long it sounds.</param>
    /// <param name="event">The event.</param>
    /// <returns>The steerings left, with the beat and the phrase, or the fault when a time is too large to be a float.</returns>
    let private steeredAlone bpm play event =
        let (Span.Bounds(start, _)) = event.Part

        placed bpm play event
        |> Result.bind (fun (at, phrase) ->
            match event.Nudge = Rational.zero with
            | true -> Ok(event.Steerings, (at, phrase))
            | false ->
                Moving.onItsNote start event.Steerings phrase
                |> Result.map (fun (left, carried) -> left, (at, carried))
                |> Result.mapError (fun _ -> TimeBeyondFloat))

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
    /// Notes and hits as they are placed in a phrase: those that nothing steers as they are, and those that share what steers them as one phrase from nought.
    /// </summary>
    /// <param name="notes">Each note or hit at its beat, with what steers it.</param>
    /// <returns>The phrases, each at its beat, or every fault.</returns>
    let private carried notes =
        notes
        |> List.groupBy fst
        |> List.map (fun (steerings, group) ->
            let pairs = group |> List.map snd

            match steerings with
            | [] -> Ok pairs
            | _ :: _ ->
                Moving.steered steerings pairs
                |> Result.map (fun phrase -> [ 0.0<beat>, phrase ])
                |> Result.mapError (fun _ -> TimeBeyondFloat))
        |> together
        |> Result.map List.concat

    /// <summary>
    /// The events of a pattern that sound, as a Fonia phrase at a tempo, the instruments' phrases gathered in a given way.
    /// </summary>
    /// <param name="gather">How the pieces of work are done and what they give put one after another, in their order.</param>
    /// <param name="bpm">The tempo in beats a minute.</param>
    /// <param name="events">The events; only those that start inside what was asked sound.</param>
    /// <returns>The phrase, with a note or a hit for each onset, or every fault.</returns>
    /// <example><code>Lower.gathered (List.collect (fun work -> work ())) 120.0&lt;bpm&gt; []</code></example>
    let gathered gather bpm events =
        let atTempo = Phrase.tempo bpm
        let tempo = float bpm

        let sounding = events |> List.filter (fun event -> Pattern.``|Onset|_|`` event |> Option.isSome)

        let onSounds =
            sounding
            |> List.choose (fun event ->
                match event.Value with
                | Strike.Sounded(sound, note) -> Some(event, Phrase.note (Manners.onSound event sound) note)
                | Strike.Accented(sound, note) -> Some(event, Phrase.note (Manners.onSound event (Strength.strong sound)) note)
                | Strike.Struck(sound, level) -> Some(event, fun _ -> Phrase.hit (Performance.strikeable sound |> fun whole -> struckAt whole level |> Manners.onSound event) Strikes.hitPitch)
                | Strike.Beaten _
                | Strike.Performed _ -> None)
            |> List.map (fun (event, play) -> steeredAlone tempo play event)
            |> together
            |> Result.bind carried

        let onInstruments =
            Performance.phrases gather tempo sounding
            |> Result.bind (fun performed ->
                Performance.hits sounding
                |> List.collect (fun (sound, struck) -> struck |> List.map (placed tempo (fun _ -> Phrase.hit sound Strikes.hitPitch)))
                |> together
                |> Result.map (fun hits -> performed @ hits))

        match onSounds, onInstruments with
        | Ok notes, Ok performed -> Ok(notes @ performed |> Phrase.at |> atTempo)
        | first, second ->
            Error(
                [ first; second ]
                |> List.collect (fun outcome ->
                    match outcome with
                    | Ok _ -> []
                    | Error faults -> faults)
            )

    /// <summary>
    /// The events of a pattern that sound, as a Fonia phrase at a tempo.
    /// </summary>
    /// <param name="bpm">The tempo in beats a minute.</param>
    /// <param name="events">The events; only those that start inside what was asked sound.</param>
    /// <returns>The phrase, with a note or a hit for each onset, or every fault.</returns>
    /// <example><code>Lower.events 120.0&lt;bpm&gt; []</code></example>
    let events bpm events =
        events |> gathered (List.collect (fun work -> work ())) bpm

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
        Pattern.query seed window pattern |> events bpm
