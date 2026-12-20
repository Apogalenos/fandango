namespace Fandango.Session

open Fonia
open Fonia.Music
open Fandango.Kernel

/// <summary>
/// The session's pace read as time: Fonia's tempo map, and each stretch of constant pace with the seconds at which it starts.
/// </summary>
type Clock =
    {
        /// Fonia's tempo map, which rounds a beat to a sample.
        Map: TempoMap
        /// Each stretch as its first beat, the seconds at which it starts and the seconds one beat lasts there.
        Stretches: (Rational * Rational * Rational) list
    }

module Clock =

    let rate = 48000<Hz>

    /// <summary>
    /// The exact seconds one beat lasts at a pace.
    /// </summary>
    /// <param name="pace">The pace.</param>
    /// <returns>Sixty over the beats a minute, exactly; nought when the float has no exact value, which a pace never has.</returns>
    let private secondsPerBeat pace =
        let (Pace.Bpm bpm) = pace

        Rational.ofFloat bpm
        |> Option.bind (Rational.divide (Rational.ofInteger 60I))
        |> Option.defaultValue Rational.zero

    /// <summary>
    /// The entries of a pace without the ones that repeat the pace in force.
    /// </summary>
    /// <param name="entries">The entries, ascending, the first of them in force from nought.</param>
    /// <returns>The first pace and the changes, each at its beat.</returns>
    let private changesOf entries =
        match entries with
        | [] -> None
        | first :: later ->
            later
            |> List.fold
                (fun (held, kept) entry ->
                    match entry.Holds = held with
                    | true -> held, kept
                    | false -> entry.Holds, kept @ [ entry ])
                (first.Holds, [])
            |> snd
            |> fun changes -> Some(first.Holds, changes)

    /// <summary>
    /// A beat as a float for Fonia's tempo map, when it is exact.
    /// </summary>
    /// <param name="entry">The entry of a pace.</param>
    /// <returns>The beat as a float and the beats a minute, or the refusal.</returns>
    let private asFloats entry =
        let (Pace.Bpm bpm) = entry.Holds

        Time.toFloat entry.From
        |> Result.map (fun beat -> beat * 1.0<beat>, bpm * 1.0<bpm>)
        |> Result.mapError (fun _ -> [ BeatBeyondFloat entry.From ])

    /// <summary>
    /// The stretches of constant pace with the exact seconds at which each starts.
    /// </summary>
    /// <param name="map">Fonia's tempo map.</param>
    /// <param name="first">The first pace.</param>
    /// <param name="changes">The changes of pace.</param>
    /// <returns>The stretches in order, or the refusal of a beat that Fonia cannot take.</returns>
    let private stretchesOf map first changes =
        let starts = { From = Rational.zero; Holds = first } :: changes

        starts
        |> List.map (fun entry ->
            Beats.ofRational entry.From
            |> Result.map (fun at -> entry.From, TempoMap.seconds map at, secondsPerBeat entry.Holds)
            |> Result.mapError (fun fault -> [ ClockRefused [ fault ] ]))
        |> Gather.all

    /// <summary>
    /// The clock of the session's paces.
    /// </summary>
    /// <param name="entries">The paces from each beat on, ascending; the first is in force from nought whatever its beat, and an entry that repeats the pace in force changes nothing.</param>
    /// <returns>The clock, or the refusal.</returns>
    /// <example><code>[ { From = Rational.zero; Holds = Pace.initial } ] |> Clock.make</code></example>
    let make entries =
        match changesOf entries with
        | None -> Error [ NoPaceGiven ]
        | Some(first, changes) ->
            let (Pace.Bpm firstBpm) = first

            changes
            |> List.map asFloats
            |> Gather.all
            |> Result.bind (fun pairs ->
                TempoMap.make (firstBpm * 1.0<bpm>) pairs |> Result.mapError (fun faults -> [ ClockRefused faults ]))
            |> Result.bind (fun map ->
                stretchesOf map first changes |> Result.map (fun stretches -> { Map = map; Stretches = stretches }))

    /// <summary>
    /// The sample at which a beat falls, by Fonia's own rounding.
    /// </summary>
    /// <param name="beat">The beat, not below nought.</param>
    /// <param name="clock">The clock.</param>
    /// <returns>The sample number at 48000 hertz, or the refusal.</returns>
    /// <example><code>Clock.make [ { From = Rational.zero; Holds = Pace.initial } ] |> Result.bind (Clock.sampleOf Rational.zero)</code></example>
    let sampleOf beat clock =
        Beats.ofRational beat
        |> Result.bind (TempoMap.samples clock.Map rate)
        |> Result.mapError (fun fault -> [ ClockRefused [ fault ] ])

    /// <summary>
    /// The exact beat at which a sample falls: the inverse of the clock's exact time before it is rounded to a sample.
    /// </summary>
    /// <param name="sample">The sample number, not below nought.</param>
    /// <param name="clock">The clock.</param>
    /// <returns>The beat as an exact fraction; the clock's sample of it is the sample given.</returns>
    /// <example><code>Clock.make [ { From = Rational.zero; Holds = Pace.initial } ] |> Result.map (Clock.beatAt 24000L)</code></example>
    let beatAt (sample: int64) clock =
        let seconds =
            Rational.make (bigint sample) (bigint (rate / 1<Hz>))
            |> Option.defaultValue Rational.zero

        let stretch =
            clock.Stretches
            |> List.filter (fun (_, startsAt, _) -> Beat.atMost startsAt seconds)
            |> List.tryLast

        match stretch with
        | None -> Rational.zero
        | Some(beat, startsAt, perBeat) ->
            Rational.divide (Rational.subtract seconds startsAt) perBeat
            |> Option.map (Rational.add beat)
            |> Option.defaultValue beat
