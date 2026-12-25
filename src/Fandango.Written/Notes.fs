namespace Fandango

open Fonia.Music
open Fandango.Kernel
open Fandango.Reading

/// <summary>
/// The verbs of notes that take either a list of notes or a figure piped in: a type with an inline member and one overload for each kind that can be piped.
/// </summary>
type Notes =

    /// <summary>
    /// A figure played on a sound as a part.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="figure">The figure.</param>
    /// <returns>The part.</returns>
    static member Play(sound, figure) = Figure.played (OnSound sound) figure

    /// <summary>
    /// A figure played on an instrument as a part, each round of it one phrase of the instrument.
    /// </summary>
    /// <param name="instrument">The instrument.</param>
    /// <param name="figure">The figure.</param>
    /// <returns>The part.</returns>
    static member Perform(instrument, figure) = Figure.played (OnInstrument { Plays = instrument }) figure

    /// <summary>
    /// A figure spread over some beats and played on a sound as a part.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="beats">The whole beats the figure is spread over.</param>
    /// <param name="figure">The figure.</param>
    /// <returns>The part.</returns>
    static member Spread(sound, beats, figure) =
        Figure.spread "Notes.over" (Units.wholeBeatsOf beats) figure |> Figure.played (OnSound sound)

    /// <summary>
    /// A figure as it is, the one thing a figure piped in needs.
    /// </summary>
    /// <param name="_verb">The verb that asked, which a figure has no use for.</param>
    /// <param name="figure">The figure.</param>
    /// <returns>The same figure.</returns>
    static member Of(_verb: string, figure: Figure) = figure

    /// <summary>
    /// Notes piped in as a figure of one bar shared equally between them.
    /// </summary>
    /// <param name="verb">The verb that asked, named in a fault.</param>
    /// <param name="notes">The notes.</param>
    /// <returns>The figure.</returns>
    static member Of(verb: string, notes: Note list) = Figure.ofNotes verb notes

    /// <summary>
    /// A text of notes piped in, read as a figure: the same as reading it first.
    /// </summary>
    /// <param name="verb">The verb that asked, named in a fault.</param>
    /// <param name="text">The text.</param>
    /// <returns>The figure, or every fault of the text.</returns>
    static member Of(verb, text: string) = Figure.ofText verb text

    /// <summary>
    /// Notes or a figure played on a sound, the figure repeating.
    /// </summary>
    /// <param name="sound">The sound that plays them.</param>
    /// <returns>The function that takes the notes or the figure piped in.</returns>
    /// <example><code>"a3 e4 c4 a4" |> Notes.on sound</code></example>
    static member inline on(sound: Fonia.Sound) =
        fun (piped: ^piped) -> Notes.Play(sound, ((^piped or Notes) : (static member Of : string * ^piped -> Figure) ("Notes.on", piped)))

module Notes =

    /// <summary>
    /// Notes or a figure played on a sound over a number of beats instead of a bar, repeating: the notes of a list share the beats equally.
    /// </summary>
    /// <param name="beats">The whole beats one round lasts, one or more.</param>
    /// <param name="sound">The sound that plays them.</param>
    /// <returns>The function that takes the notes or the figure piped in.</returns>
    /// <example><code>[ A3; C4; E4 ] |> Notes.over 3&lt;beat&gt; sound</code></example>
    let inline over beats sound =
        fun (piped: ^piped) -> Notes.Spread(sound, beats, ((^piped or Notes) : (static member Of : string * ^piped -> Figure) ("Notes.over", piped)))

    /// <summary>
    /// A text of notes read as a named figure: one bar to each bar of the text, the steps of a bar sharing it equally.
    /// </summary>
    /// <param name="text">The text: steps separated by blanks, bars by a vertical bar.</param>
    /// <returns>The figure, or every fault of the text, each with its bar, step, character and sentence.</returns>
    /// <example><code>"a1! . a1 c2" |> Notes.read</code></example>
    let read text = Figure.ofText "Notes.read" text

    /// <summary>
    /// Figures one after another as one figure.
    /// </summary>
    /// <param name="figures">The figures in order.</param>
    /// <returns>The one figure, or every fault of every figure.</returns>
    /// <example><code>Notes.inOrder [ Notes.rest 1&lt;beat&gt;; Notes.rest 2&lt;beat&gt; ]</code></example>
    let inOrder figures = Figure.chained "Notes.inOrder" figures

    /// <summary>
    /// A rest of whole beats as a figure, to put between figures.
    /// </summary>
    /// <param name="beats">The beats, one or more.</param>
    /// <returns>The figure, or a fault when the beats are below one.</returns>
    /// <example><code>Notes.rest 1&lt;beat&gt;</code></example>
    let rest beats = Figure.silence (Units.wholeBeatsOf beats)

    /// <summary>
    /// A figure of a number of bars, each bar made by a function of its number counted from one; the function runs now and what it gave is kept as data.
    /// </summary>
    /// <param name="bars">The bars, one or more.</param>
    /// <param name="make">The function from the number of a bar to its figure.</param>
    /// <returns>The figures of the bars one after another, or a fault when the bars are below one or any bar's figure has a fault.</returns>
    /// <example><code>Notes.byBar 2&lt;bar&gt; (fun bar -> Notes.rest (int bar * 1&lt;beat&gt;))</code></example>
    let byBar bars make =
        let count = Units.barsOf bars

        match Part.barsFault "Notes.byBar" count with
        | [] -> List.init count (fun index -> make (Units.barNumbered (index + 1))) |> Figure.chained "Notes.byBar"
        | faults -> Figure.failed faults

/// <summary>
/// The verb of chords, on a sound or on an instrument: a type with one overload for each kind it can be given.
/// </summary>
type Chord =

    /// <summary>
    /// Notes played together for a bar, the bar repeating.
    /// </summary>
    /// <param name="strike">The strike of a note.</param>
    /// <param name="notes">The notes.</param>
    /// <returns>The part, or a fault when there are no notes.</returns>
    static member private Together(strike, notes) =
        match notes with
        | [] -> Part.failed [ NoNotes "Chord.on" ]
        | _ ->
            Length.make Time.beatsPerBar
            |> Result.map (fun bar -> notes |> List.map (fun note -> Pattern.value (strike note) bar) |> Pattern.together)
            |> Result.bind Pattern.forever
            |> Part.refused "Chord.on"
            |> Part.ofResult

    /// <summary>
    /// Notes played together on an instrument for a bar, the bar repeating.
    /// </summary>
    /// <param name="instrument">The instrument that plays them.</param>
    /// <param name="notes">The notes.</param>
    /// <returns>The part, or a fault when there are no notes.</returns>
    static member Perform(instrument, notes) =
        Chord.Together((fun note -> Performed({ Plays = instrument }, note, Even)), notes)

    /// <summary>
    /// Notes played together on a sound for a bar, the bar repeating.
    /// </summary>
    /// <param name="sound">The sound that plays them.</param>
    /// <returns>The function that takes the notes piped in and gives the part, or a fault when there are no notes.</returns>
    /// <example><code>[ A4; C5; E5 ] |> Chord.on sound</code></example>
    static member on(sound: Fonia.Sound) = fun notes -> Chord.Together((fun note -> Sounded(sound, note)), notes)

/// <summary>
/// The verbs of hits, on a sound or on an instrument: a type with one overload for each kind it can be given.
/// </summary>
type Hits =

    /// <summary>
    /// A hit on a sound.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The strike.</returns>
    static member Of(sound: Fonia.Sound) = Struck(sound, Normal)

    /// <summary>
    /// A hit on an instrument, of the instrument's own length and at its own note.
    /// </summary>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The strike.</returns>
    static member Of(instrument: Fonia.Instrument) = Beaten({ Plays = instrument }, Normal)

    /// <summary>
    /// Hits spread as evenly as the steps allow over one bar, the bar repeating.
    /// </summary>
    /// <param name="hits">How many of the steps sound.</param>
    /// <param name="steps">How many equal steps the bar has.</param>
    /// <param name="strike">The hit.</param>
    /// <returns>The part, or a fault when the hits are below nought, above the steps, or the steps below one.</returns>
    static member Spread(hits, steps, strike) =
        let sounding = Units.hitsOf hits
        let count = Units.stepsOf steps

        match sounding >= 0 && count >= 1 && sounding <= count with
        | false -> Part.failed [ HitsOutOfRange(sounding, count) ]
        | true ->
            Length.make (Units.share count)
            |> Result.map (fun step ->
                List.init count (fun index ->
                    match (index * sounding) % count < sounding with
                    | true -> Pattern.value strike step
                    | false -> Pattern.rest step)
                |> Pattern.inOrder)
            |> Result.bind Pattern.forever
            |> Part.refused "Hits.evenly"
            |> Part.ofResult

    /// <summary>
    /// A text of hits read as leaves of a pattern, each hit sounding and each gap silent, the whole repeating.
    /// </summary>
    /// <param name="verb">The verb that asked, named in a fault.</param>
    /// <param name="lasting">What the whole text lasts in beats, given the number of its bars.</param>
    /// <param name="strike">The hit.</param>
    /// <param name="text">The text.</param>
    /// <returns>The part, or every fault of the text.</returns>
    static member private From(verb, lasting, strike, text) =
        Texts.hitLeaves verb lasting text
        |> Result.map (fun leaves ->
            leaves
            |> List.map (fun (subdivision, length) ->
                match subdivision with
                | Hit -> Pattern.value strike length
                | Gap -> Pattern.rest length)
            |> Pattern.inOrder)
        |> Result.bind (fun pattern -> Pattern.forever pattern |> Part.refused verb)
        |> Part.ofResult

    /// <summary>
    /// A text of hits, a bar of the text to each bar of music.
    /// </summary>
    /// <param name="strike">The hit.</param>
    /// <param name="text">The text.</param>
    /// <returns>The part, or every fault of the text.</returns>
    static member Read(strike, text) =
        Hits.From("Hits.on", (fun bars -> Time.ofBars (Time.ofInt bars)), strike, text)

    /// <summary>
    /// A text of hits over a number of beats, a text of several bars sharing the beats between them.
    /// </summary>
    /// <param name="beats">The whole beats one round lasts.</param>
    /// <param name="strike">The hit.</param>
    /// <param name="text">The text.</param>
    /// <returns>The part, or the fault of the beats together with every fault of the text.</returns>
    static member ReadOver(beats, strike, text) =
        let count = Units.wholeBeatsOf beats

        match count < 1, Hits.From("Hits.over", (fun _ -> Time.ofInt (max count 1)), strike, text) with
        | false, part -> part
        | true, Part.Faulty faults -> Part.failed (BeatsBelowOne("Hits.over", count) :: faults)
        | true, Part.Playable _ -> Part.failed [ BeatsBelowOne("Hits.over", count) ]

    /// <summary>
    /// A text of hits struck on a sound, a bar of the text to each bar of music, the steps of a bar sharing it equally and the letters of a step sharing the step equally, the whole repeating.
    /// </summary>
    /// <param name="sound">The sound that is struck.</param>
    /// <returns>The function that takes the text piped in: x a hit, a dot nothing, steps separated by blanks, bars by a vertical bar. It gives the part, or every fault of the text, each with its bar, step, character and sentence.</returns>
    /// <example><code>"x . x x" |> Hits.on sound</code></example>
    static member on(sound: Fonia.Sound) = fun text -> Hits.Read(Hits.Of sound, text)

module Hits =

    /// <summary>
    /// Hits on a sound or an instrument spread as evenly as the steps allow over one bar, the bar repeating.
    /// </summary>
    /// <param name="hits">How many of the steps sound.</param>
    /// <param name="steps">How many equal steps the bar has.</param>
    /// <returns>The function that takes the sound or the instrument piped in, and gives the part, or a fault when the hits are below nought, above the steps, or the steps below one.</returns>
    /// <example><code>Synths.hat |> Hits.evenly 5&lt;hit&gt; 16&lt;step&gt;</code></example>
    let inline evenly hits steps =
        fun (struck: ^struck) -> Hits.Spread(hits, steps, ((^struck or Hits) : (static member Of : ^struck -> Strike) struck))

    /// <summary>
    /// A text of hits struck on a sound or an instrument over a number of beats instead of bars, the whole repeating: a text of several bars shares the beats between them.
    /// </summary>
    /// <param name="beats">The whole beats one round lasts, one or more.</param>
    /// <param name="struck">The sound or the instrument that is struck.</param>
    /// <returns>The function that takes the text piped in, as for Hits.on, and gives the part, or the fault of the beats together with every fault of the text.</returns>
    /// <example><code>"x . x ." |> Hits.over 5&lt;beat&gt; sound</code></example>
    let inline over beats (struck: ^struck) =
        fun text -> Hits.ReadOver(beats, ((^struck or Hits) : (static member Of : ^struck -> Strike) struck), text)

[<AutoOpen>]
module OnInstruments =

    type Notes with

        /// <summary>
        /// Notes or a figure played on an instrument, the figure repeating: each round of it is one phrase, whose notes answer each other.
        /// </summary>
        /// <param name="instrument">The instrument that plays them.</param>
        /// <returns>The function that takes the notes or the figure piped in.</returns>
        /// <remarks>It stands beside the type and not in it so that F# takes a player it knows nothing about to be a sound. A note outside the instrument's range is played as the nearest of the same name inside it.</remarks>
        /// <example><code>"a2 a2 c3 e3" |> Notes.on Synths.warmBass</code></example>
        static member inline on(instrument: Fonia.Instrument) =
            fun (piped: ^piped) -> Notes.Perform(instrument, ((^piped or Notes) : (static member Of : string * ^piped -> Figure) ("Notes.on", piped)))

    type Chord with

        /// <summary>
        /// Notes played together on an instrument for a bar, the bar repeating: the chord is one phrase of the instrument.
        /// </summary>
        /// <param name="instrument">The instrument that plays them.</param>
        /// <returns>The function that takes the notes piped in and gives the part, or a fault when there are no notes.</returns>
        /// <example><code>[ A3; C4; E4 ] |> Chord.on Acoustic.acousticGrandPiano</code></example>
        static member on(instrument: Fonia.Instrument) = fun notes -> Chord.Perform(instrument, notes)

    type Hits with

        /// <summary>
        /// A text of hits struck on an instrument, a bar of the text to each bar of music, the whole repeating: each hit is the instrument at its own note, for its own length.
        /// </summary>
        /// <param name="instrument">The instrument that is struck.</param>
        /// <returns>The function that takes the text piped in, and gives the part, or every fault of the text.</returns>
        /// <example><code>". x . x" |> Hits.on Synths.snare</code></example>
        static member on(instrument: Fonia.Instrument) = fun text -> Hits.Read(Hits.Of instrument, text)
