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
    static member Play(sound, figure) = Figure.played sound figure

    /// <summary>
    /// A figure spread over some beats and played on a sound as a part.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="beats">The whole beats the figure is spread over.</param>
    /// <param name="figure">The figure.</param>
    /// <returns>The part.</returns>
    static member Spread(sound, beats, figure) =
        Figure.spread "Notes.over" (Units.wholeBeatsOf beats) figure |> Figure.played sound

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
    static member inline on sound =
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
                    | true -> Pattern.value (Struck(sound, Normal)) step
                    | false -> Pattern.rest step)
                |> Pattern.inOrder)
            |> Result.bind Pattern.forever
            |> Part.refused "Hits.evenly"
            |> Part.ofResult

    /// <summary>
    /// A text of hits read as leaves of a pattern struck on a sound, each hit sounding and each gap silent, the whole repeating.
    /// </summary>
    /// <param name="verb">The verb that asked, named in a fault.</param>
    /// <param name="lasting">What the whole text lasts in beats, given the number of its bars.</param>
    /// <param name="sound">The sound that is struck.</param>
    /// <param name="text">The text.</param>
    /// <returns>The part, or every fault of the text.</returns>
    let private struckFrom verb lasting sound text =
        Texts.hitLeaves verb lasting text
        |> Result.map (fun leaves ->
            leaves
            |> List.map (fun (subdivision, length) ->
                match subdivision with
                | Hit -> Pattern.value (Struck(sound, Normal)) length
                | Gap -> Pattern.rest length)
            |> Pattern.inOrder)
        |> Result.bind (fun pattern -> Pattern.forever pattern |> Part.refused verb)
        |> Part.ofResult

    /// <summary>
    /// A text of hits struck on a sound, a bar of the text to each bar of music, the steps of a bar sharing it equally and the letters of a step sharing the step equally, the whole repeating.
    /// </summary>
    /// <param name="sound">The sound that is struck.</param>
    /// <param name="text">The text: x a hit, a dot nothing, steps separated by blanks, bars by a vertical bar.</param>
    /// <returns>The part, or every fault of the text, each with its bar, step, character and sentence.</returns>
    /// <example><code>"x . x x" |> Hits.on sound</code></example>
    let on sound text =
        struckFrom "Hits.on" (fun bars -> Time.ofBars (Time.ofInt bars)) sound text

    /// <summary>
    /// A text of hits struck on a sound over a number of beats instead of bars, the whole repeating: a text of several bars shares the beats between them.
    /// </summary>
    /// <param name="beats">The whole beats one round lasts, one or more.</param>
    /// <param name="sound">The sound that is struck.</param>
    /// <param name="text">The text, as for Hits.on.</param>
    /// <returns>The part, or the fault of the beats together with every fault of the text.</returns>
    /// <example><code>"x . x ." |> Hits.over 5&lt;beat&gt; sound</code></example>
    let over beats sound text =
        let count = Units.wholeBeatsOf beats

        match count < 1, struckFrom "Hits.over" (fun _ -> Time.ofInt (max count 1)) sound text with
        | false, part -> part
        | true, Part.Faulty faults -> Part.failed (BeatsBelowOne("Hits.over", count) :: faults)
        | true, Part.Playable _ -> Part.failed [ BeatsBelowOne("Hits.over", count) ]
