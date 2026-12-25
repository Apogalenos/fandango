namespace Fandango

open Fonia.Music
open Fandango.Kernel

module Parts =

    /// <summary>
    /// Parts played together.
    /// </summary>
    /// <param name="parts">The parts.</param>
    /// <returns>The part that is all of them at once, or every fault of every part.</returns>
    /// <example><code>[ [ A3; E4 ] |> Notes.on sound; [ C4 ] |> Chord.on sound ] |> Parts.together</code></example>
    let together parts =
        Part.joined "Parts.together" parts
        |> Result.map Pattern.together
        |> Part.ofResult

module Bars =

    /// <summary>
    /// Parts played together for a number of bars: a section. What is still sounding at the end is cut off.
    /// </summary>
    /// <param name="bars">The bars the section lasts.</param>
    /// <param name="parts">The parts.</param>
    /// <returns>The section, or every fault of the bars and of every part.</returns>
    /// <example><code>[ [ A3; E4 ] |> Notes.on sound ] |> Bars.together 4&lt;bar&gt;</code></example>
    let together bars parts =
        let count = Units.barsOf bars
        let own = Part.barsFault "Bars.together" count

        match own, Part.joined "Bars.together" parts with
        | [], Ok patterns ->
            Part.made (Pattern.gated Rational.zero (Some(Time.ofBars (Time.ofInt count))) (Pattern.together patterns))
        | _, Ok _ -> Part.failed own
        | _, Error faults -> Part.failed (own @ faults)

    /// <summary>
    /// Parts played one after another; a part that repeats for ever is played through once.
    /// </summary>
    /// <param name="parts">The parts or sections.</param>
    /// <returns>The part that is each in turn, or every fault of every part.</returns>
    /// <remarks>Once through is one round of the part: the longest round when several play together, and a whole round after it enters when it enters late. What still sounds there is cut off.</remarks>
    /// <example><code>[ [ A3; E4 ] |> Notes.on sound; [ C4 ] |> Notes.on sound ] |> Bars.inOrder</code></example>
    let inOrder parts =
        Part.joined "Bars.inOrder" parts
        |> Result.map (List.map Pattern.once >> Pattern.inOrder)
        |> Part.ofResult
