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
    /// The fault of a section that never ends, when there is one at a position counted from one.
    /// </summary>
    /// <param name="position">The position in the list.</param>
    /// <param name="part">The part.</param>
    /// <returns>The fault, or nothing.</returns>
    let private endlessAt position part =
        match part with
        | Part.Faulty _ -> None
        | Part.Playable pattern ->
            match Pattern.extent pattern with
            | Endless -> Some(EndlessInOrder(position + 1))
            | Empty -> None
            | Finite _ -> None

    /// <summary>
    /// Sections played one after another.
    /// </summary>
    /// <param name="parts">The sections, each of which must end.</param>
    /// <returns>The part that is each in turn, or every fault, including a section that never ends.</returns>
    /// <example><code>[ [ A3; E4 ] |> Notes.on sound |> fun part -> [ part ] |> Bars.together 2&lt;bar&gt; ] |> Bars.inOrder</code></example>
    let inOrder parts =
        let endless = parts |> List.indexed |> List.choose (fun (position, part) -> endlessAt position part)

        match Part.joined "Bars.inOrder" parts, endless with
        | Ok patterns, [] -> Part.made (Pattern.inOrder patterns)
        | Ok _, faults -> Part.failed faults
        | Error found, faults -> Part.failed (found @ faults)
