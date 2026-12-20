namespace Fandango.Oracle

open System
open Fonia

/// <summary>
/// How two arrays of samples differ.
/// </summary>
type Difference =
    | DifferentLengths of first: int * second: int
    | DifferentAt of index: int * first: float32 * second: float32

/// <summary>
/// Why a phrase was not rendered.
/// </summary>
type NotRendered =
    | NotCompiled of faults: PhraseFault list
    | NotRenderedOffline of fault: OfflineFault

module Oracle =

    /// <summary>
    /// Compares two renders bit for bit.
    /// </summary>
    /// <param name="first">The samples that are expected.</param>
    /// <param name="second">The samples that were produced.</param>
    /// <returns>Unit when both have the same length and every sample has the same bits, otherwise the lengths when they differ, or the first index that differs with both values.</returns>
    /// <remarks>
    /// The comparison is of the bits of each sample, never of the numbers within a tolerance: zero and minus zero differ, and a sample that is not a number is the same as itself. Lengths are compared first.
    /// </remarks>
    /// <example>
    /// <code>
    /// Oracle.sameSamples [| 0.0f; 0.5f |] [| 0.0f; 0.5f |]
    /// </code>
    /// </example>
    let sameSamples first second =
        match Array.length first = Array.length second with
        | false -> Error(DifferentLengths(Array.length first, Array.length second))
        | true ->
            Array.zip first second
            |> Array.tryFindIndex (fun (one, other) -> BitConverter.SingleToInt32Bits one <> BitConverter.SingleToInt32Bits other)
            |> Option.map (fun index -> DifferentAt(index, first[index], second[index]))
            |> Option.toList
            |> function
                | [] -> Ok()
                | difference :: _ -> Error difference

    /// <summary>
    /// Renders a Fonia phrase to its samples at 48000 hertz with a stated tail.
    /// </summary>
    /// <param name="tail">The seconds rendered after the last instance is removed, for an echo or a hall to die away.</param>
    /// <param name="phrase">The phrase.</param>
    /// <returns>The samples of the mix, or the faults of the compilation, or the fault of the rendering.</returns>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck
    /// Phrase.note tone A4 1.0&lt;beat&gt; |> Phrase.tempo 120.0&lt;bpm&gt; |> Oracle.rendered 0.5&lt;s&gt;
    /// </code>
    /// </example>
    let rendered tail phrase =
        match Score.compile 48000<Hz> phrase with
        | Error faults -> Error(NotCompiled faults)
        | Ok compiled -> Score.render tail compiled |> Result.mapError NotRenderedOffline
