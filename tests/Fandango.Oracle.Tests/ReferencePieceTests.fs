module Fandango.Oracle.Tests.ReferencePieceTests

open System
open Xunit
open Fonia
open Fandango.Oracle

let private tail = 1.0<s>

/// <summary>
/// The number of samples of the reference piece of some bars worked out by hand: each bar is four beats at 124 beats a minute at 48000 hertz, the last note ends with the bar, the pluck releases for 0.05 seconds, and the tail follows.
/// </summary>
/// <param name="bars">The number of bars.</param>
/// <returns>The number of samples.</returns>
let private byHand bars =
    int (Math.Round(float bars * 4.0 * 60.0 / 124.0 * 48000.0) + 0.05 * 48000.0 + tail / 1.0<s> * 48000.0)

/// <summary>
/// The samples of the reference piece of some bars, or a failed test.
/// </summary>
/// <param name="bars">The number of bars.</param>
/// <returns>The samples.</returns>
let private samplesOf bars =
    match ReferencePiece.bars bars |> Oracle.rendered tail with
    | Ok samples -> samples
    | Error fault -> failwith $"the reference piece was not rendered: {fault}"

[<Fact>]
/// <summary>
/// The reference piece of one bar renders to the number of samples worked out by hand.
/// </summary>
let ``the reference piece of one bar renders to the number of samples worked out by hand`` () =
    Assert.Equal(byHand 1, Array.length (samplesOf 1))

[<Fact>]
/// <summary>
/// The reference piece of three bars renders to the number of samples worked out by hand, a count whose beats do not fall on a whole sample.
/// </summary>
let ``the reference piece of three bars renders to the number of samples worked out by hand`` () =
    Assert.Equal(byHand 3, Array.length (samplesOf 3))

[<Fact>]
/// <summary>
/// The reference piece rendered twice gives the same samples bit for bit, and they are not silence.
/// </summary>
let ``the reference piece rendered twice gives the same samples bit for bit`` () =
    Assert.Equal(Ok(), Oracle.sameSamples (samplesOf 2) (samplesOf 2))
    Assert.True(samplesOf 2 |> Array.exists (fun sample -> sample <> 0.0f))

[<Fact>]
/// <summary>
/// The reference piece of two bars is not the piece of three: the comparison tells them apart by their lengths.
/// </summary>
let ``the reference pieces of two and of three bars differ by their lengths`` () =
    Assert.Equal(Error(DifferentLengths(byHand 2, byHand 3)), Oracle.sameSamples (samplesOf 2) (samplesOf 3))
