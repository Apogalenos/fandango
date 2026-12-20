module Fandango.Fonia.Tests.ReadmePieceTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia
open Fonia.Music

/// <summary>
/// Fonia's README piece: a riff of four notes repeated four times at 124 beats a minute.
/// </summary>
/// <returns>The phrase.</returns>
let private readmePiece () =
    let lead =
        Synth.saw Port.pitch
        |> Filter.lowPass Port.cutoff (Q 0.8)
        |> Synth.envelope Envelope.pluck

    [ A4, 0.5<beat>; C5, 0.5<beat>; E5, 1.0<beat>; D5, 2.0<beat> ]
    |> Phrase.notes lead
    |> Phrase.repeat 4
    |> Phrase.tempo 124.0<bpm>

/// <summary>
/// The samples of the README piece at 48000 hertz with a tail of two seconds, or a failed test.
/// </summary>
/// <returns>The samples.</returns>
let private readmeSamples () =
    match readmePiece () |> Score.compile 48000<Hz> with
    | Error faults -> failwith $"the README piece was refused: {faults}"
    | Ok compiled ->
        match Score.render 2.0<s> compiled with
        | Error fault -> failwith $"the README piece was not rendered: {fault}"
        | Ok samples -> samples

/// <summary>
/// The SHA-256 of the bytes of some samples, in capital hexadecimal.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The hash as 64 hexadecimal digits.</returns>
let private hashOf samples =
    samples
    |> Array.map BitConverter.SingleToInt32Bits
    |> Array.collect (fun bits -> BitConverter.GetBytes bits)
    |> SHA256.HashData
    |> Convert.ToHexString

/// <summary>
/// The number of samples worked out by hand: the sixteen beats of the piece at 124 beats a minute at 48000 hertz, the
/// fade of the pluck's release of 0.05 seconds, and the tail of two seconds.
/// </summary>
/// <returns>The number of samples.</returns>
let private samplesByHand () =
    let pieceEnds = 16.0 * 60.0 / 124.0 * 48000.0
    let fade = 0.05 * 48000.0
    let tail = 2.0 * 48000.0
    int (Math.Round pieceEnds + fade + tail)

/// <summary>
/// The README piece renders to the number of samples worked out from its tempo, its length and its tail.
/// </summary>
[<Fact>]
let ``the README piece renders to the number of samples worked out by hand`` () =
    Assert.Equal(samplesByHand (), Array.length (readmeSamples ()))

/// <summary>
/// Rendering the README piece twice gives the same samples, bit for bit.
/// </summary>
[<Fact>]
let ``the README piece rendered twice gives the same samples bit for bit`` () =
    let bitsOf samples = samples |> Array.map BitConverter.SingleToInt32Bits
    Assert.True((bitsOf (readmeSamples ()) = bitsOf (readmeSamples ())))

/// <summary>
/// The hash of the samples of the README piece is written to a file beside the test, so that two builds of the same
/// test, one against the package and one against the source, can be compared.
/// </summary>
[<Fact>]
let ``the hash of the README piece's samples is written beside the test`` () =
    let hash = readmeSamples () |> hashOf
    let path = Path.Combine(AppContext.BaseDirectory, "readme-piece.sha256")
    File.WriteAllText(path, hash)
    printfn $"readme-piece.sha256 {hash}"
    Assert.Equal(64, String.length hash)
    Assert.Equal(hash, File.ReadAllText path)
