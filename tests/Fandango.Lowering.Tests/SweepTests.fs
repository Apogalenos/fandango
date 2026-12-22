module Fandango.Lowering.Tests.SweepTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Oracle

let private bass =
    let sound = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 4.0) |> Synth.envelope Envelope.pluck |> Synth.level 0.15
    [ 0..15 ] |> List.map (fun beat -> float beat * 1.0<beat>, Phrase.note sound A1 1.0<beat>) |> Phrase.at

/// <summary>
/// A phrase at 120 rendered to its samples.
/// </summary>
/// <param name="phrase">The phrase.</param>
/// <returns>The samples.</returns>
let private samples phrase =
    match phrase |> Phrase.tempo 120.0<bpm> |> Oracle.rendered 1.0<s> with
    | Ok found -> found
    | Error fault -> failwith $"{fault}"

/// <summary>
/// The bass carried by a movement of its cut-off.
/// </summary>
/// <param name="sweep">The movement.</param>
/// <returns>The phrase.</returns>
let private swept sweep =
    match Flow.acts Port.cutoff sweep with
    | Ok acts -> bass |> Phrase.steer (acts |> List.map (fun (at, act) -> (Time.toFloat at |> Result.defaultValue nan) * 1.0<beat>, act))
    | Error faults -> failwith $"{faults}"

[<Fact>]
/// <summary>
/// A climb of two bars and a fall of one render to the bits of the same movement written by hand, and the filter is heard to move.
/// </summary>
let ``a rise then a fall equals the hand piece bit for bit`` () =
    let hand =
        bass
        |> Phrase.steer
            [ 0.0<beat>, Steer.towards Port.cutoff (Fonia.Flow.between 350.0<Hz> 2000.0<Hz> |> Fonia.Flow.lastingBeats 8.0<beat>)
              8.0<beat>, Steer.towards Port.cutoff (Fonia.Flow.between 2000.0<Hz> 500.0<Hz> |> Fonia.Flow.lastingBeats 4.0<beat>) ]

    let written = Flow.rise 350.0<Hz> 2000.0<Hz> 2<bar> |> Flow.thenFall 500.0<Hz> 1<bar> |> swept |> samples

    Assert.Equal(Ok(), Oracle.sameSamples (samples hand) written |> Result.mapError (fun difference -> $"{difference}"))
    Assert.True(Oracle.sameSamples (samples bass) written |> Result.isError)

[<Fact>]
/// <summary>
/// A held cut-off renders to the bits of a sound whose filter was set there from the start.
/// </summary>
let ``a held value equals the value set by hand bit for bit`` () =
    let hand = bass |> Phrase.steer [ 0.0<beat>, Steer.set Port.cutoff 240.0<Hz> ]
    let written = Flow.hold 240.0<Hz> |> swept
    Assert.Equal(Ok(), Oracle.sameSamples (samples hand) (samples written) |> Result.mapError (fun difference -> $"{difference}"))
