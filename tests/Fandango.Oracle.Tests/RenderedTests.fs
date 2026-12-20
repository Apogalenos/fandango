module Fandango.Oracle.Tests.RenderedTests

open Xunit
open Fonia
open Fonia.Music
open Fandango.Oracle

let private tone = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck

[<Fact>]
/// <summary>
/// One beat at 120 beats a minute with a tail of half a second renders to the samples worked out by hand: half a second of note, the pluck's release of 0.05 seconds, and the tail, at 48000 hertz.
/// </summary>
let ``a one beat note renders to the number of samples worked out by hand`` () =
    let byHand = int ((0.5 + 0.05 + 0.5) * 48000.0)

    match Phrase.note tone A4 1.0<beat> |> Phrase.tempo 120.0<bpm> |> Oracle.rendered 0.5<s> with
    | Ok samples ->
        Assert.Equal(byHand, Array.length samples)
        Assert.True(samples |> Array.exists (fun sample -> sample <> 0.0f))
    | Error fault -> Assert.Fail $"the phrase was not rendered: {fault}"

[<Fact>]
/// <summary>
/// A phrase that cannot be compiled gives its faults, not an exception.
/// </summary>
let ``a phrase whose tempo is refused gives the faults of the compilation`` () =
    match Phrase.note tone A4 1.0<beat> |> Phrase.tempo 0.0<bpm> |> Oracle.rendered 0.5<s> with
    | Error(NotCompiled faults) -> Assert.NotEmpty faults
    | other -> Assert.Fail $"expected the faults of the compilation but got {other}"

[<Fact>]
/// <summary>
/// A tail that is refused gives the fault of the rendering.
/// </summary>
let ``a negative tail gives the fault of the rendering`` () =
    match Phrase.note tone A4 1.0<beat> |> Phrase.tempo 120.0<bpm> |> Oracle.rendered -1.0<s> with
    | Error(NotRenderedOffline(OfflineFault.TailRefused _)) -> ()
    | other -> Assert.Fail $"expected the tail to be refused but got {other}"

[<Fact>]
/// <summary>
/// The same phrase rendered twice gives the same samples bit for bit.
/// </summary>
let ``the same phrase rendered twice gives the same samples bit for bit`` () =
    let phrase = Phrase.note tone A4 1.0<beat> |> Phrase.tempo 120.0<bpm>

    match Oracle.rendered 0.5<s> phrase, Oracle.rendered 0.5<s> phrase with
    | Ok first, Ok second -> Assert.Equal(Ok(), Oracle.sameSamples first second)
    | other -> Assert.Fail $"expected two renders but got {other}"
