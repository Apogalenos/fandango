namespace Fandango.Pieces

open Fonia
open Fonia.Music

module Sounds =

    /// <summary>
    /// A sawtooth through a low-pass filter with a resonance and an envelope.
    /// </summary>
    /// <param name="quality">The filter's resonance.</param>
    /// <param name="envelope">The envelope.</param>
    /// <returns>The sound.</returns>
    let private voice quality envelope =
        Synth.saw Port.pitch
        |> Filter.lowPass Port.cutoff (Q quality)
        |> Synth.envelope envelope

    let pluck = voice 3.0 Envelope.pluck

    let bass = voice 2.5 { Envelope.pluck with Sustain = 0.8 }

    let tick = voice 1.0 Envelope.pluck
