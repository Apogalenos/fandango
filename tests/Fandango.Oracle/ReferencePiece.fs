namespace Fandango.Oracle

open Fonia
open Fonia.Music

module ReferencePiece =

    module Older = Fonia.Synth.Synth

    /// <summary>
    /// A sawtooth through a low-pass filter with the given resonance and envelope.
    /// </summary>
    /// <param name="quality">The filter's resonance.</param>
    /// <param name="envelope">The envelope.</param>
    /// <returns>The sound.</returns>
    let private voice quality envelope =
        Synth.saw Port.pitch
        |> Filter.lowPass Port.cutoff (Q quality)
        |> Synth.envelope envelope

    let private pluck = voice 3.0 Envelope.pluck

    let private bass = voice 2.5 { Envelope.pluck with Sustain = 0.8 }

    let private pitch = Older.parameter "pitch" Fonia.Patch.Role.Frequency 55.0

    let private kick =
        Older.sineAt (pitch |> Older.ringModulate (Fonia.Patch.Patch.envelope [ Older.exponential 0.0 0.1 3.0 -1.585; Older.straight 0.1 1.0 1.0 1.0 ]))
        |> Older.envelope [ Older.straight 0.0 0.002 0.0 1.0; Older.exponential 0.002 0.3 1.0 -8.0; Older.straight 0.3 0.31 0.004 0.0 ]
        |> Sound.ofPatch

    let private arp =
        [ A3; E4; C4; A4; E4; C5; A4; E5 ]
        |> List.map (fun note -> note, 0.5<beat>)
        |> Phrase.notes pluck

    let private offBeats =
        [ for beat in 0..3 -> 1.0<beat> * float beat + 0.5<beat>, Phrase.note bass A1 0.4<beat> ]
        |> Phrase.at

    let private beats =
        [ for beat in 0..3 -> 1.0<beat> * float beat, Phrase.note kick A1 0.2<beat> ]
        |> Phrase.at

    /// <summary>
    /// The one bar of the piece repeated: a plucked arpeggio of eight notes, a bass note on every off-beat and a kick on every beat, at 124 beats a minute.
    /// </summary>
    /// <param name="count">The number of bars.</param>
    /// <returns>The phrase.</returns>
    /// <remarks>
    /// The kick is not on Fonia's surface yet, so it is built from the lower layer exactly as the kick of the owner's trance-short.fsx is. Only the bars are here: the changing of the bass while it plays is the session's, not Fonia's.
    /// </remarks>
    /// <example>
    /// <code>
    /// ReferencePiece.bars 2 |> Oracle.rendered 1.0&lt;s&gt;
    /// </code>
    /// </example>
    let bars count =
        Phrase.together [ arp; offBeats; beats ]
        |> Phrase.repeat count
        |> Phrase.tempo 124.0<bpm>
