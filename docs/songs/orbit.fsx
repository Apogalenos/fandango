#r "nuget: Fonia, 1.0.0-alpha.1"

open Fonia
open Fonia.Music

module Older = Fonia.Synth.Synth
module Engine = Fonia.Engine.Score

let chords = [ [ D3; F3; A3; E4 ]; [ Bb3; D4; F4; A4 ]; [ G3; Bb3; D4; F4 ]; [ A3; Cs4; E4; G4 ] ]

let at bar step = 4.0<beat> * float bar + 0.5<beat> * float step

let seconds beats = beats * 60.0 / 84.0

let above semitones note = note |> Note.transpose semitones |> Result.defaultValue note

let chordAt bar = chords[(bar / 2) % 4]

let tonesAt bar = chordAt bar @ List.map (above 12) (chordAt bar)

let circle radius height turn =
    radius * sin (System.Math.Tau * turn), height, -radius * cos (System.Math.Tau * turn)

let turned beat = if beat < 64.0 then beat / 8.0 else 8.0 + (beat - 64.0) / 4.0

let swept start aim lasting phrase =
    phrase
    |> Phrase.setting Port.cutoff start
    |> Phrase.steer [ 0.0<beat>, Steer.towards Port.cutoff (Flow.towards aim |> Flow.lasting lasting) ]

let said voice shift bar motif =
    [ for step, long, tone in motif ->
          at bar step, Phrase.note voice (above shift (List.item tone (tonesAt bar))) (0.5<beat> * float long - 0.05<beat>) |> swept 3600.0<Hz> 1100.0<Hz> 0.35<s> ]

let burst shape segments seed =
    Older.noise seed
    |> shape
    |> Older.envelope segments
    |> Older.ringModulate (Older.parameter "level" Fonia.Patch.Role.Level 1.0)
    |> Older.mix (Older.sineAt (Older.parameter "pitch" Fonia.Patch.Role.Frequency 55.0) |> Older.gain 0.0)
    |> Sound.ofPatch

let hall wet = Reverb.hall { Reverb.large with Wet = wet }

let lead =
    Synth.saw Port.pitch
    |> Synth.detune [ -6.0<cent>; 6.0<cent> ]
    |> Filter.lowPass Port.cutoff (Q 2.2)
    |> Synth.envelope { Attack = 0.01<s>; Decay = 0.25<s>; Sustain = 0.45; Release = 0.25<s> }
    |> hall 0.3

let reply =
    Synth.triangle Port.pitch
    |> Synth.detune [ -6.0<cent>; 6.0<cent> ]
    |> Filter.lowPass Port.cutoff (Q 1.5)
    |> Synth.envelope { Attack = 0.01<s>; Decay = 0.3<s>; Sustain = 0.5; Release = 0.3<s> }
    |> hall 0.3

let pluck =
    Synth.saw Port.pitch
    |> Filter.lowPass Port.cutoff (Q 3.0)
    |> Synth.envelope { Attack = 0.003<s>; Decay = 0.14<s>; Sustain = 0.1; Release = 0.1<s> }
    |> hall 0.15

let pad =
    Synth.saw Port.pitch
    |> Synth.detune [ -8.0<cent>; 8.0<cent> ]
    |> Filter.lowPassAt 1600.0<Hz> (Q 0.8)
    |> Synth.envelope Envelope.pad
    |> hall 0.4

let drone =
    Synth.saw Port.pitch
    |> Synth.detune [ -5.0<cent>; 5.0<cent> ]
    |> Filter.lowPass Port.cutoff (Q 1.0)
    |> Synth.envelope { Attack = 1.5<s>; Decay = 0.5<s>; Sustain = 0.9; Release = 1.5<s> }

let tock =
    Older.sineAt (Older.parameter "pitch" Fonia.Patch.Role.Frequency 220.0)
    |> Older.envelope [ Older.straight 0.0 0.002 0.0 1.0; Older.exponential 0.002 0.15 1.0 -9.0; Older.straight 0.15 0.16 0.002 0.0 ]
    |> Older.ringModulate (Older.parameter "level" Fonia.Patch.Role.Level 1.0)
    |> Sound.ofPatch

let tick =
    burst (Fonia.Effects.Filter.bandPassPeak (Older.hertz 3500.0) 1.5) [ Older.straight 0.0 0.0005 0.0 1.0; Older.exponential 0.0005 0.05 1.0 -8.0; Older.straight 0.05 0.055 0.004 0.0 ] 7UL

let corners = [ -2.2, 0.3, -2.2; 2.2, 0.3, -2.2; 2.2, 0.3, 2.2; -2.2, 0.3, 2.2 ]

let band =
    [ 0.08, [ 0.0, (0.0, 0.0, -1.8), false ],
      [ for bar in 0 .. 4 .. 20 -> at bar 0, Phrase.chords drone [ [ D2; A2 ], 16.0<beat> ] |> swept (300.0<Hz> + 40.0<Hz> * float bar) (600.0<Hz> + 60.0<Hz> * float bar) 6.0<s> ]

      0.17, [ for step in 0 .. 160 -> 8.0 + 0.5 * float step, circle 2.2 (0.3 + 1.2 * abs (sin (System.Math.PI * turned (8.0 + 0.5 * float step) / 3.0))) (turned (8.0 + 0.5 * float step)), step > 0 ],
      [ for bar in 2 .. 21 do
            for step in 0 .. 7 ->
                at bar step,
                Phrase.note pluck (List.item (List.item step (if bar % 2 = 0 then [ 0; 1; 2; 3; 4; 3; 2; 1 ] else [ 0; 2; 1; 3; 2; 4; 3; 5 ])) (tonesAt bar)) 0.4<beat>
                |> swept (1400.0<Hz> + 90.0<Hz> * float bar) 500.0<Hz> 0.18<s> ]

      0.3, [ 0.0, (-2.6, 0.4, -0.8), false ],
      [ for bar in 4 .. 2 .. 18 do
            yield! said lead (if bar >= 12 then 12 else 0) bar [ 0, 3, 5; 3, 1, 6; 4, 2, 7; 6, 2, 6 ] ]

      0.32, [ 0.0, (2.6, 0.4, -0.8), false; 41.0, (0.0, 0.3, 2.6), false; 65.0, (0.0, 3.0, -0.3), false ],
      [ for bar in 5 .. 2 .. 19 do
            yield! said reply 0 bar [ 0, 2, 7; 2, 2, 6; 4, 1, 5; 5, 1, 4; 6, 2, 3 ] ]

      0.07, [ 24.0, (0.0, 1.5, -10.0), false; 80.0, (0.0, 1.0, -1.5), true ],
      [ for bar in 6 .. 2 .. 20 -> at bar 0, Phrase.chords pad [ chordAt bar, 8.0<beat> ] ]

      0.25, [ for beat in 32 .. 79 -> float beat - 0.05, corners[beat % 4], false ],
      [ for beat in 32 .. 79 do
            yield 1.0<beat> * float beat, Phrase.note tock (if beat % 4 = 0 then A3 else E3) 0.2<beat> |> Phrase.setting Port.level (if beat % 4 = 0 then 1.0 else 0.6)
            yield 1.0<beat> * float beat + 0.5<beat>, Phrase.note tick A3 0.1<beat> |> Phrase.setting Port.level 0.5 ] ]

let recorded (gain, _, notes) =
    Phrase.at notes
    |> Phrase.tempo 84.0<bpm>
    |> Score.compile 48000<Hz>
    |> Result.mapError (sprintf "%A")
    |> Result.bind (Score.render 4.0<s> >> Result.mapError (sprintf "%A"))
    |> Result.map (fun samples -> Older.samples (Fonia.Primitives.Clip.ofSamples 48000 samples) |> Older.gain gain)

let moved index path =
    let (_, first, _) = List.head path

    Engine.writtenAtSecond 0.0 (Engine.startPlaced (index + 1) (index + 1) first [])
    :: [ for (from, _, _), (until, place, glides) in List.pairwise path ->
             if glides then
                 Engine.writtenAtSecond (seconds from) (Engine.glideTo (index + 1) place (Fonia.Engine.InSeconds(seconds (until - from))))
             else
                 Engine.writtenAtSecond (seconds until) (Engine.moveTo (index + 1) place) ]

let allOk results =
    List.foldBack (fun one rest -> Result.bind (fun value -> Result.map (fun values -> value :: values) rest) one) results (Ok [])

band
|> List.map recorded
|> allOk
|> Result.bind (fun clips ->
    Engine.renderOnLayout
        48000
        (List.length clips)
        0.01
        512
        (clips |> List.mapi (fun index clip -> Engine.definition (index + 1) 1 0.02 clip))
        (band |> List.mapi (fun index (_, path, _) -> moved index path) |> List.concat)
        (int (66.0 * 48000.0))
        Fonia.Place.Layout.Headphones
        Engine.listenerAtOrigin
    |> Result.mapError (sprintf "%A"))
|> Result.bind (fun (samples, journal) ->
    printfn "%d events refused" (List.length (Engine.refusals journal))

    let peak = Array.max (Array.map abs samples)

    [| 0; 1 |]
    |> Array.map (fun ear -> Array.init (Array.length samples / 2) (fun frame -> 0.9f * samples[2 * frame + ear] / peak))
    |> Fonia.Wav.Recording.create 48000
    |> Result.mapError (sprintf "%A"))
|> Result.bind (fun recording -> Fonia.Wav.WavWriter.write recording Fonia.Wav.Pcm16 |> Result.mapError (sprintf "%A"))
|> function
    | Ok bytes -> System.IO.File.WriteAllBytes("orbit.wav", bytes.ToArray())
    | Error fault -> printfn "%s" fault
