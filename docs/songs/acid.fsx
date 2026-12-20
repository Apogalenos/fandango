#r "nuget: Fonia, 1.0.0-alpha.1"

open Fonia
open Fonia.Music

module Older = Fonia.Synth.Synth
module Engine = Fonia.Engine.Score

let at bar step = 4.0<beat> * float bar + 0.25<beat> * float step

let above semitones note = note |> Note.transpose semitones |> Result.defaultValue note

let playing bar = bar < 16 || bar >= 20

let opening bar =
    match bar with
    | early when early < 16 -> 350.0<Hz> + 110.0<Hz> * float early
    | quiet when quiet < 20 -> 240.0<Hz>
    | late when late < 28 -> 1800.0<Hz> + 130.0<Hz> * float (late - 20)
    | closing -> 2840.0<Hz> - 600.0<Hz> * float (closing - 28)

let swept start aim seconds phrase =
    phrase
    |> Phrase.setting Port.cutoff start
    |> Phrase.steer [ 0.0<beat>, Steer.towards Port.cutoff (Flow.towards aim |> Flow.lasting seconds) ]

let squelch loudness =
    Synth.saw Port.pitch
    |> Filter.lowPass Port.cutoff (Q 5.0)
    |> Synth.level loudness
    |> Synth.envelope { Attack = 0.002<s>; Decay = 0.09<s>; Sustain = 0.75; Release = 0.02<s> }

let stab =
    Synth.saw Port.pitch
    |> Synth.detune [ -9.0<cent>; 9.0<cent> ]
    |> Filter.lowPass Port.cutoff (Q 2.0)
    |> Synth.envelope { Attack = 0.003<s>; Decay = 0.12<s>; Sustain = 0.1; Release = 0.05<s> }

let pad =
    Synth.saw Port.pitch
    |> Synth.detune [ -7.0<cent>; 7.0<cent> ]
    |> Filter.lowPass Port.cutoff (Q 1.2)
    |> Synth.envelope Envelope.pad

let pitch = Older.parameter "pitch" Fonia.Patch.Role.Frequency 55.0
let level = Older.parameter "level" Fonia.Patch.Role.Level 1.0

let kick =
    Older.sineAt (pitch |> Older.ringModulate (Fonia.Patch.Patch.envelope [ Older.exponential 0.0 0.1 3.0 -1.585; Older.straight 0.1 1.0 1.0 1.0 ]))
    |> Older.envelope [ Older.straight 0.0 0.002 0.0 1.0; Older.exponential 0.002 0.3 1.0 -8.0; Older.straight 0.3 0.31 0.004 0.0 ]
    |> Older.ringModulate level
    |> Sound.ofPatch

let burst shape segments seed =
    Older.noise seed
    |> shape
    |> Older.envelope segments
    |> Older.ringModulate level
    |> Older.mix (Older.sineAt pitch |> Older.gain 0.0)
    |> Sound.ofPatch

let closedHat seed =
    burst (Fonia.Effects.Filter.highPass (Older.hertz 7500.0) 0.7) [ Older.straight 0.0 0.0005 0.0 1.0; Older.exponential 0.0005 0.045 1.0 -7.0; Older.straight 0.045 0.05 0.008 0.0 ] seed

let openHat seed =
    burst (Fonia.Effects.Filter.highPass (Older.hertz 6500.0) 0.7) [ Older.straight 0.0 0.001 0.0 1.0; Older.exponential 0.001 0.2 1.0 -6.0; Older.straight 0.2 0.21 0.016 0.0 ] seed

let clap =
    burst
        (Fonia.Effects.Filter.bandPassPeak (Older.hertz 1500.0) 1.2)
        [ Older.straight 0.0 0.001 0.0 1.0
          Older.exponential 0.001 0.010 1.0 -3.0
          Older.straight 0.010 0.011 0.125 1.0
          Older.exponential 0.011 0.020 1.0 -3.0
          Older.straight 0.020 0.021 0.125 1.0
          Older.exponential 0.021 0.2 1.0 -9.0
          Older.straight 0.2 0.21 0.002 0.0 ]
        3UL

let versionA = [ 0, 0, 0.8, true; 1, 0, 0.8, false; 2, 12, 0.8, true; 4, 3, 2.3, false; 6, 0, 0.8, false; 7, 12, 0.8, true; 8, 0, 0.8, true; 10, 10, 0.8, false; 11, 0, 0.8, false; 12, 7, 2.3, true; 14, 5, 0.8, false; 15, 3, 0.8, false ]
let versionB = [ 0, 0, 0.8, true; 3, 0, 0.8, false; 4, 12, 0.8, true; 6, 10, 2.3, false; 8, 0, 0.8, true; 9, 0, 0.8, false; 10, 3, 0.8, false; 12, 7, 0.8, true; 13, 7, 0.8, false; 14, 12, 2.3, true ]

let band =
    [ 0.36, (0.0, 0.0, -1.5),
      [ for bar in 0 .. 31 do
            if playing bar then
                for step in [ 0; 4; 8; 12 ] -> at bar step, Phrase.note kick A1 0.2<beat> ]

      0.24, (0.0, -0.2, -1.0),
      [ for bar in 0 .. 31 do
            for step, semitones, steps, accent in (if bar % 4 = 2 then versionB else versionA) ->
                at bar step,
                Phrase.note (squelch (if accent then 1.0 else 0.65)) (above semitones A1) (0.25<beat> * steps)
                |> swept (opening bar * (if accent then 2.6 else 1.0)) (opening bar * 0.45) 0.12<s> ]

      0.22, (-1.4, 0.2, -1.6),
      [ for bar in 4 .. 31 do
            for step in (if bar = 19 then [ 12 .. 15 ] elif playing bar then [ 4; 12 ] else []) ->
                at bar step, Phrase.note clap A1 0.2<beat> |> Phrase.setting Port.level (if bar = 19 then 0.5 + 0.12 * float (step - 12) else 1.0) ]

      0.2, (1.6, 0.5, -1.2),
      [ for bar in 4 .. 31 do
            if playing bar then
                for step in [ 2; 6; 10; 14 ] -> at bar step, Phrase.note (openHat (uint64 step)) A1 0.2<beat> ]

      0.17, (-1.0, 0.7, -0.8),
      [ for bar in 8 .. 31 do
            if playing bar then
                for step in 0 .. 15 do
                    if step % 4 <> 2 then
                        yield at bar step, Phrase.note (closedHat (uint64 step)) A1 0.1<beat> |> Phrase.setting Port.level (if step % 4 = 0 then 0.55 else 0.3) ]

      0.05, (0.0, 1.0, -3.0),
      [ at 16 0, Phrase.chords pad [ [ A3; C4; E4; G4 ], 16.0<beat> ] |> swept 300.0<Hz> 4200.0<Hz> 7.0<s> ]

      0.07, (1.4, 0.3, -0.6),
      [ for bar in 12 .. 31 do
            if playing bar && (bar < 16 || bar >= 22) then
                for step in [ 3; 10 ] ->
                    at bar step,
                    Phrase.chords stab [ (if bar % 4 = 2 then [ G3; B3; D4; F4 ] else [ A3; C4; E4; G4 ]), 0.3<beat> ] |> swept 4000.0<Hz> 900.0<Hz> 0.15<s> ] ]

let recorded (gain, _, notes) =
    Phrase.at notes
    |> Phrase.tempo 126.0<bpm>
    |> Score.compile 48000<Hz>
    |> Result.mapError (sprintf "%A")
    |> Result.bind (Score.render 2.0<s> >> Result.mapError (sprintf "%A"))
    |> Result.map (fun samples -> Older.samples (Fonia.Primitives.Clip.ofSamples 48000 samples) |> Older.gain gain)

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
        (band |> List.mapi (fun index (_, place, _) -> Engine.writtenAtSecond 0.0 (Engine.startPlaced (index + 1) (index + 1) place [])))
        (int (63.5 * 48000.0))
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
    | Ok bytes -> System.IO.File.WriteAllBytes("acid.wav", bytes.ToArray())
    | Error fault -> printfn "%s" fault
