#r "nuget: Fonia, 1.0.0-alpha.1"

open Fonia
open Fonia.Music

module Older = Fonia.Synth.Synth
module Engine = Fonia.Engine.Score

let figure = [ Some A4; Some E5; Some C5; None; Some E5; Some D5; Some A4; None; Some G5; Some E5; None; Some D5 ]
let chords = [ [ A3; C4; E4; G4 ], A2; [ F3; A3; C4; E4 ], F2; [ B3; C4; E4; G4 ], C3; [ G3; B3; D4; E4 ], G2 ]
let totalSteps = 13 * 36

let slipsAt step = min 12 (step / 36)

let chordAt stage = chords[(stage / 3) % 4]

let at step = 0.25<beat> * float step

let swept start aim seconds phrase =
    phrase
    |> Phrase.setting Port.cutoff start
    |> Phrase.steer [ 0.0<beat>, Steer.towards Port.cutoff (Flow.towards aim |> Flow.lasting seconds) ]

let voice quality envelope = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q quality) |> Synth.envelope envelope

let mallet = voice 2.0 { Attack = 0.002<s>; Decay = 0.4<s>; Sustain = 0.0; Release = 0.08<s> }
let bass = voice 2.0 { Attack = 0.01<s>; Decay = 0.3<s>; Sustain = 0.5; Release = 0.1<s> }
let pad = Synth.saw Port.pitch |> Synth.detune [ -7.0<cent>; 7.0<cent> ] |> Filter.lowPass Port.cutoff (Q 0.7) |> Synth.envelope Envelope.pad
let pitch = Older.parameter "pitch" Fonia.Patch.Role.Frequency 55.0
let level = Older.parameter "level" Fonia.Patch.Role.Level 1.0

let thump =
    Older.sineAt (pitch |> Older.ringModulate (Fonia.Patch.Patch.envelope [ Older.exponential 0.0 0.1 3.0 -1.585; Older.straight 0.1 1.0 1.0 1.0 ]))
    |> Older.envelope [ Older.straight 0.0 0.002 0.0 1.0; Older.exponential 0.002 0.3 1.0 -8.0; Older.straight 0.3 0.31 0.004 0.0 ]
    |> Sound.ofPatch

let tick seed =
    Older.noise seed
    |> Fonia.Effects.Filter.highPass (Older.hertz 8000.0) 0.7
    |> Older.envelope [ Older.straight 0.0 0.0005 0.0 1.0; Older.exponential 0.0005 0.05 1.0 -7.0; Older.straight 0.05 0.055 0.008 0.0 ]
    |> Older.mix (Older.sineAt pitch |> Older.gain 0.0)
    |> Sound.ofPatch

let malletsOf slips edge =
    [ for step in 0 .. totalSteps - 1 do
          match figure[(step - slips step) % 12] with
          | Some note -> yield at step, Phrase.note mallet note 0.6<beat> |> swept (edge * (3200.0<Hz> + 450.0<Hz> * float (min 8 (slipsAt step)))) 900.0<Hz> 0.15<s>
          | None -> () ]
    |> Phrase.at
    |> Phrase.through (Reverb.hall { Reverb.small with Wet = 0.25 })

let orbit radius seconds =
    [ for step in 0 .. 24 ->
          let turn = System.Math.Tau * float step / 24.0
          float step * seconds / 24.0, (radius * sin turn, 0.8, -radius * cos turn) ]

let band =
    [ 0.5, [ 0.0, (-1.8, 0.3, -2.0) ], malletsOf (fun _ -> 0) 1.0
      0.5, [ 0.0, (1.8, 0.3, -2.0) ], malletsOf slipsAt 1.25
      0.18, orbit 3.0 60.0,
      [ for stage in 0 .. 3 .. 12 -> 9.0<beat> * float stage, Phrase.chords pad [ fst (chordAt stage), (if stage = 12 then 10.0<beat> else 27.0<beat>) ] |> swept 500.0<Hz> 2600.0<Hz> 10.0<s> ]
      |> Phrase.at
      0.4, [ 0.0, (0.0, -0.3, -1.8) ],
      [ for cycle in 9 .. 35 -> 3.0<beat> * float cycle, Phrase.note bass (snd (chordAt (cycle / 3))) 2.6<beat> |> swept 800.0<Hz> 260.0<Hz> 0.5<s> ] |> Phrase.at
      0.5, [ 0.0, (0.0, 0.0, -2.0) ],
      [ for beat in 18 .. 107 do
            if beat / 9 <> 6 then
                yield 1.0<beat> * float beat, Phrase.note thump A1 0.2<beat> ]
      |> Phrase.at
      0.3, [ 0.0, (1.2, 0.6, -1.0) ],
      [ for beat in 36 .. 107 do
            if beat / 9 <> 6 then
                yield 1.0<beat> * float beat + 0.5<beat>, Phrase.note (tick (uint64 (beat % 5))) A1 0.2<beat> ]
      |> Phrase.at ]

let gathered results = List.foldBack (fun one rest -> Result.bind (fun head -> Result.map (fun tail -> head :: tail) rest) one) results (Ok [])

let described fault = $"{fault}"

let clipOf part =
    let gain, _, phrase = part

    phrase
    |> Phrase.tempo 120.0<bpm>
    |> Score.compile 48000<Hz>
    |> Result.mapError described
    |> Result.bind (Score.render 2.0<s> >> Result.mapError described)
    |> Result.map (Array.map (fun sample -> float32 gain * sample))

let movesOf number path =
    Engine.writtenAtSecond 0.0 (Engine.startPlaced number number (snd (List.head path)) [])
    :: [ for (from, _), (until, place) in List.pairwise path -> Engine.writtenAtSecond from (Engine.glideTo number place (Fonia.Engine.InSeconds(until - from))) ]

let reported refused ears =
    let rms part = part |> Array.averageBy (fun sample -> float sample * float sample) |> sqrt |> fun value -> System.Math.Round(value, 4)
    let quarters = ears |> Array.splitInto 4 |> Array.map (rms >> string) |> String.concat " "
    $"{float (Array.length ears / 2) / 48000.0} s, 48000 Hz, 2 channels, peak {Array.max (Array.map abs ears)}, rms {rms ears}, quarters {quarters}, refused {refused}, nan {Array.exists System.Single.IsNaN ears}"

gathered (List.map clipOf band)
|> Result.bind (fun clips ->
    Engine.renderOnLayout
        48000
        (List.length clips)
        0.01
        512
        (clips |> List.mapi (fun index clip -> Engine.definition (index + 1) 1 0.02 (Older.samples (Fonia.Primitives.Clip.ofSamples 48000 clip))))
        (band |> List.mapi (fun index (_, path, _) -> movesOf (index + 1) path) |> List.concat)
        (clips |> List.map Array.length |> List.max)
        Fonia.Place.Layout.Headphones
        Engine.listenerAtOrigin
    |> Result.mapError described)
|> Result.bind (fun (samples, journal) ->
    let peak = Array.max (Array.map abs samples)
    let ears = samples |> Array.map (fun sample -> 0.9f * sample / peak)
    printfn $"{reported (List.length (Engine.refusals journal)) ears}"

    [| 0; 1 |]
    |> Array.map (fun ear -> Array.init (Array.length ears / 2) (fun frame -> ears[2 * frame + ear]))
    |> Fonia.Wav.Recording.create 48000
    |> Result.mapError described)
|> Result.bind (fun recording -> Fonia.Wav.WavWriter.write recording Fonia.Wav.Pcm16 |> Result.mapError described)
|> function
    | Ok bytes -> System.IO.File.WriteAllBytes("phasing.wav", bytes.ToArray())
    | Error fault -> printfn $"{fault}"
