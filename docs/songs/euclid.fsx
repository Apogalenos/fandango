#r "nuget: Fonia, 1.0.0-alpha.1"

open Fonia
open Fonia.Music

module Older = Fonia.Synth.Synth
module Engine = Fonia.Engine.Score

let chords = [ [ A3; C4; E4 ]; [ F3; A3; C4 ]; [ C4; E4; G4 ]; [ G3; B3; D4 ] ]
let bassNotes = [ A1; E2; A1; C2; G1; A1; D2 ]
let bellNotes = [ E5; A5; C6; D6; G5; E6; A5; C6 ]

let spread hits steps rotation =
    [ for step in 0 .. steps - 1 do
          if (step + rotation) * hits % steps < hits then
              yield step ]

let occurrences length steps hits rotation stretches =
    [ for cycle in 0 .. 130 do
          for step in spread hits steps rotation -> 1.0<beat> * (length * float (cycle * steps + step) / float steps) ]
    |> List.indexed
    |> List.filter (fun (_, beat) -> stretches |> List.exists (fun (first, last) -> first * 1.0<beat> <= beat && beat < last * 1.0<beat>))

let swept start aim seconds phrase =
    phrase
    |> Phrase.setting Port.cutoff start
    |> Phrase.steer [ 0.0<beat>, Steer.towards Port.cutoff (Flow.towards aim |> Flow.lasting seconds) ]

let brightness bar =
    match bar with
    | early when early < 16 -> 900.0<Hz> + 150.0<Hz> * float early
    | middle when middle < 20 -> 5200.0<Hz>
    | _ -> 3400.0<Hz>

let orbit radius turns =
    [ for step in 0 .. 16 * turns ->
          let angle = System.Math.Tau * float step / 16.0
          60.0 * float step / float (16 * turns), (radius * sin angle, 0.8, -radius * cos angle) ]

let voice quality envelope = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q quality) |> Synth.envelope envelope

let bass = voice 2.5 { Attack = 0.004<s>; Decay = 0.2<s>; Sustain = 0.5; Release = 0.08<s> }
let stab = Synth.saw Port.pitch |> Synth.detune [ -9.0<cent>; 9.0<cent> ] |> Filter.lowPass Port.cutoff (Q 1.5) |> Synth.envelope { Attack = 0.004<s>; Decay = 0.25<s>; Sustain = 0.25; Release = 0.12<s> }
let bell = Synth.sine Port.pitch |> Synth.detune [ 0.0<cent>; 1757.0<cent>; 2916.0<cent> ] |> Filter.lowPass Port.cutoff (Q 0.7) |> Synth.envelope { Attack = 0.001<s>; Decay = 1.6<s>; Sustain = 0.0; Release = 0.3<s> }
let pitch = Older.parameter "pitch" Fonia.Patch.Role.Frequency 55.0
let level = Older.parameter "level" Fonia.Patch.Role.Level 1.0

let drum =
    Older.sineAt (pitch |> Older.ringModulate (Fonia.Patch.Patch.envelope [ Older.exponential 0.0 0.1 3.0 -1.585; Older.straight 0.1 1.0 1.0 1.0 ]))
    |> Older.envelope [ Older.straight 0.0 0.002 0.0 1.0; Older.exponential 0.002 0.3 1.0 -8.0; Older.straight 0.3 0.31 0.004 0.0 ]
    |> Older.ringModulate level
    |> Sound.ofPatch

let burst seed edge decay =
    Older.noise seed
    |> Fonia.Effects.Filter.highPass (Older.hertz edge) 0.7
    |> Older.envelope [ Older.straight 0.0 0.0005 0.0 1.0; Older.exponential 0.0005 decay 1.0 -7.0; Older.straight decay (decay + 0.005) 0.008 0.0 ]
    |> Older.ringModulate level
    |> Older.mix (Older.sineAt pitch |> Older.gain 0.0)
    |> Sound.ofPatch

let band =
    [ 0.7, [ 0.0, (0.0, -0.3, -1.8) ],
      [ for _, beat in occurrences 4.0 8 3 0 [ 16.0, 64.0; 80.0, 124.0 ] -> beat, Phrase.note drum A1 0.2<beat> ]
      0.3, [ 0.0, (2.0, 0.3, -1.2) ],
      [ for index, beat in occurrences 4.0 8 5 0 [ 0.0, 64.0; 80.0, 112.0 ] -> beat, Phrase.note (burst (uint64 (index % 6)) 3000.0 0.025) A1 0.1<beat> ]
      0.22, [ 0.0, (-1.8, 0.6, -1.2) ],
      [ for index, beat in occurrences 4.0 16 11 0 [ 16.0, 112.0 ] ->
            beat, Phrase.note (burst (uint64 (index % 8)) 8000.0 0.05) A1 0.2<beat> |> Phrase.setting Port.level (if index % 3 = 0 then 1.0 else 0.45) ]
      0.4, [ 0.0, (-0.6, 0.2, -2.5) ],
      [ for index, beat in occurrences 4.0 8 2 2 [ 48.0, 64.0; 80.0, 112.0 ] -> beat, Phrase.note (burst (uint64 (index % 4)) 1500.0 0.12) A1 0.2<beat> ]
      0.6, [ 0.0, (0.0, -0.3, -1.8) ],
      [ for index, beat in occurrences 5.0 10 7 0 [ 32.0, 64.0; 80.0, 120.0 ] -> beat, Phrase.note bass (bassNotes[index % 7]) 0.45<beat> |> swept 1200.0<Hz> 300.0<Hz> 0.2<s> ]
      0.2, orbit 3.0 1,
      [ for _, beat in occurrences 4.0 8 3 1 [ 0.0, 128.0 ] ->
            beat, Phrase.chords stab [ (chords[int (beat / 4.0<beat>) % 4]), 0.4<beat> ] |> swept (brightness (int (beat / 4.0<beat>))) 700.0<Hz> 0.25<s> ]
      0.45, orbit 2.4 3,
      [ for index, beat in occurrences 4.0 16 7 0 [ 0.0, 128.0 ] -> beat, Phrase.note bell (bellNotes[index % 8]) 1.0<beat> |> swept 7000.0<Hz> 500.0<Hz> 0.9<s> ] ]

let gathered results = List.foldBack (fun one rest -> Result.bind (fun head -> Result.map (fun tail -> head :: tail) rest) one) results (Ok [])

let described fault = $"{fault}"

let clipOf number part =
    let gain, _, notes = part
    let phrase = Phrase.at notes

    (if number = 7 then Phrase.through (Reverb.hall { Reverb.large with Wet = 0.4 }) phrase else phrase)
    |> Phrase.tempo 128.0<bpm>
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

gathered (band |> List.mapi (fun index part -> clipOf (index + 1) part))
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
    | Ok bytes -> System.IO.File.WriteAllBytes("euclid.wav", bytes.ToArray())
    | Error fault -> printfn $"{fault}"
