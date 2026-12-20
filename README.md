<p align="center">
  <img src="assets/logo/fandango-logo-name.svg" alt="Fandango" width="360">
</p>

Music written in F#, on the [Fonia](https://github.com/Apogalenos/fonia) sound engine ([package](https://www.nuget.org/packages/Fonia)). Notes, rhythms and whole songs are ordinary typed values: the editor completes them and the compiler checks them.

```
dotnet add package Fandango
```

In F# Interactive:

```fsharp
#r "nuget: Fandango, 0.1.0"

open Fonia
open Fonia.Music
open Fandango
```

## A tune

Four notes share a bar and repeat. A section says for how many bars; a song says in what order and at what tempo.

```fsharp
let lead = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 3.0) |> Synth.envelope Envelope.pluck

let melody = [ A3; E4; C4; A4 ] |> Notes.on lead

[ [ melody ] |> Bars.together 4<bar> ]
|> Song.inOrder 120.0<bpm>
|> Song.toWav "tune.wav"
```

## Notes, chords and rhythm together

```fsharp
let bass = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 2.5) |> Synth.envelope { Envelope.pluck with Sustain = 0.8 }
let drum = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck

let bassline = [ A1; A1; C2; E2 ] |> Notes.on bass
let chords = [ A3; C4; E4 ] |> Chord.on lead
let kick = drum |> Hits.evenly 4<hit> 4<step>
let hats = drum |> Hits.evenly 5<hit> 16<step> |> Part.turn 2<step>

[ [ bassline; chords; kick; hats ] |> Bars.together 4<bar> ]
|> Song.inOrder 126.0<bpm>
|> Song.toWav "groove.wav"
```

`Hits.evenly 5<hit> 16<step>` spreads five hits as evenly as sixteen steps allow; `Part.turn 2<step>` turns the figure round by two steps.

## Moving a part in time

```fsharp
let late = melody |> Part.from 3<bar>
let offBeat = melody |> Part.shift 0.5<beat>
let slipping = melody |> Part.slip 1<step> 4<bar>

[ [ melody; slipping ] |> Bars.together 16<bar> ]
|> Song.inOrder 120.0<bpm>
|> Song.toWav "canon.wav"
```

`Part.from 3<bar>` enters at the third bar without restarting its figure. `Part.slip 1<step> 4<bar>` falls one step later every four bars, so two copies of one figure drift apart and meet again.

## A whole song

Name the moments of the song, write one function that makes each section, and give the running order as a list.

```fsharp
type Moment =
    | Intro
    | Verse
    | Chorus
    | Outro

let arrange moment =
    match moment with
    | Intro -> [ bassline; hats ] |> Bars.together 2<bar>
    | Verse -> [ bassline; kick; hats; melody ] |> Bars.together 4<bar>
    | Chorus -> [ bassline; kick; hats; chords ] |> Bars.together 4<bar>
    | Outro -> [ chords ] |> Bars.together 2<bar>

[ Intro; Verse; Chorus; Verse; Chorus; Outro ]
|> List.map arrange
|> Song.inOrder 126.0<bpm>
|> Song.toWav "song.wav"
```

`Song.toWav` returns `Ok ()`, or every mistake it found, together.

## Licence

Apache-2.0.
