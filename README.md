<p align="center">
  <img src="assets/logo/fandango-logo-name.svg" alt="Fandango" width="360">
</p>

Music written in F#, on the [Fonia](https://github.com/Apogalenos/fonia) sound engine ([package](https://www.nuget.org/packages/Fonia)). Notes, rhythms and whole songs are ordinary typed values: the editor completes them and the compiler checks them.

```
dotnet add package Fandango
```

In F# Interactive:

```fsharp
#r "nuget: Fandango, 0.2.0"

open Fonia
open Fonia.Music
open Fandango
```

## A tune

Four notes share a bar and repeat. A section says for how many bars; a song says in what order and at what tempo. `Synth.level` leaves room for several parts to sound together.

```fsharp
let lead = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 3.0) |> Synth.envelope Envelope.pluck |> Synth.level 0.15

let melody = [ A3; E4; C4; A4 ] |> Notes.on lead

[ [ melody ] |> Bars.together 4<bar> ]
|> Song.inOrder 120.0<bpm>
|> Song.toWav "tune.wav"
```

## Notes, chords and rhythm together

```fsharp
let bass = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 2.5) |> Synth.envelope { Envelope.pluck with Sustain = 0.8 } |> Synth.level 0.15
let drum = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck |> Synth.level 0.15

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

## Notes and rhythm as text

The same parts can be written as text, one step after another. A bar line `|` starts the next bar.

```fsharp
let riff = "a1! . a1 c2 | e2~ . d2 c2" |> Notes.on bass
let four = "x x x x" |> Hits.on drum
let roll = ". . . xxxx" |> Hits.on drum
let stabs = [ A3; C4; E4 ] |> Chord.on lead |> Part.rhythm ". . . x . . . . . . x . . . . ."
let wide = "a3 c4 e4 a4" |> Notes.over 3<beat> lead

[ [ riff; four; stabs ] |> Bars.together 4<bar>
  [ riff; roll ] |> Bars.together 1<bar> ]
|> Song.inOrder 126.0<bpm>
|> Song.toWav "text.wav"
```

| Sign | Meaning |
|---|---|
| `a1` `cs3` `eb4` | a note: its letter, `s` for sharp or `b` for flat, its octave |
| `.` | nothing on this step |
| `!` | accented |
| `~` | held through the next step |
| `^` | an octave higher |
| `x` | a hit; several in one step share it, so `xxxx` is a roll |
| `\|` | the next bar |

The steps of a bar share it equally: four steps are four beats, sixteen are sixteenths. `Notes.over 3<beat>` spreads a text over three beats instead of a bar. `Part.rhythm` strikes a chord on the rhythm a text gives.

A text is checked when the song is made. `"a1 h3" |> Notes.on bass` comes back from `Song.toWav` with the sentence:

```
h3: no note starts with the letter h at bar 1, step 2, character 4.
```

## Figures and the order of bars

A text read on its own is a figure with a name. Figures go in a list, in the order they are played.

```fsharp
let a = "a1! . a1 c2" |> Notes.read
let b = "e2 . d2 c2" |> Notes.read

let walking = [ a; a; b; a ] |> Notes.inOrder |> Notes.on bass
let breathing = [ a; Notes.rest 4<beat>; b ] |> Notes.inOrder |> Notes.on bass
let withFill = Notes.byBar 4<bar> (fun bar -> match bar with 4<bar> -> b | _ -> a) |> Notes.on bass
let sameAgain = riff |> Part.order [ 1<bar>; 1<bar>; 2<bar>; 1<bar> ]
```

`Notes.byBar 4<bar>` asks a function for each of four bars, so a fill in the last bar is one `match`. `Part.order` plays the bars of a part in the order given.

## Groove and chance

```fsharp
let swung = hats |> Part.swing 58<pct>
let ghosted = kick |> Part.ghosts 25<pct>
let sometimes = four |> Part.chanceAt 4<step> 40<pct>
let wandering = melody |> Part.mutate 10<pct>
let loose = hats |> Part.humanise 8<ms> 12<pct>

[ [ walking; swung; ghosted; wandering ] |> Bars.together 8<bar> ]
|> Song.inOrder 126.0<bpm>
|> Song.toWav "groove2.wav"
```

`Part.swing` delays the off-beats. `Part.ghosts` adds quiet hits between the written ones. `Part.chanceAt 4<step> 40<pct>` plays the fourth step four times in ten. `Part.mutate` changes a note now and then. `Part.humanise` moves each hit by a few milliseconds. Chance is part of the song: the same song renders to the same file every time.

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
