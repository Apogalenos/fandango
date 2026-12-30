<p align="center">
  <img src="assets/logo/fandango-logo-name.svg" alt="Fandango" width="360">
</p>

Music written in F#, on the [Fonia](https://github.com/Apogalenos/fonia) sound engine ([package](https://www.nuget.org/packages/Fonia)). Notes, rhythms and whole songs are ordinary typed values: the editor completes them and the compiler checks them.

```
dotnet add package Fandango
```

In F# Interactive:

```fsharp
#r "nuget: Fandango, 0.6.0"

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
let pulse = ". a1 a1 a1 :4 | % | . c2 c2 c2 :4 | %" |> Notes.on bass
let pad = "a3+c4+e4 | g3+b3+d4" |> Notes.on lead
let stabs = [ A3; C4; E4 ] |> Chord.on lead |> Part.rhythm ". . . x . . . . . . x . . . . ."
let wide = "a3 c4 e4 a4" |> Notes.over 3<beat> lead

[ [ riff; four; stabs ] |> Bars.together 4<bar>
  [ pulse; four; pad ] |> Bars.together 4<bar>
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
| `:4` | at the end of a bar: what the bar says, four times within it |
| `%` | the bar before, once more |
| `a3+c4+e4` | a chord, each note with its own marks |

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

## Instruments and how they are played

The instruments of `Fonia.Instruments` play notes, chords and hits.

```fsharp
let walk = "a2 a2 c3 e3 | a2 g2 e2 g2" |> Notes.on Synths.warmBass
let snare = ". x . x" |> Hits.on Synths.snare |> Part.volume -6.0<dB>

let piano =
    "a4 c5 e5 c5 | g4 b4 d5 b4"
    |> Notes.on Acoustic.acousticGrandPiano
    |> Part.strength "55 45 60 90 | 50 40 55 80"
    |> Part.pedal "x ~ ~ ~ | x ~ x ~"
    |> Part.volume 4.0<dB>

[ [ walk; snare; piano ] |> Bars.together 4<bar> ]
|> Song.inOrder 112.0<bpm>
|> Song.toWav "piano.wav"
```

`Part.strength` says how hard each step is played, from 1 to 100. In `Part.pedal`, `x` presses the pedal, `~` keeps it down and `.` lets it up.

## A filter that moves

```fsharp
let opening = bassline |> Part.steer Port.cutoff (Flow.rise 400.0<Hz> 2400.0<Hz> 6<bar> |> Flow.thenFall 600.0<Hz> 2<bar>)

[ [ opening; kick; hats ] |> Bars.together 8<bar> ]
|> Song.inOrder 126.0<bpm>
|> Song.toWav "opening.wav"
```

`Part.steer` moves one control of a part's sound over bars, from the start of its section: here the filter opens for six bars and closes over two. `Flow.hold 800.0<Hz>` keeps it still.

## A part that moves about you

A part can stand anywhere about you, travel from place to place, or go round you.

```fsharp
let ticking = ". . x . :4" |> Hits.on Synths.hat |> Part.placeEach [ Place.left; Place.right ] |> Part.glide 0.5<beat>
let circling = "a4 e5 c5 a5" |> Notes.on Synths.singingPluck |> Part.path (Path.round (Place.at 0.0<degree> 1.5<metre>) 4<bar>)
let echo = circling |> Part.shift 0.75<beat> |> Part.launch Place.near Place.far 1.0<beat>
let drifting = "a3+c4+e4" |> Notes.on Synths.ensemblePad |> Part.path (Path.line Place.far Place.left 4<bar> |> Path.thenTo Place.near 1<bar> |> Path.smoothly)
```

`Place.at 60.0<degree> 2.5<metre>` is any place: 0 degrees is in front of you, 90 to the right, 180 behind, 270 to the left. `Place.raised 1.0<metre>` lifts it. `Part.at` puts a part there, and `Part.placeEach` gives each note the next place in the list.

A path goes from place to place over bars. `Path.again` repeats it, `Path.backwards` turns it round, and `Path.smoothly`, `Path.speedingUp`, `Path.slowingDown` and `Path.bouncing` change how it feels.

With `Part.glide` a sound travels whenever its place changes: from note to note, into the next section, or when you edit the line while it plays. Without it, the sound jumps. `Part.launch` makes every note fly off by itself.

This is heard when a song is played in Fandango's window or its text version. A file written with `Song.toWav` has no places.

## A tracker page

Rows go down the page, channels across. Each cell is a note, an instrument, a volume and an effect, and every field has a fixed width, so the columns line up by themselves.

```fsharp
open Fandango.Tracker

let ba = bass |> Tracker.voice
let le = lead |> Tracker.voice
let dr = drum |> Tracker.voice

let ar3 = arp 3<semi>
let vi3 = vib 30.0<cent>

let page =
    [ (a_1, ba, ___, ___), (a_3, le, ___, ar3), (hit, dr, ___, ___)
      (___, __, ___, ___), (___, __, ___, ___), (___, __, ___, ___)
      (a_1, __, v40, ___), (c_4, __, ___, por), (hit, dr, v24, ___)
      (off, __, ___, ___), (___, __, ___, vi3), (___, __, ___, ___)
      (c_2, ba, ___, ___), (___, __, ___, vi3), (hit, dr, ___, ___)
      (___, __, ___, ___), (off, __, ___, ___), (___, __, ___, ___)
      (e_2, __, ___, ___), (g_3, le, v48, ___), (hit, dr, v24, ___)
      (cut, __, ___, ___), (cut, __, ___, ___), (hit, dr, v32, ___) ]
    |> Tracker.rows 4<row/beat>

[ [ page ] |> Bars.together 4<bar> ]
|> Song.inOrder 126.0<bpm>
|> Song.toWav "page.wav"
```

| Field | What to write |
|---|---|
| Note | `a_1` `cs3` `eb4`; `hit` for a drum; `off` lets the note die away; `cut` stops it at once |
| Instrument | a name of your own, made with `Tracker.voice` |
| Volume | `v00` to `v64`, the instrument's own level |
| Effect | `por` glides to the note written; `arp 3<semi>` and `vib 30.0<cent>`, each given a name first |
| Nothing new | `___`, or `__` for the instrument |

`Tracker.blank 16<row> 3 |> printfn "%s"` prints an empty page of sixteen rows and three channels to paste and type over. An instrument of `Fonia.Instruments` goes into `Tracker.voice` as a sound does; its volume is then how hard it is played, and it takes no effects. A page is a part like any other: it goes into sections, and `Part.swing` or `Part.order` work on it.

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

Five whole songs are in [`songs`](songs/): Magnet Weather, Seven Lanterns Down, Copper Orchard, Salt Arithmetic and Happy Birthday, which begins as a waltz and turns into acid trance. Four small ones to change and learn from are beside them: Little Acid, Little Arpeggio, Little Anthem and Little Dancefloor.

## Licence

Apache-2.0.
