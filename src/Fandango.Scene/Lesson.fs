namespace Fandango.Scene

module Lesson =

    let private figures =
        """let lead =
    Synth.saw Port.pitch
    |> Filter.lowPassAt 2400.0<Hz> (Q 1.4)
    |> Synth.envelope Envelope.pluck
    |> Synth.level 0.25

let bass =
    Synth.saw Port.pitch
    |> Filter.lowPassAt 320.0<Hz> (Q 1.0)
    |> Synth.envelope Envelope.pluck
    |> Synth.level 0.4

let first = "d2 . d2 f2 | d2 . a2 g2" |> Notes.read
let second = "as1 . as1 d2 | c2 . e2 g2" |> Notes.read
let bassline = [ first; first; second; first ] |> Notes.inOrder |> Notes.on bass

let question = "a4 . f4 g4 | a4 c5 a4 ." |> Notes.read
let reply = "f4 . d4 e4 | f4 g4 e4 ." |> Notes.read
let melody = [ question; reply ] |> Notes.inOrder |> Notes.on lead

[ [ melody; bassline ] |> Bars.together 8<bar> ]
|> Song.inOrder 118.0<bpm>
"""

    let private rhythm =
        """let pulse =
    Synth.sine Port.pitch
    |> Synth.envelope Envelope.pluck
    |> Synth.level 0.7

let snap =
    Synth.saw Port.pitch
    |> Filter.lowPassAt 1800.0<Hz> (Q 0.6)
    |> Synth.envelope Envelope.pluck
    |> Synth.level 0.25

let tick =
    Synth.saw Port.pitch
    |> Filter.lowPassAt 7000.0<Hz> (Q 0.5)
    |> Synth.envelope Envelope.pluck
    |> Synth.level 0.12

let bass =
    Synth.saw Port.pitch
    |> Filter.lowPassAt 320.0<Hz> (Q 1.0)
    |> Synth.envelope Envelope.pluck
    |> Synth.level 0.4

let pad =
    Synth.saw Port.pitch
    |> Filter.lowPassAt 900.0<Hz> (Q 0.7)
    |> Synth.envelope Envelope.pad
    |> Synth.level 0.15

let kick = "x . . . x . . . x . . . x . . ." |> Hits.on pulse
let snare = ". . . . x . . . . . . . x . . x" |> Hits.on snap
let hats = ". . x . . . x . . . x . . . x ." |> Hits.on tick |> Part.swing 57<pct>
let ground = "d2! . d2 f2 | d2 . c2 a1" |> Notes.on bass
let chords = [ D3; F3; A3 ] |> Chord.on pad

[ [ kick; snare; hats; ground; chords ] |> Bars.together 8<bar> ]
|> Song.inOrder 124.0<bpm>
"""

    let songs = [ figures; rhythm ]
