# Four sample songs written against Fonia as it is (20 December 2026)

Each is one F# script that renders a WAV file of about a minute, two channels at 48000 hertz, run with
`dotnet fsi <script>` against the package `Fonia` 1.0.0-alpha.1 from the local folder feed. They exist to measure the
gap Fandango has to close: how long a real tune is today, and what it cannot say. Nobody has listened to them: they
were checked by numbers only (peak 0.9, no silent quarter, no refused event, no sample that is not a number).

| Script | Lines, blank left out | What it is |
|---|---|---|
| `phasing.fsx` | 103 | Two voices on one twelve-step figure, the second slipping a step later at each stage until they meet again |
| `euclid.fsx` | 109 | Rhythms spread evenly (3 over 8, 5 over 8, 7 over 16, 11 over 16) and a five-beat bass against four-beat chords |
| `acid.fsx` | 133 | A sixteen-step bass through a resonant filter that opens, bars in the order A A B A, drums, a break |
| `orbit.fsx` | 130 | Call and answer from the left, the right, behind and above; an arpeggio circling the head; a pad coming near |

The WAV files are beside the scripts and are not kept in git.

## What the four pieces cost, and why

Counted by the two sub-agents that wrote them; the counts are approximate.

1. **The same fifty lines in every script have nothing to do with music**: compile, render, gather the results, wrap
   each part as a clip, number definitions and instances, place them, scale, write the file.
2. **Drums do not exist above the lower layer.** A kick, a hat and a clap are forty-odd lines of envelope segments
   with unexplained numbers, and a noise sound needs a silent sine mixed in so that a note can address it.
3. **No words for rhythm.** Spreading hits evenly cost twenty lines; a figure that slips, twelve; two bar lengths at
   once, beat arithmetic by hand; "bars in the order A A B A" is `bar % 4 = 2`; "the drums stop for four bars" is a
   function of the bar number in every part.
4. **Notes are tables of tuples**, positions are `0.25<beat> * float step`, chords are lists typed by hand.
5. **Where a sound is cannot be said musically.** A circle is a dozen lines of trigonometry; a path is seconds and
   coordinates, converted from beats by hand; each moving voice has to be a whole part rendered apart.
6. **A filter that opens over a section cannot be said once**: it is a setting and a steering on every note.
7. **Accent and level per note** need a second sound or a port opened by hand.

The music itself is 55 to 92 lines of each script; the scripts carry no documentation lines, as a user's would not.
