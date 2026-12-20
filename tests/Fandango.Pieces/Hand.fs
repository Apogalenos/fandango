namespace Fandango.Pieces

open Fonia
open Fonia.Music

module Hand =

    /// <summary>
    /// Four notes, one to a beat, over two bars at 120 beats a minute.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let fourNotes sound =
        [ A3, 1.0<beat>; E4, 1.0<beat>; C4, 1.0<beat>; A4, 1.0<beat> ]
        |> Phrase.notes sound
        |> Phrase.repeat 2
        |> Phrase.tempo 120.0<bpm>

    /// <summary>
    /// Three notes sharing a bar, over two bars at 100 beats a minute.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let threeNotes sound =
        [ 0.0, C4; 4.0 / 3.0, E4; 8.0 / 3.0, G4; 4.0, C4; 16.0 / 3.0, E4; 20.0 / 3.0, G4 ]
        |> List.map (fun (beat, note) -> beat * 1.0<beat>, Phrase.note sound note (4.0 / 3.0 * 1.0<beat>))
        |> Phrase.at
        |> Phrase.tempo 100.0<bpm>

    /// <summary>
    /// Five hits of sixteen steps, turned by two steps, over one bar at 124 beats a minute.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let turnedHits sound =
        [ 0.5; 1.5; 9.0 / 4.0; 3.0; 15.0 / 4.0 ]
        |> List.map (fun beat -> beat * 1.0<beat>, Phrase.hit sound C1)
        |> Phrase.at
        |> Phrase.tempo 124.0<bpm>

    /// <summary>
    /// A chord from the second bar on, with three hits to eight steps, over three bars at 120 beats a minute.
    /// </summary>
    /// <param name="pluck">The sound of the chord.</param>
    /// <param name="tick">The sound of the hits.</param>
    /// <returns>The phrase.</returns>
    let chordAndHits pluck tick =
        let chord =
            [ 4.0; 8.0 ]
            |> List.collect (fun beat -> [ A3; C4; E4 ] |> List.map (fun note -> beat * 1.0<beat>, Phrase.note pluck note 4.0<beat>))

        let hits =
            [ 0.0; 1.5; 3.0; 4.0; 5.5; 7.0; 8.0; 9.5; 11.0 ]
            |> List.map (fun beat -> beat * 1.0<beat>, Phrase.hit tick C1)

        List.sortBy fst (chord @ hits) |> Phrase.at |> Phrase.tempo 120.0<bpm>

    /// <summary>
    /// Four notes moved half a beat later, over two bars at 120 beats a minute: the last note is cut by the end of the section.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let shiftedNotes sound =
        [ 0.5, A3, 1.0; 1.5, E4, 1.0; 2.5, C4, 1.0; 3.5, A4, 1.0; 4.5, A3, 1.0; 5.5, E4, 1.0; 6.5, C4, 1.0; 7.5, A4, 0.5 ]
        |> List.map (fun (beat, note, length) -> beat * 1.0<beat>, Phrase.note sound note (length * 1.0<beat>))
        |> Phrase.at
        |> Phrase.tempo 120.0<bpm>

    /// <summary>
    /// Four notes asked over two and a half beats: the third is cut where the question ends.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let cutNotes sound =
        [ 0.0, A3, 1.0; 1.0, E4, 1.0; 2.0, C4, 0.5 ]
        |> List.map (fun (beat, note, length) -> beat * 1.0<beat>, Phrase.note sound note (length * 1.0<beat>))
        |> Phrase.at
        |> Phrase.tempo 120.0<bpm>
