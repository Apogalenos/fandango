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

    /// <summary>
    /// Eight hits to a bar, swung so that the second of each pair starts at fifty-eight per cent of it, over two bars at 120 beats a minute.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let swungHits sound =
        [ 0.0; 29.0 / 50.0; 1.0; 79.0 / 50.0; 2.0; 129.0 / 50.0; 3.0; 179.0 / 50.0; 4.0; 229.0 / 50.0; 5.0; 279.0 / 50.0; 6.0; 329.0 / 50.0; 7.0; 379.0 / 50.0 ]
        |> List.map (fun beat -> beat * 1.0<beat>, Phrase.hit sound C1)
        |> Phrase.at
        |> Phrase.tempo 120.0<bpm>

    /// <summary>
    /// Four hits to sixteen steps with a soft hit in every step between them, over one bar at 120 beats a minute.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let hitsWithGhosts sound =
        [ 0..15 ]
        |> List.map (fun step ->
            let beat = float step / 4.0 * 1.0<beat>

            match step % 4 with
            | 0 -> beat, Phrase.hit sound C1
            | _ -> beat, Phrase.hit (Strength.soft sound) C1)
        |> Phrase.at
        |> Phrase.tempo 120.0<bpm>

    /// <summary>
    /// Four bars played in the order A A B A, A being two notes of two beats and B one note of a bar, at 120 beats a minute.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let orderedBars sound =
        [ 0.0, A3, 2.0; 2.0, E4, 2.0; 4.0, A3, 2.0; 6.0, E4, 2.0; 8.0, C4, 4.0; 12.0, A3, 2.0; 14.0, E4, 2.0 ]
        |> List.map (fun (beat, note, length) -> beat * 1.0<beat>, Phrase.note sound note (length * 1.0<beat>))
        |> Phrase.at
        |> Phrase.tempo 120.0<bpm>

    /// <summary>
    /// A hit played five thousandths of a second late at 124 beats a minute, and another nudged to before the start.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let nudgedHits sound =
        [ 2.0 + 5.0 / 1000.0 * 124.0 / 60.0; 0.0 ]
        |> List.map (fun beat -> beat * 1.0<beat>, Phrase.hit sound C1)
        |> Phrase.at
        |> Phrase.tempo 124.0<bpm>

    /// <summary>
    /// Three bars at 120 beats a minute: four notes to a bar in the first two, and two notes of two beats in the third.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let filledThirdBar sound =
        [ 0.0, A3, 1.0; 1.0, E4, 1.0; 2.0, C4, 1.0; 3.0, A4, 1.0; 4.0, A3, 1.0; 5.0, E4, 1.0; 6.0, C4, 1.0; 7.0, A4, 1.0; 8.0, G3, 2.0; 10.0, D4, 2.0 ]
        |> List.map (fun (beat, note, length) -> beat * 1.0<beat>, Phrase.note sound note (length * 1.0<beat>))
        |> Phrase.at
        |> Phrase.tempo 120.0<bpm>

    /// <summary>
    /// Four notes sharing three beats, over two rounds at 90 beats a minute.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let fourNotesOverThree sound =
        [ 0.0, A3; 3.0 / 4.0, E4; 3.0 / 2.0, C4; 9.0 / 4.0, A4; 3.0, A3; 15.0 / 4.0, E4; 9.0 / 2.0, C4; 21.0 / 4.0, A4 ]
        |> List.map (fun (beat, note) -> beat * 1.0<beat>, Phrase.note sound note (3.0 / 4.0 * 1.0<beat>))
        |> Phrase.at
        |> Phrase.tempo 90.0<bpm>

    /// <summary>
    /// Two bars at 120 beats a minute of a bar of four steps: an accented note, a note held through the next step and the note it sounds over.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let accentedAndHeld sound =
        [ 0.0, true, A1, 1.0; 1.0, false, E2, 2.0; 2.0, false, D2, 1.0; 4.0, true, A1, 1.0; 5.0, false, E2, 2.0; 6.0, false, D2, 1.0 ]
        |> List.map (fun (beat, accented, note, length) ->
            let voice =
                match accented with
                | true -> Strength.strong sound
                | false -> sound

            beat * 1.0<beat>, Phrase.note voice note (length * 1.0<beat>))
        |> Phrase.at
        |> Phrase.tempo 120.0<bpm>

    /// <summary>
    /// Three rests and four hits of a quarter beat in the last step of a bar, over two bars at 120 beats a minute.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The phrase.</returns>
    let roll sound =
        [ 3.0; 3.25; 3.5; 3.75; 7.0; 7.25; 7.5; 7.75 ]
        |> List.map (fun beat -> beat * 1.0<beat>, Phrase.hit sound C1)
        |> Phrase.at
        |> Phrase.tempo 120.0<bpm>

    /// <summary>
    /// A chord of three notes struck on the fourth and the eleventh sixteenth of a bar, each a sixteenth long, over two bars at 120 beats a minute.
    /// </summary>
    /// <param name="sound">The sound of the chord.</param>
    /// <returns>The phrase.</returns>
    let chordOnRhythm sound =
        [ 0.75; 2.5; 4.75; 6.5 ]
        |> List.collect (fun beat -> [ A4; C5; E5 ] |> List.map (fun note -> beat * 1.0<beat>, Phrase.note sound note 0.25<beat>))
        |> Phrase.at
        |> Phrase.tempo 120.0<bpm>
