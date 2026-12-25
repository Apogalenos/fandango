namespace Fandango

module Tracker =

    /// <summary>
    /// A sound, or an instrument of Fonia's, for the instrument column of a tracker page, to be named in two letters.
    /// </summary>
    /// <param name="played">The sound or the instrument.</param>
    /// <returns>What to write in the instrument column.</returns>
    /// <remarks>On an instrument the volume column is how strongly the note is played, a cut is an off, and the effects are a fault: an instrument cannot be steered.</remarks>
    /// <example><code>Synths.brightPluck |> Tracker.voice</code></example>
    let inline voice (played: ^played) =
        Some((^played or Voicing) : (static member Of : ^played -> TrackerVoice) played)

    /// <summary>
    /// A tracker page as a part that repeats: rows down the page, two to eight channels across, each cell a note, an instrument, a volume and an effect.
    /// </summary>
    /// <param name="speed">The rows to a beat.</param>
    /// <param name="page">The rows, all of the same channels.</param>
    /// <returns>The part, or every fault of the page, each with its row and its channel counted from one.</returns>
    /// <remarks>A note sounds until the next note, off or cut of its channel, or the end of the page; a hit rings as long as its sound does unless off or cut ends it. An empty volume beside an instrument is the instrument's own; without an instrument it is the last one of the channel.</remarks>
    /// <example><code>[ (a_2, ba, ___, ___), (hit, dr, ___, ___) ] |> Tracker.rows 4&lt;row/beat&gt;</code></example>
    let inline rows speed page =
        page
        |> List.map (fun (cells: ^cells) -> ((^cells or TrackerRow) : (static member NoteInstrumentVolumeEffect : ^cells -> Cell list) cells))
        |> TrackerPage.played speed

    /// <summary>
    /// The text of an empty page, to print, paste into a script and type over.
    /// </summary>
    /// <param name="rows">How many rows; one when fewer are asked for.</param>
    /// <param name="channels">How many channels, held between two and eight.</param>
    /// <returns>The page as F# text, one line to a row.</returns>
    /// <example><code>Tracker.blank 16&lt;row&gt; 3 |> printfn "%s"</code></example>
    let blank rows channels =
        TrackerPage.blank (Units.rowCountOf rows) channels

    /// <summary>
    /// One channel of a tracker page as a part of its own.
    /// </summary>
    /// <param name="number">The channel, counted from one.</param>
    /// <param name="page">The page, as it was read or already moved, ordered or steered.</param>
    /// <returns>The part, as long as the page, or a fault when the page has no such channel or nothing in the part is played side by side.</returns>
    /// <remarks>What chance chose in the page is chosen anew in the channel.</remarks>
    /// <example><code>page |> Tracker.channel 2&lt;ch&gt;</code></example>
    let channel number page =
        let wanted = Units.channelOf number

        page
        |> Part.guarded [] (Fandango.Kernel.Pattern.voice wanted >> Result.mapError (fun _ -> [ ChannelNotInPage wanted ]))

    /// <summary>
    /// The effect that shakes a note between itself and a note some semitones away, six times in the row.
    /// </summary>
    /// <param name="distance">The semitones, below nought for a lower note.</param>
    /// <returns>What to write in the effect column.</returns>
    /// <example><code>arp 3&lt;semi&gt;</code></example>
    let arp distance = Some(Effect.Arp(Units.semitonesOf distance))

    /// <summary>
    /// The effect that makes a note waver in pitch, up and down by some cents six times a second; in rows that follow each other it goes on without a break.
    /// </summary>
    /// <param name="depth">The cents, above nought and at most twelve hundred.</param>
    /// <returns>What to write in the effect column.</returns>
    /// <example><code>vib 30.0&lt;cent&gt;</code></example>
    let vib depth = Some(Effect.Vib depth)

    let por = Some Effect.Por
    let __ = None
    let ___ = None
    let hit = Some NoteColumn.Hit
    let off = Some NoteColumn.Off
    let cut = Some NoteColumn.Cut
    let c_0 = Some(NoteColumn.Play Fonia.Music.NoteNames.C0)
    let cs0 = Some(NoteColumn.Play Fonia.Music.NoteNames.Cs0)
    let db0 = Some(NoteColumn.Play Fonia.Music.NoteNames.Db0)
    let d_0 = Some(NoteColumn.Play Fonia.Music.NoteNames.D0)
    let ds0 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ds0)
    let eb0 = Some(NoteColumn.Play Fonia.Music.NoteNames.Eb0)
    let e_0 = Some(NoteColumn.Play Fonia.Music.NoteNames.E0)
    let f_0 = Some(NoteColumn.Play Fonia.Music.NoteNames.F0)
    let fs0 = Some(NoteColumn.Play Fonia.Music.NoteNames.Fs0)
    let gb0 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gb0)
    let g_0 = Some(NoteColumn.Play Fonia.Music.NoteNames.G0)
    let gs0 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gs0)
    let ab0 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ab0)
    let a_0 = Some(NoteColumn.Play Fonia.Music.NoteNames.A0)
    let as0 = Some(NoteColumn.Play Fonia.Music.NoteNames.As0)
    let bb0 = Some(NoteColumn.Play Fonia.Music.NoteNames.Bb0)
    let b_0 = Some(NoteColumn.Play Fonia.Music.NoteNames.B0)
    let c_1 = Some(NoteColumn.Play Fonia.Music.NoteNames.C1)
    let cs1 = Some(NoteColumn.Play Fonia.Music.NoteNames.Cs1)
    let db1 = Some(NoteColumn.Play Fonia.Music.NoteNames.Db1)
    let d_1 = Some(NoteColumn.Play Fonia.Music.NoteNames.D1)
    let ds1 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ds1)
    let eb1 = Some(NoteColumn.Play Fonia.Music.NoteNames.Eb1)
    let e_1 = Some(NoteColumn.Play Fonia.Music.NoteNames.E1)
    let f_1 = Some(NoteColumn.Play Fonia.Music.NoteNames.F1)
    let fs1 = Some(NoteColumn.Play Fonia.Music.NoteNames.Fs1)
    let gb1 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gb1)
    let g_1 = Some(NoteColumn.Play Fonia.Music.NoteNames.G1)
    let gs1 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gs1)
    let ab1 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ab1)
    let a_1 = Some(NoteColumn.Play Fonia.Music.NoteNames.A1)
    let as1 = Some(NoteColumn.Play Fonia.Music.NoteNames.As1)
    let bb1 = Some(NoteColumn.Play Fonia.Music.NoteNames.Bb1)
    let b_1 = Some(NoteColumn.Play Fonia.Music.NoteNames.B1)
    let c_2 = Some(NoteColumn.Play Fonia.Music.NoteNames.C2)
    let cs2 = Some(NoteColumn.Play Fonia.Music.NoteNames.Cs2)
    let db2 = Some(NoteColumn.Play Fonia.Music.NoteNames.Db2)
    let d_2 = Some(NoteColumn.Play Fonia.Music.NoteNames.D2)
    let ds2 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ds2)
    let eb2 = Some(NoteColumn.Play Fonia.Music.NoteNames.Eb2)
    let e_2 = Some(NoteColumn.Play Fonia.Music.NoteNames.E2)
    let f_2 = Some(NoteColumn.Play Fonia.Music.NoteNames.F2)
    let fs2 = Some(NoteColumn.Play Fonia.Music.NoteNames.Fs2)
    let gb2 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gb2)
    let g_2 = Some(NoteColumn.Play Fonia.Music.NoteNames.G2)
    let gs2 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gs2)
    let ab2 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ab2)
    let a_2 = Some(NoteColumn.Play Fonia.Music.NoteNames.A2)
    let as2 = Some(NoteColumn.Play Fonia.Music.NoteNames.As2)
    let bb2 = Some(NoteColumn.Play Fonia.Music.NoteNames.Bb2)
    let b_2 = Some(NoteColumn.Play Fonia.Music.NoteNames.B2)
    let c_3 = Some(NoteColumn.Play Fonia.Music.NoteNames.C3)
    let cs3 = Some(NoteColumn.Play Fonia.Music.NoteNames.Cs3)
    let db3 = Some(NoteColumn.Play Fonia.Music.NoteNames.Db3)
    let d_3 = Some(NoteColumn.Play Fonia.Music.NoteNames.D3)
    let ds3 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ds3)
    let eb3 = Some(NoteColumn.Play Fonia.Music.NoteNames.Eb3)
    let e_3 = Some(NoteColumn.Play Fonia.Music.NoteNames.E3)
    let f_3 = Some(NoteColumn.Play Fonia.Music.NoteNames.F3)
    let fs3 = Some(NoteColumn.Play Fonia.Music.NoteNames.Fs3)
    let gb3 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gb3)
    let g_3 = Some(NoteColumn.Play Fonia.Music.NoteNames.G3)
    let gs3 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gs3)
    let ab3 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ab3)
    let a_3 = Some(NoteColumn.Play Fonia.Music.NoteNames.A3)
    let as3 = Some(NoteColumn.Play Fonia.Music.NoteNames.As3)
    let bb3 = Some(NoteColumn.Play Fonia.Music.NoteNames.Bb3)
    let b_3 = Some(NoteColumn.Play Fonia.Music.NoteNames.B3)
    let c_4 = Some(NoteColumn.Play Fonia.Music.NoteNames.C4)
    let cs4 = Some(NoteColumn.Play Fonia.Music.NoteNames.Cs4)
    let db4 = Some(NoteColumn.Play Fonia.Music.NoteNames.Db4)
    let d_4 = Some(NoteColumn.Play Fonia.Music.NoteNames.D4)
    let ds4 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ds4)
    let eb4 = Some(NoteColumn.Play Fonia.Music.NoteNames.Eb4)
    let e_4 = Some(NoteColumn.Play Fonia.Music.NoteNames.E4)
    let f_4 = Some(NoteColumn.Play Fonia.Music.NoteNames.F4)
    let fs4 = Some(NoteColumn.Play Fonia.Music.NoteNames.Fs4)
    let gb4 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gb4)
    let g_4 = Some(NoteColumn.Play Fonia.Music.NoteNames.G4)
    let gs4 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gs4)
    let ab4 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ab4)
    let a_4 = Some(NoteColumn.Play Fonia.Music.NoteNames.A4)
    let as4 = Some(NoteColumn.Play Fonia.Music.NoteNames.As4)
    let bb4 = Some(NoteColumn.Play Fonia.Music.NoteNames.Bb4)
    let b_4 = Some(NoteColumn.Play Fonia.Music.NoteNames.B4)
    let c_5 = Some(NoteColumn.Play Fonia.Music.NoteNames.C5)
    let cs5 = Some(NoteColumn.Play Fonia.Music.NoteNames.Cs5)
    let db5 = Some(NoteColumn.Play Fonia.Music.NoteNames.Db5)
    let d_5 = Some(NoteColumn.Play Fonia.Music.NoteNames.D5)
    let ds5 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ds5)
    let eb5 = Some(NoteColumn.Play Fonia.Music.NoteNames.Eb5)
    let e_5 = Some(NoteColumn.Play Fonia.Music.NoteNames.E5)
    let f_5 = Some(NoteColumn.Play Fonia.Music.NoteNames.F5)
    let fs5 = Some(NoteColumn.Play Fonia.Music.NoteNames.Fs5)
    let gb5 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gb5)
    let g_5 = Some(NoteColumn.Play Fonia.Music.NoteNames.G5)
    let gs5 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gs5)
    let ab5 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ab5)
    let a_5 = Some(NoteColumn.Play Fonia.Music.NoteNames.A5)
    let as5 = Some(NoteColumn.Play Fonia.Music.NoteNames.As5)
    let bb5 = Some(NoteColumn.Play Fonia.Music.NoteNames.Bb5)
    let b_5 = Some(NoteColumn.Play Fonia.Music.NoteNames.B5)
    let c_6 = Some(NoteColumn.Play Fonia.Music.NoteNames.C6)
    let cs6 = Some(NoteColumn.Play Fonia.Music.NoteNames.Cs6)
    let db6 = Some(NoteColumn.Play Fonia.Music.NoteNames.Db6)
    let d_6 = Some(NoteColumn.Play Fonia.Music.NoteNames.D6)
    let ds6 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ds6)
    let eb6 = Some(NoteColumn.Play Fonia.Music.NoteNames.Eb6)
    let e_6 = Some(NoteColumn.Play Fonia.Music.NoteNames.E6)
    let f_6 = Some(NoteColumn.Play Fonia.Music.NoteNames.F6)
    let fs6 = Some(NoteColumn.Play Fonia.Music.NoteNames.Fs6)
    let gb6 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gb6)
    let g_6 = Some(NoteColumn.Play Fonia.Music.NoteNames.G6)
    let gs6 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gs6)
    let ab6 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ab6)
    let a_6 = Some(NoteColumn.Play Fonia.Music.NoteNames.A6)
    let as6 = Some(NoteColumn.Play Fonia.Music.NoteNames.As6)
    let bb6 = Some(NoteColumn.Play Fonia.Music.NoteNames.Bb6)
    let b_6 = Some(NoteColumn.Play Fonia.Music.NoteNames.B6)
    let c_7 = Some(NoteColumn.Play Fonia.Music.NoteNames.C7)
    let cs7 = Some(NoteColumn.Play Fonia.Music.NoteNames.Cs7)
    let db7 = Some(NoteColumn.Play Fonia.Music.NoteNames.Db7)
    let d_7 = Some(NoteColumn.Play Fonia.Music.NoteNames.D7)
    let ds7 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ds7)
    let eb7 = Some(NoteColumn.Play Fonia.Music.NoteNames.Eb7)
    let e_7 = Some(NoteColumn.Play Fonia.Music.NoteNames.E7)
    let f_7 = Some(NoteColumn.Play Fonia.Music.NoteNames.F7)
    let fs7 = Some(NoteColumn.Play Fonia.Music.NoteNames.Fs7)
    let gb7 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gb7)
    let g_7 = Some(NoteColumn.Play Fonia.Music.NoteNames.G7)
    let gs7 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gs7)
    let ab7 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ab7)
    let a_7 = Some(NoteColumn.Play Fonia.Music.NoteNames.A7)
    let as7 = Some(NoteColumn.Play Fonia.Music.NoteNames.As7)
    let bb7 = Some(NoteColumn.Play Fonia.Music.NoteNames.Bb7)
    let b_7 = Some(NoteColumn.Play Fonia.Music.NoteNames.B7)
    let c_8 = Some(NoteColumn.Play Fonia.Music.NoteNames.C8)
    let cs8 = Some(NoteColumn.Play Fonia.Music.NoteNames.Cs8)
    let db8 = Some(NoteColumn.Play Fonia.Music.NoteNames.Db8)
    let d_8 = Some(NoteColumn.Play Fonia.Music.NoteNames.D8)
    let ds8 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ds8)
    let eb8 = Some(NoteColumn.Play Fonia.Music.NoteNames.Eb8)
    let e_8 = Some(NoteColumn.Play Fonia.Music.NoteNames.E8)
    let f_8 = Some(NoteColumn.Play Fonia.Music.NoteNames.F8)
    let fs8 = Some(NoteColumn.Play Fonia.Music.NoteNames.Fs8)
    let gb8 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gb8)
    let g_8 = Some(NoteColumn.Play Fonia.Music.NoteNames.G8)
    let gs8 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gs8)
    let ab8 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ab8)
    let a_8 = Some(NoteColumn.Play Fonia.Music.NoteNames.A8)
    let as8 = Some(NoteColumn.Play Fonia.Music.NoteNames.As8)
    let bb8 = Some(NoteColumn.Play Fonia.Music.NoteNames.Bb8)
    let b_8 = Some(NoteColumn.Play Fonia.Music.NoteNames.B8)
    let c_9 = Some(NoteColumn.Play Fonia.Music.NoteNames.C9)
    let cs9 = Some(NoteColumn.Play Fonia.Music.NoteNames.Cs9)
    let db9 = Some(NoteColumn.Play Fonia.Music.NoteNames.Db9)
    let d_9 = Some(NoteColumn.Play Fonia.Music.NoteNames.D9)
    let ds9 = Some(NoteColumn.Play Fonia.Music.NoteNames.Ds9)
    let eb9 = Some(NoteColumn.Play Fonia.Music.NoteNames.Eb9)
    let e_9 = Some(NoteColumn.Play Fonia.Music.NoteNames.E9)
    let f_9 = Some(NoteColumn.Play Fonia.Music.NoteNames.F9)
    let fs9 = Some(NoteColumn.Play Fonia.Music.NoteNames.Fs9)
    let gb9 = Some(NoteColumn.Play Fonia.Music.NoteNames.Gb9)
    let g_9 = Some(NoteColumn.Play Fonia.Music.NoteNames.G9)
    let v00 = Some(Loudness 0)
    let v01 = Some(Loudness 1)
    let v02 = Some(Loudness 2)
    let v03 = Some(Loudness 3)
    let v04 = Some(Loudness 4)
    let v05 = Some(Loudness 5)
    let v06 = Some(Loudness 6)
    let v07 = Some(Loudness 7)
    let v08 = Some(Loudness 8)
    let v09 = Some(Loudness 9)
    let v10 = Some(Loudness 10)
    let v11 = Some(Loudness 11)
    let v12 = Some(Loudness 12)
    let v13 = Some(Loudness 13)
    let v14 = Some(Loudness 14)
    let v15 = Some(Loudness 15)
    let v16 = Some(Loudness 16)
    let v17 = Some(Loudness 17)
    let v18 = Some(Loudness 18)
    let v19 = Some(Loudness 19)
    let v20 = Some(Loudness 20)
    let v21 = Some(Loudness 21)
    let v22 = Some(Loudness 22)
    let v23 = Some(Loudness 23)
    let v24 = Some(Loudness 24)
    let v25 = Some(Loudness 25)
    let v26 = Some(Loudness 26)
    let v27 = Some(Loudness 27)
    let v28 = Some(Loudness 28)
    let v29 = Some(Loudness 29)
    let v30 = Some(Loudness 30)
    let v31 = Some(Loudness 31)
    let v32 = Some(Loudness 32)
    let v33 = Some(Loudness 33)
    let v34 = Some(Loudness 34)
    let v35 = Some(Loudness 35)
    let v36 = Some(Loudness 36)
    let v37 = Some(Loudness 37)
    let v38 = Some(Loudness 38)
    let v39 = Some(Loudness 39)
    let v40 = Some(Loudness 40)
    let v41 = Some(Loudness 41)
    let v42 = Some(Loudness 42)
    let v43 = Some(Loudness 43)
    let v44 = Some(Loudness 44)
    let v45 = Some(Loudness 45)
    let v46 = Some(Loudness 46)
    let v47 = Some(Loudness 47)
    let v48 = Some(Loudness 48)
    let v49 = Some(Loudness 49)
    let v50 = Some(Loudness 50)
    let v51 = Some(Loudness 51)
    let v52 = Some(Loudness 52)
    let v53 = Some(Loudness 53)
    let v54 = Some(Loudness 54)
    let v55 = Some(Loudness 55)
    let v56 = Some(Loudness 56)
    let v57 = Some(Loudness 57)
    let v58 = Some(Loudness 58)
    let v59 = Some(Loudness 59)
    let v60 = Some(Loudness 60)
    let v61 = Some(Loudness 61)
    let v62 = Some(Loudness 62)
    let v63 = Some(Loudness 63)
    let v64 = Some(Loudness 64)
