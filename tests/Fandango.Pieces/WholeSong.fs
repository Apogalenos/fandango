namespace Fandango.Pieces

open Fonia
open Fonia.Music

module WholeSong =

    /// <summary>
    /// A note a beat long.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="beat">The beat it starts at.</param>
    /// <param name="note">The note.</param>
    /// <returns>The beat and the phrase.</returns>
    let private beatNote sound beat note = beat * 1.0<beat>, Phrase.note sound note 1.0<beat>

    /// <summary>
    /// The bass line of a section: A1, A1, C2, E2 to the bar.
    /// </summary>
    /// <param name="bars">The bars.</param>
    /// <returns>The beats and phrases.</returns>
    let private bassLine bars =
        List.init (4 * bars) (fun beat -> beatNote Sounds.bass (float beat) (List.item (beat % 4) [ A1; A1; C2; E2 ]))

    /// <summary>
    /// A hit on every beat, four to the bar.
    /// </summary>
    /// <param name="bars">The bars.</param>
    /// <returns>The beats and phrases.</returns>
    let private kicks bars =
        List.init (4 * bars) (fun beat -> float beat * 1.0<beat>, Phrase.hit Sounds.tick C1)

    /// <summary>
    /// A hit on every half beat, eight to the bar.
    /// </summary>
    /// <param name="bars">The bars.</param>
    /// <returns>The beats and phrases.</returns>
    let private hats bars =
        List.init (8 * bars) (fun half -> float half / 2.0 * 1.0<beat>, Phrase.hit Sounds.tick C1)

    /// <summary>
    /// A chord of three notes to the bar, each four beats long.
    /// </summary>
    /// <param name="bars">The bars.</param>
    /// <returns>The beats and phrases.</returns>
    let private pad bars =
        List.init bars (fun bar -> [ A3; C4; E4 ] |> List.map (fun note -> float (4 * bar) * 1.0<beat>, Phrase.note Sounds.pluck note 4.0<beat>))
        |> List.concat

    /// <summary>
    /// Two notes to the bar, half a beat late, E4 then A4, each two beats long except the last of a section, which is cut.
    /// </summary>
    /// <param name="bars">The bars.</param>
    /// <returns>The beats and phrases.</returns>
    let private stabs bars =
        List.init (2 * bars) (fun index ->
            let beat = float (2 * index) + 0.5
            let length = (match index = 2 * bars - 1 with
                          | true -> 1.5
                          | false -> 2.0)
            beat * 1.0<beat>, Phrase.note Sounds.pluck (List.item (index % 2) [ E4; A4 ]) (length * 1.0<beat>))

    /// <summary>
    /// Voices played together: all their events by the beat, a voice earlier in the list first when two meet.
    /// </summary>
    /// <param name="voices">The voices, each a list of beats and phrases.</param>
    /// <returns>The phrase of the section.</returns>
    let private section voices = voices |> List.concat |> List.sortBy fst |> Phrase.at

    /// <summary>
    /// A section moved to the beat it starts at.
    /// </summary>
    /// <param name="start">The beat.</param>
    /// <param name="phrase">The section.</param>
    /// <returns>The moved section.</returns>
    let private placed start phrase = Phrase.shift (start * 1.0<beat>) phrase

    /// <summary>
    /// The song of nine bars at 126 beats a minute: an intro of one bar, a verse of two, a chorus of two, the verse again, a breakdown of one and an outro of one.
    /// </summary>
    /// <returns>The phrase.</returns>
    let nineBars () =
        let intro = section [ bassLine 1; hats 1 ]
        let verse = section [ bassLine 2; kicks 2; hats 2 ]
        let chorus = section [ bassLine 2; kicks 2; hats 2; stabs 2 ]
        let breakdown = section [ bassLine 1; pad 1 ]
        let outro = section [ hats 1 ]

        Phrase.together
            [ placed 0.0 intro
              placed 4.0 verse
              placed 12.0 chorus
              placed 20.0 verse
              placed 28.0 breakdown
              placed 32.0 outro ]
        |> Phrase.tempo 126.0<bpm>

    /// <summary>
    /// The same song with the chorus and the outro changed places.
    /// </summary>
    /// <returns>The phrase.</returns>
    let nineBarsSwapped () =
        let intro = section [ bassLine 1; hats 1 ]
        let verse = section [ bassLine 2; kicks 2; hats 2 ]
        let chorus = section [ bassLine 2; kicks 2; hats 2; stabs 2 ]
        let breakdown = section [ bassLine 1; pad 1 ]
        let outro = section [ hats 1 ]

        Phrase.together
            [ placed 0.0 intro
              placed 4.0 verse
              placed 12.0 outro
              placed 16.0 verse
              placed 24.0 breakdown
              placed 28.0 chorus ]
        |> Phrase.tempo 126.0<bpm>
