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

    let private acidBarA =
        [ 0, A1, true, 1
          2, A1, false, 1
          3, C2, false, 1
          5, A2, false, 1
          6, E2, false, 2
          8, A1, false, 1
          10, G1, true, 1
          11, A2, false, 1
          13, C2, false, 1
          14, E2, false, 2
          15, D2, false, 1 ]

    let private acidBarB =
        [ 0, A1, true, 1
          2, C2, true, 1
          3, E2, false, 1
          5, A2, false, 1
          6, G2, false, 2
          8, A1, false, 1
          10, E2, true, 1
          11, A2, false, 1
          13, D2, false, 1
          14, C2, false, 2
          15, G1, false, 1 ]

    /// <summary>
    /// The bass of a section: the bars A A B A of the acid piece, as many as the section has.
    /// </summary>
    /// <param name="sound">The sound of the bass.</param>
    /// <param name="bars">The bars of the section.</param>
    /// <returns>The beats and phrases.</returns>
    let private acidBass sound bars =
        List.init bars (fun bar -> bar, List.item (bar % 4) [ acidBarA; acidBarA; acidBarB; acidBarA ])
        |> List.collect (fun (bar, steps) ->
            steps
            |> List.map (fun (step, note, accented, length) ->
                let voice =
                    match accented with
                    | true -> Strength.strong sound
                    | false -> sound

                (float (4 * bar) + float step / 4.0) * 1.0<beat>, Phrase.note voice note (float length / 4.0 * 1.0<beat>)))

    /// <summary>
    /// Hits on the steps of a bar of a stated size, repeated for some bars from a bar on.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="steps">How many steps share the bar.</param>
    /// <param name="hits">The steps, from nought, that sound.</param>
    /// <param name="first">The bar, from nought, the part enters at.</param>
    /// <param name="bars">The bars of the section.</param>
    /// <returns>The beats and phrases.</returns>
    let private struckOn sound steps hits first bars =
        [ first .. bars - 1 ]
        |> List.collect (fun bar -> hits |> List.map (fun step -> (float (4 * bar) + 4.0 * float step / float steps) * 1.0<beat>, Phrase.hit sound C1))

    /// <summary>
    /// A chord of four notes struck on the fourth and the eleventh sixteenth of each bar from a bar on, each a sixteenth long.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="first">The bar, from nought, the part enters at.</param>
    /// <param name="bars">The bars of the section.</param>
    /// <returns>The beats and phrases.</returns>
    let private acidStabs sound first bars =
        [ first .. bars - 1 ]
        |> List.collect (fun bar ->
            [ 3; 10 ]
            |> List.collect (fun step ->
                [ A4; C5; E5; G5 ] |> List.map (fun note -> (float (4 * bar) + float step / 4.0) * 1.0<beat>, Phrase.note sound note 0.25<beat>)))

    /// <summary>
    /// A chord of four notes held for each bar of a section.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="bars">The bars of the section.</param>
    /// <returns>The beats and phrases.</returns>
    let private acidPad sound bars =
        List.init bars (fun bar -> [ A4; C5; E5; G5 ] |> List.map (fun note -> float (4 * bar) * 1.0<beat>, Phrase.note sound note 4.0<beat>))
        |> List.concat

    /// <summary>
    /// The song of the approved form made short: a build of four bars, a breakdown of two and a section of three, at 126 beats a minute, with the bass of two figures read from text and ordered A A B A.
    /// </summary>
    /// <returns>The phrase.</returns>
    let acidShape () =
        let kick = struckOn Sounds.tick 4 [ 0; 1; 2; 3 ]
        let clap = struckOn Sounds.tick 4 [ 1; 3 ]
        let openHat = struckOn Sounds.tick 8 [ 1; 3; 5; 7 ]
        let hats = struckOn Sounds.tick 16 [ 0; 1; 3; 4; 5; 7; 8; 9; 11; 12; 13; 15 ]

        let build =
            section
                [ acidBass Sounds.bass 4
                  kick 0 4
                  clap 1 4
                  openHat 1 4
                  hats 2 4
                  acidStabs Sounds.pluck 3 4 ]

        let breakdown = section [ acidBass Sounds.bass 2; acidPad Sounds.pluck 2; struckOn Sounds.tick 16 [ 12; 13; 14; 15 ] 1 2 ]

        let back =
            section
                [ acidBass Sounds.bass 3
                  kick 0 3
                  clap 0 3
                  openHat 0 3
                  hats 0 3
                  acidStabs Sounds.pluck 1 3 ]

        Phrase.together [ placed 0.0 build; placed 16.0 breakdown; placed 24.0 back ] |> Phrase.tempo 126.0<bpm>
