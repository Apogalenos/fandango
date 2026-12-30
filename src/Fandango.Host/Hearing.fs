namespace Fandango.Host

open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Scene

module Hearing =

    let private songs =
        [ "Magnet Weather", Fandango.Songs.MagnetWeather.song
          "Seven Lanterns Down", Fandango.Songs.SevenLanternsDown.song
          "Copper Orchard", Fandango.Songs.CopperOrchard.song
          "Salt Arithmetic", Fandango.Songs.SaltArithmetic.song
          "Happy Birthday", Fandango.Songs.HappyBirthday.song
          "Little Acid", Fandango.Songs.LittleAcid.song
          "Little Arpeggio", Fandango.Songs.LittleArpeggio.song
          "Little Anthem", Fandango.Songs.LittleAnthem.song
          "Little Dancefloor", Fandango.Songs.LittleDancefloor.song ]

    /// <summary>
    /// The place of an event's part among the parts of every section, counted in the order the sections are played.
    /// </summary>
    /// <param name="sizes">How many parts each section has.</param>
    /// <param name="event">The event.</param>
    /// <returns>The place.</returns>
    let private voiceOf sizes event =
        let children =
            event.Identity.Path
            |> List.choose (function
                | Child index -> Some index
                | Round _ -> None)

        match sizes, children with
        | _ :: _ :: _, section :: inner ->
            let before = sizes |> List.truncate section |> List.sum

            match sizes |> List.tryItem section, inner with
            | Some size, part :: _ when size > 1 -> before + part
            | _ -> before
        | _, first :: _ -> first
        | _, [] -> 0

    /// <summary>
    /// What a sample strikes from its beginning to its end, told as the child session tells it.
    /// </summary>
    /// <param name="title">The name of the sample.</param>
    /// <returns>The tempo and the strikes. Nothing, when there is no such sample.</returns>
    /// <example><code>Hearing.told "Magnet Weather"</code></example>
    let told title =
        let sizes = (Desk.choose title).Arrangement.Text |> Submit.sections |> List.map List.length

        songs
        |> List.tryPick (fun (name, song) ->
            match name = title, song with
            | true, Song.Made(tempo, pattern) -> Some(tempo, pattern)
            | true, Song.Faulty _
            | false, _ -> None)
        |> Option.bind (fun (tempo, pattern) ->
            match Pattern.extent pattern with
            | Empty
            | Endless -> None
            | Finite(Length.Duration total) ->
                Span.make Rational.zero total
                |> Result.toOption
                |> Option.map (fun window ->
                    tempo,
                    pattern
                    |> Pattern.query (Seed 0UL) window
                    |> List.filter (fun event -> Pattern.``|Onset|_|`` event |> Option.isSome)
                    |> List.choose (fun event ->
                        let (Span.Bounds(beat, finish)) = event.Whole

                        let voice = event |> voiceOf sizes

                        match Time.toFloat beat, Time.toFloat (Rational.subtract finish beat), event.Value with
                        | Ok begins, Ok lasts, (Sounded(_, Note.Number key) | Accented(_, Note.Number key) | Performed(_, Note.Number key, _)) ->
                            Some(Report.Note(voice, begins, lasts, key))
                        | Ok begins, Ok lasts, (Struck _ | Beaten _) -> Some(Report.Hit(voice, begins, lasts))
                        | Error _, _, _
                        | _, Error _, _ -> None)))
