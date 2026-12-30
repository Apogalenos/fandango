module Fandango.Offline.Tests.ExampleSongsTests

open Xunit
open Fonia
open Fandango

/// <summary>
/// Every example song is heard from its beginning to its end: nothing is faulty, nothing goes over full scale, and no ten seconds are silent.
/// </summary>
[<Fact>]
let ``every example song sounds whole and keeps under full scale`` () =
    let songs =
        [ "Magnet Weather", Fandango.Songs.MagnetWeather.song
          "Seven Lanterns Down", Fandango.Songs.SevenLanternsDown.song
          "Copper Orchard", Fandango.Songs.CopperOrchard.song
          "Salt Arithmetic", Fandango.Songs.SaltArithmetic.song
          "Happy Birthday", Fandango.Songs.HappyBirthday.song
          "Little Acid", Fandango.Songs.LittleAcid.song
          "Little Arpeggio", Fandango.Songs.LittleArpeggio.song
          "Little Anthem", Fandango.Songs.LittleAnthem.song
          "Little Dancefloor", Fandango.Songs.LittleDancefloor.song ]

    for title, song in songs do
        match Song.rendered song with
        | Error faults -> failwith $"{title}: {faults}"
        | Ok samples ->
            let peaks = samples |> Array.chunkBySize 480000 |> Array.map (Array.map abs >> Array.max)
            Assert.True(Array.max peaks < 1.0f, $"{title}: {Array.max peaks}")
            Assert.True(peaks |> Array.take (Array.length peaks - 1) |> Array.forall (fun peak -> peak > 0.05f), title)
