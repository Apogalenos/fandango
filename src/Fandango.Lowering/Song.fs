namespace Fandango

open System
open Fonia
open Fandango.Kernel

/// <summary>
/// A song: sections one after another at a tempo, or every fault found in making it. A song is a value, equal to another song made the same way.
/// </summary>
type Song = private Song of tempo: float * seed: Seed * body: Result<Pattern<Strike>, SongFault list>

module Song =

    let private defaultSeed = Seed 0UL

    /// <summary>
    /// Sections one after another at a tempo.
    /// </summary>
    /// <param name="bpm">The tempo in beats a minute.</param>
    /// <param name="parts">The sections; one that repeats for ever is played through once.</param>
    /// <returns>The song; a bad tempo and every fault of every section are carried in it, to be reported together.</returns>
    /// <example><code>[ [ [ A3; E4 ] |> Notes.on sound ] |> Bars.together 2&lt;bar&gt; ] |> Song.inOrder 126.0&lt;bpm&gt;</code></example>
    let inOrder (bpm: float<bpm>) parts =
        let tempo = float bpm

        let own =
            match tempo > 0.0 && Double.IsFinite tempo with
            | true -> []
            | false -> [ TempoNotAbove tempo ]

        match own, Bars.inOrder parts with
        | [], Part.Playable pattern -> Song(tempo, defaultSeed, Ok pattern)
        | _, Part.Playable _ -> Song(tempo, defaultSeed, Error own)
        | _, Part.Faulty faults -> Song(tempo, defaultSeed, Error(own @ List.map InPart faults))

    /// <summary>
    /// The tempo and the pattern of a song, or every fault it carries.
    /// </summary>
    /// <param name="song">The song.</param>
    /// <returns>The tempo and the pattern, or the faults.</returns>
    let (|Made|Faulty|) song =
        let (Song(tempo, _, body)) = song

        match body with
        | Ok pattern -> Made(tempo, pattern)
        | Error faults -> Faulty faults

    /// <summary>
    /// The seed of a song's chance.
    /// </summary>
    /// <param name="song">The song.</param>
    /// <returns>The seed.</returns>
    let internal seedOf song =
        let (Song(_, seed, _)) = song
        seed

    /// <summary>
    /// A song with another seed for its chance; the music is the same and only the choices of chance differ.
    /// </summary>
    /// <param name="seed">The seed.</param>
    /// <param name="song">The song.</param>
    /// <returns>The song with that seed.</returns>
    let internal withSeed seed song =
        let (Song(tempo, _, body)) = song
        Song(tempo, seed, body)
