namespace Fandango

open Fonia
open Fandango.Kernel

module Lowered =

    let private seed = Seed 0UL

    /// <summary>
    /// The whole of a song as a Fonia phrase.
    /// </summary>
    /// <param name="song">The song.</param>
    /// <returns>The phrase from the first beat to the song's end under its tempo, or every fault the song carries.</returns>
    /// <example><code>[ [ [ A3; E4 ] |> Notes.on sound ] |> Bars.together 2&lt;bar&gt; ] |> Song.inOrder 126.0&lt;bpm&gt; |> Lowered.song</code></example>
    let song song =
        match song with
        | Song.Faulty faults -> Error faults
        | Song.Made(tempo, pattern) ->
            match Pattern.extent pattern with
            | Empty -> Error [ NothingSounds ]
            | Endless -> Error [ SongEndless ]
            | Finite(Length.Duration total) ->
                Span.make Fonia.Music.Rational.zero total
                |> Result.mapError (fun fault -> [ SpanRefused fault ])
                |> Result.bind (fun window -> Lower.span seed window (tempo * 1.0<bpm>) pattern)
