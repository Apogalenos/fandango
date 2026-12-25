namespace Fandango

open Fonia
open Fandango.Kernel

module Lowered =

    /// <summary>
    /// The whole of a song as a Fonia phrase, the instruments' phrases gathered in a given way.
    /// </summary>
    /// <param name="gather">How the pieces of work are done and what they give put one after another, in their order.</param>
    /// <param name="song">The song.</param>
    /// <returns>The phrase from the first beat to the song's end under its tempo, or every fault the song carries.</returns>
    /// <example><code>[ [ [ A3; E4 ] |> Notes.on sound ] |> Bars.together 2&lt;bar&gt; ] |> Song.inOrder 126.0&lt;bpm&gt; |> Lowered.gathered (List.collect (fun work -> work ()))</code></example>
    let gathered gather song =
        match song with
        | Song.Faulty faults -> Error faults
        | Song.Made(tempo, pattern) ->
            match Pattern.extent pattern with
            | Empty -> Error [ NothingSounds ]
            | Endless -> Error [ SongEndless ]
            | Finite(Length.Duration total) ->
                Span.make Fonia.Music.Rational.zero total
                |> Result.mapError (fun fault -> [ SpanRefused fault ])
                |> Result.bind (fun window ->
                    pattern |> Pattern.query (Song.seedOf song) window |> Lower.gathered gather (tempo * 1.0<bpm>))

    /// <summary>
    /// The whole of a song as a Fonia phrase.
    /// </summary>
    /// <param name="song">The song.</param>
    /// <returns>The phrase from the first beat to the song's end under its tempo, or every fault the song carries.</returns>
    /// <example><code>[ [ [ A3; E4 ] |> Notes.on sound ] |> Bars.together 2&lt;bar&gt; ] |> Song.inOrder 126.0&lt;bpm&gt; |> Lowered.song</code></example>
    let song song =
        song |> gathered (List.collect (fun work -> work ()))
