namespace Fandango

open System
open System.IO
open System.Security
open Fonia
open Fonia.Wav

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Song =

    let private rate = 48000

    let private tail = 2.0<s>

    /// <summary>
    /// Pieces of work done as many at once as there are processors, what they give kept in their order.
    /// </summary>
    /// <param name="pieces">The pieces of work.</param>
    /// <returns>What they give, one after another.</returns>
    let private sideBySide pieces =
        pieces |> Array.ofList |> Array.Parallel.map (fun work -> work ()) |> List.concat

    /// <summary>
    /// A song rendered to its samples at 48000 hertz with a 2.0 second tail.
    /// </summary>
    /// <param name="song">The song.</param>
    /// <returns>The samples, or every fault.</returns>
    let internal rendered song =
        song
        |> Lowered.gathered sideBySide
        |> Result.bind (fun phrase ->
            Score.compile (rate * 1<Hz>) phrase |> Result.mapError (fun faults -> [ NotCompiled faults ]))
        |> Result.bind (fun compiled -> Score.render tail compiled |> Result.mapError (fun fault -> [ NotRendered fault ]))

    /// <summary>
    /// A song as the bytes of a 32-bit float WAV file.
    /// </summary>
    /// <param name="song">The song.</param>
    /// <returns>The bytes, or every fault.</returns>
    let internal bytes song =
        rendered song
        |> Result.bind (fun samples ->
            Recording.create rate [| samples |]
            |> Result.mapError (fun fault -> [ NotRecorded fault ])
            |> Result.bind (fun recording -> WavWriter.write recording Float32 |> Result.mapError (fun fault -> [ NotWritten fault ])))

    /// <summary>
    /// Bytes written to a file, each exception the call is documented to throw turned into a fault by its type.
    /// </summary>
    /// <param name="path">The path.</param>
    /// <param name="content">The bytes.</param>
    /// <returns>Unit, or the fault.</returns>
    let private stored path (content: ReadOnlyMemory<byte>) =
        try
            File.WriteAllBytes(path, content.Span)
            Ok()
        with
        | :? DirectoryNotFoundException -> Error [ DirectoryMissing path ]
        | :? PathTooLongException -> Error [ PathTooLong path ]
        | :? ArgumentException as refusal -> Error [ PathRefused(path, refusal.Message) ]
        | :? NotSupportedException as refusal -> Error [ PathRefused(path, refusal.Message) ]
        | :? UnauthorizedAccessException -> Error [ NotAllowedHere path ]
        | :? SecurityException -> Error [ NotAllowedHere path ]
        | :? IOException as refusal -> Error [ NotStored(path, refusal.Message) ]

    /// <summary>
    /// A song rendered at 48000 hertz with a 2.0 second tail and written as a 32-bit float WAV file.
    /// </summary>
    /// <param name="path">The file to write.</param>
    /// <param name="song">The song.</param>
    /// <returns>Unit when the file is written, otherwise every fault found together: of the song, of the rendering and of the path.</returns>
    /// <example><code>[ [ [ A3; E4 ] |> Notes.on sound ] |> Bars.together 2&lt;bar&gt; ] |> Song.inOrder 126.0&lt;bpm&gt; |> Song.toWav "song.wav"</code></example>
    let toWav path song =
        let own =
            match String.forall Char.IsWhiteSpace path with
            | true -> [ PathEmpty ]
            | false -> []

        match own, bytes song with
        | [], Ok content -> stored path content
        | _, Ok _ -> Error own
        | _, Error faults -> Error(own @ faults)
