namespace Fandango.Scene

open System
open System.IO
open System.Text.RegularExpressions

/// <summary>
/// Why a text is not a song this Fandango can open.
/// </summary>
[<RequireQualifiedAccess>]
type FileFault =
    | NotText
    | Newer of format: int

/// <summary>
/// What a song file holds: the script an editor shows, and the lines above it that no editor shows.
/// </summary>
type Score =
    {
        /// The modules and packages the script needs beside those every song has, each as a line of F#.
        Opens: string list
        /// The script.
        Body: string
    }

/// <summary>
/// The song on the desk as a file: what it is called, where it is kept, and what was last kept there.
/// </summary>
type Paper =
    {
        /// The name of the song. Empty, before it has one.
        Called: string
        /// The path of its file, or nothing while it has none.
        Place: string option
        /// The script as it was opened or last saved, and the lines above it.
        Kept: Score
    }

module SongFile =

    let ending = ".fandango"

    let private format = 1

    let private mark = "// Fandango "

    let private running = [ "#r \"nuget: Fandango\""; "open Fonia"; "open Fonia.Music"; "open Fandango" ]

    /// <summary>
    /// A text with one line feed at the end of each line.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>The text, without the carriage returns of other systems.</returns>
    let private plain text =
        (string text).Replace("\r\n", "\n").Replace('\r', '\n')

    /// <summary>
    /// A song as it stands in a file: the format, the lines that let F# Interactive run it, commented out, and the script.
    /// </summary>
    /// <param name="score">The song.</param>
    /// <returns>The text of the file.</returns>
    /// <remarks>Once the lines above the script are uncommented, <c>dotnet fsi --use:song.fandango</c> runs the file.</remarks>
    /// <example><code>{ Opens = []; Body = "let bass = Synth.saw Port.pitch" } |> SongFile.written</code></example>
    let written score =
        [ $"{mark}{format}" ] @ (running @ score.Opens |> List.map ((+) "// ")) @ [ ""; plain score.Body ]
        |> String.concat "\n"

    let private heading = Regex @"^\s*(?<off>//\s*)?(?<line>open\s+(type\s+)?[A-Z][\w.]*|#[ri]\s+"".*"")\s*$"

    /// <summary>
    /// A line that stands above a script: one that opens a module or fetches a package, and whether it is commented out.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <returns>The line of F# and whether it is commented out, when it is such a line.</returns>
    let private (|Heading|_|) line =
        let found = heading.Match line

        match found.Success with
        | true -> Some(found.Groups["line"].Value, found.Groups["off"].Success)
        | false -> None

    /// <summary>
    /// The lines above a script, and the script.
    /// </summary>
    /// <param name="ours">Whether the text is a song file, in which a line that is commented out counts.</param>
    /// <param name="found">The lines found so far, the last one first.</param>
    /// <param name="blank">The empty lines since the last of them.</param>
    /// <param name="lines">The lines not read yet.</param>
    /// <returns>The lines above, the empty lines after them, and the lines of the script.</returns>
    [<TailCall>]
    let rec private parted ours found blank lines =
        match lines with
        | Heading(line, off) :: rest when ours || not off || List.contains line running -> parted ours (line :: found) [] rest
        | line :: rest when String.IsNullOrWhiteSpace line -> parted ours found (line :: blank) rest
        | rest -> List.rev found, List.rev blank, rest

    let private filing = Regex @"\n(\s*\n)*\s*(\w+\s*)?\|>\s*Song\.toWav\s+""[^""\n]*""\s*$"

    /// <summary>
    /// A script without the line at its end that writes the song in a file of sound.
    /// </summary>
    /// <param name="script">The script.</param>
    /// <returns>The script. The same one, when it has no such line.</returns>
    let private unfiled script = filing.Replace(script, "\n")

    /// <summary>
    /// The song a text holds, apart from the lines above it.
    /// </summary>
    /// <param name="ours">Whether the text is a song file.</param>
    /// <param name="lines">The lines.</param>
    /// <returns>The song.</returns>
    let private scored ours lines =
        let found, blank, rest = parted ours [] [] lines

        let kept =
            match found, ours, blank with
            | [], false, _ -> blank
            | _, _, _ :: others -> others
            | _, _, [] -> []

        { Opens =
            found
            |> List.filter (fun line -> not (List.contains line running || line.StartsWith "#r \"nuget: Fandango,"))
            |> List.distinct
          Body = kept @ rest |> String.concat "\n" |> unfiled }

    /// <summary>
    /// The song a file holds.
    /// </summary>
    /// <param name="text">The text of the file.</param>
    /// <returns>The song, or why the text is none.</returns>
    /// <remarks>
    /// Every line at the top that opens a module or fetches a package is taken off the script, whether it is commented out or
    /// not, so a file that was run by hand opens too. In a script that is no song file, a line its author commented out is
    /// left where it is. A last line that writes the song in a file of sound is taken off too: the window plays the song.
    /// </remarks>
    /// <example><code>{ Opens = []; Body = "let bass = Synth.saw Port.pitch" } |> SongFile.written |> SongFile.read</code></example>
    let read text =
        let text = plain text
        let text = text.TrimStart '\uFEFF'
        let lines = text.Split '\n' |> Array.toList
        let first = List.head lines

        match text.Contains '\000', first.StartsWith mark, Int32.TryParse(first.Substring(min first.Length mark.Length).Trim()) with
        | true, _, _ -> Error FileFault.NotText
        | false, true, (true, found) when found > format -> Error(FileFault.Newer found)
        | false, true, (true, _) -> lines |> List.tail |> scored true |> Ok
        | false, true, (false, _)
        | false, false, _ -> lines |> scored false |> Ok

module Paper =

    /// <summary>
    /// What a song is known by on this computer: its file, or its name while it has none.
    /// </summary>
    /// <param name="paper">The song.</param>
    /// <returns>The path or the name. Empty for a new song.</returns>
    /// <example><code>Paper.blank |> Paper.known</code></example>
    let known paper =
        paper.Place |> Option.defaultValue paper.Called

    let blank =
        { Called = ""
          Place = None
          Kept = { Opens = []; Body = "" } }

    /// <summary>
    /// A song that has a name and no file, as the example songs are.
    /// </summary>
    /// <param name="title">The name.</param>
    /// <param name="score">The song.</param>
    /// <returns>The paper.</returns>
    /// <example><code>{ Opens = []; Body = "let a = 1" } |> Paper.unfiled "Groove"</code></example>
    let unfiled title score =
        { Called = title
          Place = None
          Kept = score }

    /// <summary>
    /// A song that was opened from a file or saved in one, called as the file is.
    /// </summary>
    /// <param name="path">The path of the file.</param>
    /// <param name="score">The song.</param>
    /// <returns>The paper. A script of another kind has no place, so that saving it never writes over it.</returns>
    /// <example><code>{ Opens = []; Body = "let a = 1" } |> Paper.filed "/songs/Rain.fandango"</code></example>
    let filed path score =
        let path = string path

        { Called = path |> Path.GetFileNameWithoutExtension |> string
          Place = Some path |> Option.filter (fun place -> place.EndsWith SongFile.ending)
          Kept = score }

    /// <summary>
    /// Whether a script has changed since it was opened or saved.
    /// </summary>
    /// <param name="script">The script as it is now.</param>
    /// <param name="paper">The paper.</param>
    /// <returns>Whether it has. Line ends do not count.</returns>
    /// <example><code>Paper.blank |> Paper.changed "let a = 1"</code></example>
    let changed script paper =
        (string script).Replace("\r\n", "\n") <> paper.Kept.Body.Replace("\r\n", "\n")

    /// <summary>
    /// The song as it is now: the script, under the lines that stood above it.
    /// </summary>
    /// <param name="script">The script as it is now.</param>
    /// <param name="paper">The paper.</param>
    /// <returns>The song.</returns>
    /// <example><code>Paper.blank |> Paper.score "let a = 1"</code></example>
    let score script paper = { paper.Kept with Body = script }

    /// <summary>
    /// The name to call a song by.
    /// </summary>
    /// <param name="paper">The paper.</param>
    /// <returns>Its name, or the words for a song without one.</returns>
    /// <example><code>Paper.blank |> Paper.called</code></example>
    let called paper =
        match paper.Called with
        | "" -> "New song"
        | title -> title
