namespace Fandango.Host

open System
open System.IO
open System.Text
open Fandango.Scene

/// <summary>
/// Why a song could not be opened or saved.
/// </summary>
[<RequireQualifiedAccess>]
type ShelfFault =
    | Missing
    | Nowhere
    | Refused
    | Broken of reason: string
    | Strange of FileFault

/// <summary>
/// Where songs are kept.
/// </summary>
type Shelf =
    {
        /// Reads the song in a file.
        Load: string -> Result<Score, ShelfFault>
        /// Writes a song in a file, in place of what was there.
        Store: string -> Score -> Result<unit, ShelfFault>
        /// The paths of the songs in a folder, by name.
        Songs: string -> string list
        /// The songs a person keeps for themselves, each with its name.
        Own: unit -> (string * Score) list
    }

/// <summary>
/// What a person answers when a song that is not saved is about to go.
/// </summary>
type Leaving =
    | Save
    | Drop
    | Stay

/// <summary>
/// What a face asks a person about files.
/// </summary>
type Dialogs =
    {
        /// Asks for a song to open.
        Open: unit -> Async<string option>
        /// Asks where to save a song, given the name to suggest.
        Destination: string -> Async<string option>
        /// Asks what becomes of a song that is not saved, given its name.
        Leave: string -> Async<Leaving>
    }

module Shelf =

    let private exact = UTF8Encoding(false, true)

    /// <summary>
    /// Does something with the disk, and gives its failure as a value.
    /// </summary>
    /// <param name="act">What is done.</param>
    /// <returns>What it gives, or why it failed.</returns>
    let private safely act =
        try
            act ()
        with
        | :? FileNotFoundException
        | :? DirectoryNotFoundException -> Error ShelfFault.Missing
        | :? UnauthorizedAccessException -> Error ShelfFault.Refused
        | :? DecoderFallbackException -> Error(ShelfFault.Strange FileFault.NotText)
        | :? IOException as fault -> Error(ShelfFault.Broken fault.Message)
        | :? ArgumentException as fault -> Error(ShelfFault.Broken fault.Message)
        | :? NotSupportedException as fault -> Error(ShelfFault.Broken fault.Message)

    /// <summary>
    /// The song in a file.
    /// </summary>
    /// <param name="path">The path of the file.</param>
    /// <returns>The song, or why it cannot be had.</returns>
    let private fetched path =
        safely (fun () -> File.ReadAllBytes path |> exact.GetString |> SongFile.read |> Result.mapError ShelfFault.Strange)

    /// <summary>
    /// The name a file of a song is offered under: its words, each with a capital.
    /// </summary>
    /// <param name="path">The file.</param>
    /// <returns>The name.</returns>
    let private titled path =
        (string (Path.GetFileNameWithoutExtension(string path))).Split('-', StringSplitOptions.RemoveEmptyEntries)
        |> Array.map (fun word -> string (Char.ToUpperInvariant word[0]) + word.Substring 1)
        |> String.concat " "

    /// <summary>
    /// The songs a person keeps for themselves, in the folder <c>songs/private</c>.
    /// </summary>
    /// <param name="root">The folder that holds <c>songs</c>.</param>
    /// <returns>The songs by name. None, when there is no such folder or it cannot be read.</returns>
    /// <example><code>Submit.root "." |> Shelf.own</code></example>
    let own root =
        safely (fun () ->
            Directory.GetFiles(Path.Combine(root, "songs", "private"))
            |> Array.filter (fun path -> path.EndsWith ".fsx" || path.EndsWith SongFile.ending)
            |> Array.sort
            |> List.ofArray
            |> Ok)
        |> Result.defaultValue []
        |> List.choose (fun path -> fetched path |> Result.toOption |> Option.map (fun score -> titled path, score))

    /// <summary>
    /// The songs on the disks of this computer.
    /// </summary>
    /// <returns>The shelf.</returns>
    /// <remarks>
    /// A song is first written beside its file and then put in its place, so a computer that stops half-way leaves the
    /// old song whole.
    /// </remarks>
    /// <example><code>(Shelf.onDisk ()).Songs "."</code></example>
    let onDisk () =
        { Load = fetched
          Store =
            fun path score ->
                safely (fun () ->
                    let place =
                        match File.Exists path with
                        | true -> File.ResolveLinkTarget(path, true) |> Option.ofObj |> Option.map _.FullName
                        | false -> None
                        |> Option.defaultWith (fun () -> Path.GetFullPath path)

                    let beside = $"{place}.{Path.GetRandomFileName()}"

                    try
                        File.WriteAllText(beside, SongFile.written score, exact)
                        File.Move(beside, place, true)
                    finally
                        File.Delete beside

                    Ok())
                |> Result.mapError (fun fault ->
                    match fault with
                    | ShelfFault.Missing -> ShelfFault.Nowhere
                    | ShelfFault.Nowhere
                    | ShelfFault.Refused
                    | ShelfFault.Broken _
                    | ShelfFault.Strange _ -> fault)
          Songs =
            fun folder ->
                safely (fun () ->
                    Directory.GetFiles(folder, "*" + SongFile.ending)
                    |> Array.sortWith (fun one other -> String.Compare(one, other, StringComparison.CurrentCultureIgnoreCase))
                    |> Array.toList
                    |> Ok)
                |> Result.defaultValue []
          Own = fun () -> own (Submit.root AppContext.BaseDirectory) }

    /// <summary>
    /// Every song the desk offers: the examples, then the person's own.
    /// </summary>
    /// <param name="shelf">Where songs are kept.</param>
    /// <returns>The songs, each with its name.</returns>
    /// <example><code>Shelf.onDisk () |> Shelf.offered</code></example>
    let offered shelf = Desk.songs @ shelf.Own()

    /// <summary>
    /// The song to prepare before anyone asks to hear it. Preparing runs the script, so it is only done for a song that the desk itself offers, never for a file from elsewhere.
    /// </summary>
    /// <param name="offered">The songs the desk offers.</param>
    /// <param name="text">The text of the page.</param>
    /// <param name="paper">The page.</param>
    /// <returns>The song, or nothing when it came from a file or is new.</returns>
    /// <example><code>Paper.blank |> Shelf.ahead Desk.songs ""</code></example>
    let ahead offered text paper =
        match paper.Place, offered |> List.exists (fun (title, _) -> title = paper.Called) with
        | None, true -> Some(paper |> Paper.score text)
        | None, false
        | Some _, _ -> None

    /// <summary>
    /// The sentence that says why a song could not be opened or saved.
    /// </summary>
    /// <param name="path">The path of the song.</param>
    /// <param name="fault">The reason.</param>
    /// <returns>The sentence.</returns>
    /// <example><code>ShelfFault.Missing |> Shelf.said "Rain.fandango"</code></example>
    let said path fault =
        let name = string path |> Path.GetFileName |> string

        match fault with
        | ShelfFault.Missing -> $"{name} is not there."
        | ShelfFault.Nowhere -> $"There is no folder {Path.GetDirectoryName(string path)}."
        | ShelfFault.Refused -> $"This computer does not allow access to {name}."
        | ShelfFault.Broken reason -> $"{name}: {reason}"
        | ShelfFault.Strange FileFault.NotText -> $"{name} is not a Fandango song."
        | ShelfFault.Strange(FileFault.Newer _) -> $"{name} was made by a newer Fandango."

    /// <summary>
    /// A path as a person types it, made whole.
    /// </summary>
    /// <param name="typed">What was typed. A tilde at its beginning stands for the person's own folder.</param>
    /// <returns>The path, with the ending of a song unless it has one.</returns>
    /// <example><code>"~/Rain" |> Shelf.pointed</code></example>
    let pointed typed =
        let typed = (string typed).Trim()

        let path =
            match typed = "~" || typed.StartsWith "~/" with
            | true -> Environment.GetFolderPath Environment.SpecialFolder.UserProfile + typed.Substring 1
            | false -> typed

        match Path.HasExtension path with
        | true -> path
        | false -> path + SongFile.ending
