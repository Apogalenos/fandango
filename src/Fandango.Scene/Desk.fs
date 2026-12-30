namespace Fandango.Scene

open System.IO

/// <summary>
/// One text of the desk: the arrangement, or a section of it.
/// </summary>
type Sheet =
    {
        /// The name shown on the panel.
        Title: string
        /// The text written in the panel.
        Text: string
    }

/// <summary>
/// The texts of the desk: the whole arrangement, and the sections that open beside it.
/// </summary>
type Desk =
    {
        /// The arrangement of the whole song.
        Arrangement: Sheet
        /// The sections, in the order of their panels.
        Sections: Sheet list
    }

module Desk =

    let arrangementTitle = "Arrangement"

    let sectionsTitle = "Sections"

    let opening =
        { Arrangement = { Title = arrangementTitle; Text = "" }
          Sections = [] }

    /// <summary>
    /// One of the example songs, read from its file.
    /// </summary>
    /// <param name="title">The name of the song, which is the name of its file.</param>
    /// <returns>The name and the song.</returns>
    /// <remarks>The files stand in the folder <c>songs</c> of the repository and are built into this library.</remarks>
    let private sample title =
        let file = title + SongFile.ending
        use stream = typeof<Sheet>.Assembly.GetManifestResourceStream file
        use reader = new StreamReader(stream)

        match reader.ReadToEnd() |> SongFile.read with
        | Ok score -> title, score
        | Error fault -> invalidOp $"The example song {file} cannot be read: {fault}"

    let songs =
        [ "Magnet Weather"; "Seven Lanterns Down"; "Copper Orchard"; "Salt Arithmetic"; "Happy Birthday"; "Little Acid"; "Little Arpeggio"; "Little Anthem"; "Little Dancefloor" ]
        |> List.map sample

    let samples = songs |> List.map (fun (title, score) -> { Title = title; Text = score.Body })

    /// <summary>
    /// The desk opened on one sample song. An unknown name leaves the desk as it opens.
    /// </summary>
    /// <param name="title">The name of the sample.</param>
    /// <returns>The desk, with that song as its arrangement.</returns>
    /// <remarks>Choosing one fills the arrangement with that song. The same song is what plays.</remarks>
    /// <example><code>Desk.choose "Magnet Weather"</code></example>
    let choose title =
        match List.tryFind (fun sample -> sample.Title = title) samples with
        | None -> opening
        | Some sample -> { opening with Arrangement = { Title = arrangementTitle; Text = sample.Text } }

    /// <summary>
    /// The desk as lines: the picture as characters, then the arrangement, then each section.
    /// </summary>
    /// <param name="scene">The scene the picture is made from.</param>
    /// <param name="desk">The texts.</param>
    /// <returns>The lines, in the order a text face prints them.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Scene.at Headphones |> Desk.lines Desk.opening</code></example>
    let lines scene desk =
        Picture.characters scene
        @ [ ""; desk.Arrangement.Title; desk.Arrangement.Text; ""; sectionsTitle ]
        @ List.collect (fun section -> [ section.Title; section.Text ]) desk.Sections
