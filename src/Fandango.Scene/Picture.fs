namespace Fandango.Scene

open Fonia

/// <summary>
/// One colour of the picture, in red, green and blue from nought to two hundred and fifty-five.
/// </summary>
type Colour =
    {
        /// The red share.
        Red: int
        /// The green share.
        Green: int
        /// The blue share.
        Blue: int
    }

/// <summary>
/// A picture made of colours, one per pixel, row by row from the top.
/// </summary>
type Raster =
    {
        /// The number of pixels across.
        Width: int
        /// The number of pixels down.
        Height: int
        /// The pixels, row by row.
        Pixels: Colour list
    }

module Picture =

    let private width = 48

    let private height = 36

    let private barWidth = 16

    let private discRadius = 10

    let private discColumn = 34

    let private discRow = 18

    let private ringRadius = 3

    let private ground = { Red = 22; Green = 22; Blue = 26 }

    let private track = { Red = 54; Green = 54; Blue = 62 }

    let private listener = { Red = 140; Green = 140; Blue = 150 }

    let private pointColour = { Red = 244; Green = 244; Blue = 248 }

    let private places =
        [ { Red = 80; Green = 168; Blue = 255 }
          { Red = 196; Green = 120; Blue = 255 }
          { Red = 255; Green = 176; Blue = 72 }
          { Red = 72; Green = 214; Blue = 160 }
          { Red = 255; Green = 96; Blue = 128 }
          { Red = 255; Green = 214; Blue = 64 } ]

    /// <summary>
    /// The colour of a place, taken from a fixed list in the order the places are given.
    /// </summary>
    /// <param name="index">The place, from nought.</param>
    /// <returns>The colour.</returns>
    let private placeColour index = places[index % places.Length]

    /// <summary>
    /// How much of a full bar a written level fills. Nought decibels fills it, and each twenty decibels down divides it by ten.
    /// </summary>
    /// <param name="reading">The level.</param>
    /// <returns>The share, from nought to one.</returns>
    let private shareOf reading =
        let written =
            match reading with
            | Written level -> level
            | Heard(level, _) -> level

        let amplitude = 10.0 ** (written / 20.0<Fonia.dB>)

        match amplitude > 1.0, amplitude < 0.0 with
        | true, _ -> 1.0
        | _, true -> 0.0
        | false, false -> amplitude

    /// <summary>
    /// How many cells of a run a share fills.
    /// </summary>
    /// <param name="cells">The length of the run.</param>
    /// <param name="share">The share, from nought to one.</param>
    /// <returns>The number of filled cells.</returns>
    let private filled cells share = int (round (float cells * share))

    /// <summary>
    /// The pixel of one place in the picture.
    /// </summary>
    /// <param name="scene">The scene.</param>
    /// <param name="column">The pixel across.</param>
    /// <param name="row">The pixel down.</param>
    /// <returns>The colour.</returns>
    let private pixel scene column row =
        let slot =
            match scene.Columns with
            | [] -> 0
            | columns -> height / columns.Length

        let bar =
            scene.Columns
            |> List.mapi (fun index place -> index, place)
            |> List.tryFind (fun (index, _) -> column < barWidth && row >= index * slot && row < (index + 1) * slot)

        let onDisc =
            let across = column - discColumn
            let down = row - discRow
            across * across + down * down <= discRadius * discRadius

        let mark =
            scene.Marks
            |> List.tryFind (fun mark ->
                match mark.Where with
                | At(right, front, _) ->
                    let across = discColumn + int (round (right * float discRadius))
                    let down = discRow - int (round (front * float discRadius))
                    column = across && row = down
                | Low
                | Unstated -> false)

        let atListener = column = discColumn && row = discRow && not scene.Points.IsEmpty

        match bar, mark, atListener, onDisc with
        | _, Some placed, _, _ -> placeColour placed.Channel
        | _, _, true, _ -> pointColour
        | Some(index, place), _, _, _ when column < filled barWidth (shareOf place.Level) -> placeColour index
        | Some _, _, _, _ -> track
        | _, _, _, true -> listener
        | _, _, _, false -> ground

    /// <summary>
    /// The picture of a scene: a bar for each place, and a disc of the room with a mark for each loudspeaker.
    /// </summary>
    /// <param name="scene">The scene.</param>
    /// <returns>The picture. A low-frequency channel has no mark on the disc. A sounding part with no place is the centre.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Scene.at Headphones |> Picture.ofScene</code></example>
    let ofScene scene =
        let pixels =
            [ for row in 0 .. height - 1 do
                  for column in 0 .. width - 1 do
                      pixel scene column row ]

        { Width = width
          Height = height
          Pixels = pixels }

    /// <summary>
    /// One row for each place: its name, a bar of twelve cells, and whether it is heard.
    /// </summary>
    /// <param name="columns">The places.</param>
    /// <returns>The rows.</returns>
    let private bars columns =
        columns
        |> List.map (fun column ->
            match column.Sounding with
            | sounding ->
                let cells = 12
                let count = filled cells (shareOf column.Level)
                let bar = String.init cells (fun index -> if index < count then "#" else ".")
                let heard = if sounding then "sounding" else "silent"
                $"{column.Name}  {bar}  {heard}")

    /// <summary>
    /// The character at one cell of the ring.
    /// </summary>
    /// <param name="scene">The scene.</param>
    /// <param name="column">The cell across.</param>
    /// <param name="row">The cell down.</param>
    /// <returns>The character.</returns>
    let private ringCell scene column row =
        let mark =
            scene.Marks
            |> List.tryFind (fun mark ->
                match mark.Where with
                | At(right, front, _) ->
                    let across = ringRadius + int (round (right * float ringRadius))
                    let down = ringRadius - int (round (front * float ringRadius))
                    column = across && row = down
                | Low
                | Unstated -> false)

        match mark, column = ringRadius && row = ringRadius with
        | Some placed, _ -> char (int '1' + placed.Channel)
        | None, true when not scene.Points.IsEmpty -> '+'
        | None, true -> '·'
        | None, false -> '.'

    /// <summary>
    /// The ring of the room: one character per cell, a digit for a loudspeaker, a cross for a sounding part.
    /// </summary>
    /// <param name="scene">The scene.</param>
    /// <returns>The lines of the ring.</returns>
    let private ring scene =
        [ for row in 0 .. ringRadius * 2 do
              String.init (ringRadius * 2 + 1) (fun column -> string (ringCell scene column row)) ]

    /// <summary>
    /// A channel that has no bearing, named in the order of the device.
    /// </summary>
    /// <param name="mark">The channel.</param>
    /// <returns>The line, or nothing when the channel has a bearing.</returns>
    let private unplaced mark =
        match mark.Where with
        | At _ -> None
        | Low -> Some $"low {mark.Channel + 1}"
        | Unstated -> Some $"unstated {mark.Channel + 1}"

    /// <summary>
    /// The same picture as lines of characters: one row per place, then the ring of the room.
    /// </summary>
    /// <param name="scene">The scene.</param>
    /// <returns>The lines. Headphones name themselves and have no mark.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Scene.at Headphones |> Picture.characters</code></example>
    let characters scene =
        let ears =
            match scene.Headphones with
            | true -> [ "Headphones" ]
            | false -> []

        ears
        @ bars scene.Columns
        @ ring scene
        @ List.choose unplaced scene.Marks
