namespace Fandango.Scene

module Sixel =

    /// <summary>
    /// A colour as the hundredths Sixel names, from nought to a hundred.
    /// </summary>
    /// <param name="value">The share from nought to two hundred and fifty-five.</param>
    /// <returns>The hundredths.</returns>
    let private hundredths value = int (round (float value * 100.0 / 255.0))

    /// <summary>
    /// The colours of a picture, in the order they first appear.
    /// </summary>
    /// <param name="raster">The picture.</param>
    /// <returns>The colours.</returns>
    let private palette raster = raster.Pixels |> List.distinct

    /// <summary>
    /// One colour named for a Sixel device.
    /// </summary>
    /// <param name="index">The colour's index.</param>
    /// <param name="colour">The colour.</param>
    /// <returns>The definition.</returns>
    let private define index colour =
        $"#{index};2;{hundredths colour.Red};{hundredths colour.Green};{hundredths colour.Blue}"

    /// <summary>
    /// One band of six rows, each colour written across before the band steps down.
    /// </summary>
    /// <param name="raster">The picture.</param>
    /// <param name="colours">The colours, in palette order.</param>
    /// <param name="band">The first row of the band.</param>
    /// <returns>The band.</returns>
    let private band raster colours band =
        colours
        |> List.mapi (fun index colour ->
            let cells =
                [ 0 .. raster.Width - 1 ]
                |> List.map (fun column ->
                    let bits =
                        [ 0 .. 5 ]
                        |> List.fold
                            (fun bits down ->
                                let row = band + down

                                match row < raster.Height && raster.Pixels[row * raster.Width + column] = colour with
                                | true -> bits + (1 <<< down)
                                | false -> bits)
                            0

                    char (63 + bits))
                |> List.toArray
                |> System.String

            $"#{index}{cells}")
        |> String.concat ""

    /// <summary>
    /// A picture as Sixel text. The header names the width and the height of the picture.
    /// </summary>
    /// <param name="raster">The picture.</param>
    /// <returns>The Sixel text.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Scene.at Headphones |> Picture.ofScene |> Sixel.encode</code></example>
    let encode raster =
        let colours = palette raster
        let defined = colours |> List.mapi define |> String.concat ""

        let bands =
            [ 0 .. 6 .. raster.Height - 1 ]
            |> List.map (fun start -> band raster colours start + "-")
            |> String.concat ""

        $"\u001bPq\"1;1;{raster.Width};{raster.Height}{defined}{bands}\u001b\\"
