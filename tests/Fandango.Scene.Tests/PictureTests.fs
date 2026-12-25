module Fandango.Scene.Tests.PictureTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Place
open Fandango
open Fandango.Kernel
open Fandango.Pieces
open Fandango.Scene
open Fandango.Session

/// <summary>
/// A place of the band from a name the test knows to be good.
/// </summary>
/// <param name="name">The name.</param>
/// <returns>The place.</returns>
let private place name =
    match Slot.named name with
    | Ok slot -> slot
    | Error fault -> failwith $"a place name that was meant to be good is a fault: {fault}"

/// <summary>
/// A layout from a result the test knows to be good.
/// </summary>
/// <param name="made">The result of making a layout.</param>
/// <returns>The layout.</returns>
let private laid made =
    match made with
    | Ok layout -> layout
    | Error fault -> failwith $"a layout that was meant to be good is a fault: {fault}"

let private part = [ A3 ] |> Notes.on Sounds.pluck

let private band =
    Session.empty (Seed 0UL)
    |> Session.apply Rational.zero (Play(place "bass", part))
    |> fst
    |> Session.apply Rational.zero (Level(place "bass", -6.0<dB>))
    |> fst
    |> Session.apply Rational.zero (Play(place "hats", part))
    |> fst
    |> Session.apply Rational.zero (Mute(place "hats"))
    |> fst

let private twoLoudspeakers = laid StandardLayout.stereo

let private scene = band |> Scene.at twoLoudspeakers

/// <summary>
/// A Sixel hundredth from a share of two hundred and fifty-five, worked out here and not by the encoder.
/// </summary>
/// <param name="value">The share.</param>
/// <returns>The hundredth.</returns>
let private hundredths value = int (round (float value * 100.0 / 255.0))

/// <summary>
/// The colour a decoded Sixel pixel holds.
/// </summary>
type private Decoded =
    {
        /// The red hundredths.
        Red: int
        /// The green hundredths.
        Green: int
        /// The blue hundredths.
        Blue: int
    }

/// <summary>
/// Where a reading of a Sixel text has got to.
/// </summary>
type private Read =
    {
        /// The colours named so far, in hundredths.
        Colours: Map<int, Decoded>
        /// The pixels painted so far.
        Pixels: Map<int * int, Decoded>
        /// The colour being painted.
        Colour: int
        /// The band of six rows being painted.
        Band: int
        /// The column being painted.
        Across: int
        /// The next character.
        Cursor: int
        /// The width named by the header.
        Width: int
        /// The height named by the header.
        Height: int
        /// The text after the introducer.
        Body: string
    }

/// <summary>
/// One pixel of a Sixel text, read back from the header, the colours and the bands.
/// </summary>
/// <param name="text">The Sixel text.</param>
/// <param name="column">The pixel across.</param>
/// <param name="row">The pixel down.</param>
/// <returns>The colour, in the hundredths the text named.</returns>
let private read text column row =
    let body = (string text).Replace("\u001bPq", "").Replace("\u001b\\", "")
    let size = body.IndexOf '#'
    let numbers = body.Substring(0, size).TrimStart('"').Split ';'

    let paint bits reading =
        let painted =
            [ 0 .. 5 ]
            |> List.fold
                (fun pixels down ->
                    let pixelRow = reading.Band * 6 + down

                    match pixelRow < reading.Height && (bits &&& (1 <<< down)) <> 0 with
                    | true -> pixels |> Map.add (reading.Across, pixelRow) reading.Colours[reading.Colour]
                    | false -> pixels)
                reading.Pixels

        { reading with
            Pixels = painted
            Across = reading.Across + 1 }

    let rec walk reading =
        match reading.Cursor >= reading.Body.Length with
        | true -> reading
        | false ->
            match reading.Body[reading.Cursor] with
            | '#' ->
                let rec digits taken =
                    match reading.Cursor + taken < reading.Body.Length && System.Char.IsDigit reading.Body[reading.Cursor + taken] with
                    | true -> digits (taken + 1)
                    | false -> taken

                let length = digits 1
                let colour = int (reading.Body.Substring(reading.Cursor + 1, length - 1))
                let cursor = reading.Cursor + length
                let chosen = { reading with Colour = colour; Cursor = cursor }

                match cursor < reading.Body.Length && reading.Body[cursor] = ';' with
                | true ->
                    let close = reading.Body.IndexOf('#', cursor)
                    let stop = if close < 0 then reading.Body.IndexOf('-', cursor) else close
                    let parts = reading.Body.Substring(cursor + 1, stop - cursor - 1).Split ';'

                    walk
                        { chosen with
                            Colours = chosen.Colours |> Map.add colour { Red = int parts[1]; Green = int parts[2]; Blue = int parts[3] }
                            Cursor = stop }
                | false -> walk chosen
            | '-' -> walk { reading with Band = reading.Band + 1; Across = 0; Cursor = reading.Cursor + 1 }
            | cell when cell >= '?' && cell <= '~' -> walk (paint (int cell - 63) { reading with Cursor = reading.Cursor + 1 })
            | _ -> walk { reading with Cursor = reading.Cursor + 1 }

    let read =
        walk
            { Colours = Map.empty
              Pixels = Map.empty
              Colour = 0
              Band = 0
              Across = 0
              Cursor = size
              Width = int numbers[2]
              Height = int numbers[3]
              Body = body }

    read.Pixels[column, row]

[<Fact>]
/// <summary>
/// The Sixel header names the width and the height of the picture.
/// </summary>
let ``the sixel header names the raster size`` () =
    let encoded = scene |> Picture.ofScene |> Sixel.encode
    Assert.Contains("\"1;1;48;36", encoded)

[<Fact>]
/// <summary>
/// The pixel at a loudspeaker's bearing is that mark's colour, placed by the bearing and a radius of ten.
/// </summary>
let ``a loudspeaker's pixel is its colour`` () =
    let encoded = scene |> Picture.ofScene |> Sixel.encode

    match scene.Marks[0].Where with
    | At(right, front, _) ->
        let column = 34 + int (round (right * 10.0))
        let row = 18 - int (round (front * 10.0))
        let pixel = read encoded column row
        Assert.Equal(hundredths 80, pixel.Red)
        Assert.Equal(hundredths 168, pixel.Green)
        Assert.Equal(hundredths 255, pixel.Blue)
    | Low
    | Unstated -> failwith "the first loudspeaker had no bearing"

[<Fact>]
/// <summary>
/// Bass at minus six decibels fills six of the twelve cells, and hats at nought fill all twelve and stay silent.
/// </summary>
let ``each place has one row and the bar follows the written level`` () =
    let rows = Picture.characters scene
    Assert.Contains("bass  ######......  sounding", rows)
    Assert.Contains("hats  ############  silent", rows)

[<Fact>]
/// <summary>
/// The ring carries the two loudspeakers and the sounding part at the centre.
/// </summary>
let ``the ring has the two loudspeakers and the sounding part`` () =
    let rows = Picture.characters scene |> List.filter (fun row -> row.Length = 7)
    let cells = rows |> List.map Seq.toList
    let marks = cells |> List.mapi (fun row cells -> cells |> List.mapi (fun column cell -> cell, column, row)) |> List.collect id
    Assert.Contains(('+', 3, 3), marks)
    Assert.Contains('1', marks |> List.map (fun (cell, _, _) -> cell))
    Assert.Contains('2', marks |> List.map (fun (cell, _, _) -> cell))

[<Fact>]
/// <summary>
/// A scene with nothing sounding has no cross on the ring.
/// </summary>
let ``a scene with nothing sounding has no point`` () =
    let silent =
        Session.empty (Seed 0UL)
        |> Session.apply Rational.zero (Mute(place "hats"))
        |> fst
        |> Scene.at twoLoudspeakers
        |> Picture.characters

    Assert.DoesNotContain("+", silent)

[<Fact>]
/// <summary>
/// One loudspeaker is the mark in front of the listener, and the fourth of six channels is named low.
/// </summary>
let ``one loudspeaker sits in front and the fourth of six is low`` () =
    let mono = band |> Scene.at (laid StandardLayout.mono) |> Picture.characters
    Assert.True(mono |> List.exists (fun row -> row.Contains '1'))
    let six = band |> Scene.at (laid StandardLayout.fivePointOne) |> Picture.characters
    Assert.Contains("low 4", six)

[<Fact>]
/// <summary>
/// Headphones name themselves and the ring has no loudspeaker.
/// </summary>
let ``headphones name themselves and have no mark`` () =
    let rows = band |> Scene.at Headphones |> Picture.characters
    Assert.Contains("Headphones", rows)
    let ring = rows |> List.filter (fun row -> row.Length = 7 && row.Contains '.')
    Assert.False(ring |> List.exists (fun row -> row |> Seq.exists System.Char.IsDigit))

[<Fact>]
/// <summary>
/// Encoding a picture twice gives the same text.
/// </summary>
let ``encoding twice gives the same text`` () =
    let raster = Picture.ofScene scene
    Assert.Equal(Sixel.encode raster, Sixel.encode raster)

[<Fact>]
/// <summary>
/// The text face prints the picture, then the arrangement, then each section in order.
/// </summary>
let ``the text desk follows the picture with the arrangement and the sections`` () =
    let desk =
        { Arrangement = { Title = Desk.arrangementTitle; Text = "bass |> play" }
          Sections =
            [ { Title = "Intro"; Text = "intro" }
              { Title = "Break"; Text = "break" } ] }

    let lines = Desk.lines scene desk
    let arrangement = lines |> List.findIndex ((=) Desk.arrangementTitle)
    let sections = lines |> List.findIndex ((=) Desk.sectionsTitle)
    Assert.True(arrangement > 0)
    Assert.Equal("bass |> play", lines[arrangement + 1])
    Assert.True(sections > arrangement)
    Assert.Equal("Intro", lines[sections + 1])
    Assert.Equal("intro", lines[sections + 2])
    Assert.Equal("Break", lines[sections + 3])
    Assert.Equal("break", lines[sections + 4])

[<Fact>]
/// <summary>
/// Choosing a tune puts that song in the arrangement and leaves the sections empty.
/// </summary>
let ``choosing a tune fills the arrangement and leaves the sections empty`` () =
    let desk = Desk.choose "Magnet Weather"
    Assert.Equal(Desk.arrangementTitle, desk.Arrangement.Title)
    Assert.Contains("Song.inOrder", desk.Arrangement.Text)
    Assert.Contains("Song.inOrder 138.0<bpm>", desk.Arrangement.Text)
    Assert.Empty(desk.Sections)

[<Fact>]
/// <summary>
/// A name that is not a sample leaves the desk as it opens.
/// </summary>
let ``an unknown sample leaves the desk as it opens`` () =
    Assert.Equal(Desk.opening, Desk.choose "Nothing like it")

[<Fact>]
/// <summary>
/// Each sample is a whole song, and the names do not repeat.
/// </summary>
let ``every sample is a song and the names do not repeat`` () =
    let titles = Desk.samples |> List.map _.Title
    Assert.Equal(List.length titles, titles |> List.distinct |> List.length)
    Assert.Equal(8, List.length titles)
    Assert.True(Desk.samples |> List.forall (fun sample -> sample.Text.Contains "Song.inOrder"))

[<Fact>]
/// <summary>
/// The text face prints a chosen tune under the arrangement.
/// </summary>
let ``the text face prints a chosen tune under the arrangement`` () =
    let lines = Desk.lines scene (Desk.choose "Magnet Weather")
    let arrangement = lines |> List.findIndex ((=) Desk.arrangementTitle)
    Assert.Contains("Song.inOrder 138.0<bpm>", lines[arrangement + 1])
