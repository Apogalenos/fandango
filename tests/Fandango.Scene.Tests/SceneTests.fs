module Fandango.Scene.Tests.SceneTests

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

let private twoLoudspeakers = laid StandardLayout.stereo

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

let private scene = band |> Scene.at twoLoudspeakers

/// <summary>
/// The column of the scene whose place has this name.
/// </summary>
/// <param name="name">The name of the place.</param>
/// <returns>The column.</returns>
let private column name = scene.Columns |> List.find (fun column -> column.Name = name)

[<Fact>]
/// <summary>
/// Bass is heard at the level the session wrote, and hats are not heard.
/// </summary>
let ``bass is heard at its written level and hats are not`` () =
    let bass = column "bass"
    let hats = column "hats"
    Assert.True bass.Sounding
    Assert.Equal(Written -6.0<dB>, bass.Level)
    Assert.False hats.Sounding
    Assert.Equal(Written 0.0<dB>, hats.Level)

[<Fact>]
/// <summary>
/// The places come in name order.
/// </summary>
let ``the places come in name order`` () =
    Assert.Equal<string list>([ "bass"; "hats" ], scene.Columns |> List.map _.Name)

[<Fact>]
/// <summary>
/// Two loudspeakers give two marks, each in the horizontal plane, one to either side.
/// </summary>
let ``two loudspeakers sit in the horizontal plane one to either side`` () =
    Assert.Equal(2, scene.Marks.Length)

    match scene.Marks with
    | [ { Where = At(left, front, lift) }; { Where = At(right, otherFront, otherLift) } ] ->
        Assert.Equal(0.0, lift)
        Assert.Equal(0.0, otherLift)
        Assert.True(front > 0.0)
        Assert.True(otherFront > 0.0)
        Assert.True(left * right < 0.0)
    | _ -> failwith "two loudspeakers were not two placed marks"

[<Fact>]
/// <summary>
/// The marks are the bearings of the layout, in the device's order.
/// </summary>
let ``the marks are the bearings of the layout`` () =
    let expected =
        match twoLoudspeakers with
        | Loudspeakers (Arrangement.Channels channels) ->
            channels
            |> List.mapi (fun index channel ->
                match channel with
                | Loudspeaker (Bearing.Shares(right, front, lift)) ->
                    { Channel = index; Where = At(right, front, lift) }
                | LowFrequency -> { Channel = index; Where = Low }
                | NoStatedPlace -> { Channel = index; Where = Unstated })
        | Headphones -> failwith "two loudspeakers were read as headphones"

    Assert.Equal<Mark list>(expected, scene.Marks)

[<Fact>]
/// <summary>
/// Asking twice over the same session and the same layout gives the same scene.
/// </summary>
let ``asking twice gives the same scene`` () =
    Assert.Equal(scene, band |> Scene.at twoLoudspeakers)

[<Fact>]
/// <summary>
/// A six-channel layout gives six marks, and the fourth is the low-frequency channel.
/// </summary>
let ``the fourth channel of six is the low-frequency channel`` () =
    let marks = band |> Scene.at (laid StandardLayout.fivePointOne) |> _.Marks
    Assert.Equal(6, marks.Length)
    Assert.Equal(Low, marks[3].Where)
    Assert.Equal(3, marks[3].Channel)

[<Fact>]
/// <summary>
/// One loudspeaker gives one placed mark.
/// </summary>
let ``one loudspeaker gives one placed mark`` () =
    let marks = band |> Scene.at (laid StandardLayout.mono) |> _.Marks
    Assert.Equal(1, marks.Length)
    Assert.Equal(0, marks[0].Channel)

    match marks[0].Where with
    | At _ -> ()
    | Low
    | Unstated -> failwith "the one loudspeaker had no bearing"

[<Fact>]
/// <summary>
/// Headphones give no mark, and the scene says so.
/// </summary>
let ``headphones give no mark`` () =
    let heard = band |> Scene.at Headphones
    Assert.Empty heard.Marks
    Assert.True heard.Headphones
    Assert.False scene.Headphones

[<Fact>]
/// <summary>
/// An empty session has no place and no point, and still has the marks of the layout.
/// </summary>
let ``an empty session has no place and no point`` () =
    let empty = Session.empty (Seed 0UL) |> Scene.at twoLoudspeakers
    Assert.Empty empty.Columns
    Assert.Empty empty.Points
    Assert.Equal(2, empty.Marks.Length)

[<Fact>]
/// <summary>
/// A place that is silent has a column and no point.
/// </summary>
let ``a silent place has a column and no point`` () =
    let silent =
        Session.empty (Seed 0UL)
        |> Session.apply Rational.zero (Mute(place "hats"))
        |> fst
        |> Scene.at twoLoudspeakers

    Assert.Equal<string list>([ "hats" ], silent.Columns |> List.map _.Name)
    Assert.False silent.Columns[0].Sounding
    Assert.Empty silent.Points

[<Fact>]
/// <summary>
/// A sounding part sits with the listener, and the point says it has no place.
/// </summary>
let ``a sounding part sits with the listener`` () =
    Assert.Equal<string list>([ "bass" ], scene.Points |> List.map _.Name)
    let point = scene.Points[0]
    Assert.Equal(0.0, point.Right)
    Assert.Equal(0.0, point.Front)
    Assert.Equal(0.0, point.Lift)
    Assert.True point.Unplaced
    Assert.Equal(Written -6.0<dB>, point.Level)
    Assert.Empty point.Trail

[<Fact>]
/// <summary>
/// The scene is read at the beat the session has handed, in the first bar.
/// </summary>
let ``the scene is read at the handed beat in the first bar`` () =
    Assert.Equal(Rational.zero, scene.Beat)
    Assert.Equal(1, scene.Bar)

[<Fact>]
/// <summary>
/// A muted place keeps the level the session wrote.
/// </summary>
let ``a muted place keeps the level the session wrote`` () =
    let muted =
        band
        |> Session.apply Rational.zero (Level(place "hats", -12.0<dB>))
        |> fst
        |> Scene.at twoLoudspeakers

    let hats = muted.Columns |> List.find (fun column -> column.Name = "hats")
    Assert.False hats.Sounding
    Assert.Equal(Written -12.0<dB>, hats.Level)
