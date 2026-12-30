module Fandango.Host.Tests.HearingTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Place
open Fandango
open Fandango.Host
open Fandango.Scene
open Fandango.Session

/// <summary>
/// A session in which some named parts play.
/// </summary>
/// <param name="parts">The parts, each with its name.</param>
/// <returns>The session.</returns>
let private seated parts =
    parts
    |> List.fold
        (fun session (name, part) ->
            match Slot.named name with
            | Error _ -> session
            | Ok slot -> session |> Session.apply Rational.zero (Play(slot, part)) |> fst)
        (Session.empty (Fandango.Kernel.Seed 0UL))

[<Fact>]
/// <summary>
/// A canon put into a session has a column on the scene for each of its parts, and its melody is heard at once.
/// </summary>
let ``a seated canon has a column for each part`` () =
    let melody = "a4 c5 e5 d5 | c5 a4 g4 e4" |> Notes.on Synths.wideLead
    let session = seated [ "melody", melody; "slipping", melody |> Part.slip 1<step> 4<bar> ]

    match StandardLayout.stereo with
    | Error fault -> failwith (string fault)
    | Ok layout ->
        let scene = session |> Scene.at layout
        let names = scene.Columns |> List.map _.Name
        Assert.Contains("melody", names)
        Assert.Contains("slipping", names)
        let watched = Shown.watch Rational.zero session scene
        let column = watched.Columns |> List.find (fun column -> column.Name = "melody")
        Assert.NotEmpty(column.Notes)
        Assert.True column.Sounding

[<Fact>]
/// <summary>
/// What an example strikes is told under the part and the section that strike it.
/// </summary>
let ``a strike is told under its part in its section`` () =
    Assert.Equal(9, List.length Desk.samples)
    let voices = Submit.voices (Desk.choose "Magnet Weather").Arrangement.Text
    let struck from until =
        Hearing.told "Magnet Weather"
        |> Option.map snd
        |> Option.defaultValue []
        |> List.choose (function
            | Note(voice, begins, _, _)
            | Hit(voice, begins, _) when begins >= from && begins < until -> Some(Submit.named voices voice)
            | _ -> None)
        |> set

    Assert.Equal<Set<string>>(set [ "four"; "offbeats"; "acid" ], struck 0.0 64.0)
    Assert.Equal<Set<string>>(set [ "four"; "claps"; "offbeats"; "sixteenths"; "ground"; "body"; "acid" ], struck 64.0 128.0)
    Assert.Equal<Set<string>>(set [ "breath"; "pad"; "melody"; "answer"; "farAnswer" ], struck 128.0 192.0)
    Assert.True(Hearing.told "Nothing like it" |> Option.isNone)

/// <summary>
/// The birthday song names what it plays in the waltz, in the dance and in the last phrase, whose bars are chosen from the waltz.
/// </summary>
[<Fact>]
let ``the birthday song names its parts from the waltz to the last phrase`` () =
    let voices = Submit.voices (Desk.choose "Happy Birthday").Arrangement.Text

    let struck first last =
        Hearing.told "Happy Birthday"
        |> Option.map snd
        |> Option.defaultValue []
        |> List.choose (function
            | Note(voice, begins, _, _)
            | Hit(voice, begins, _) when begins >= 4.0 * first && begins < 4.0 * last -> Some(Submit.named voices voice)
            | _ -> None)
        |> set

    Assert.Equal<Set<string>>(set [ "upbeat" ], struck 0.0 1.0)
    Assert.Equal<Set<string>>(set [ "waltz"; "left" ], struck 1.0 9.0)
    Assert.Equal<Set<string>>(set [ "waltz"; "left"; "strings"; "cello"; "flute" ], struck 9.0 16.0)
    Assert.Equal<Set<string>>(set [ "wish"; "held"; "candles"; "acid" ], struck 16.0 20.0)
    Assert.Equal<Set<string>>(set [ "four"; "offbeats"; "body"; "acid" ], struck 20.0 28.0)
    Assert.Equal<Set<string>>(set [ "waltz"; "left"; "cello"; "flute" ], struck 64.0 68.0)
