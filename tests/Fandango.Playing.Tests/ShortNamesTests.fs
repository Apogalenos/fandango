module Fandango.Playing.Tests.ShortNamesTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Pieces
open Fandango.Playing
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts
open Fandango.Playing.Tests.Driver

let private eights = Sounds.tick |> Hits.evenly 8<hit> 8<step>

let hatsNow = Band.hats

let bassNow = Band.bass

let swing = Live.change (Part.swing 58<pct>)

let stranger = Live.change (Part.mutate 10<pct>)

let fill = Live.once (Part.turn 2<step>)

let back1 = Live.undo

/// <summary>
/// The lines typed at samples against a cell of their own, as a player types them one after the other.
/// </summary>
/// <param name="lines">The samples heard and the lines.</param>
/// <returns>The session in the cell at the end, and what each line answered.</returns>
let private typedAt lines =
    let cell = Cells.make empty
    let replies = lines |> List.map (fun (sample, does) -> typed cell { Sample = sample; Does = does })
    cell.Read(), replies

[<Fact>]
/// <summary>
/// The short name for a swing, prepared at home, gives on stage what the long line gives.
/// </summary>
let ``the prepared swing on the hats gives what the long line gives`` () =
    let short, shortReplies =
        typedAt [ 0L, (fun () -> eights |> Part.play hatsNow); 144000L, (fun () -> hatsNow |> swing) ]

    let long, longReplies =
        typedAt [ 0L, (fun () -> eights |> Part.play Band.hats); 144000L, (fun () -> Band.hats |> Live.change (Part.swing 58<pct>)) ]

    agree (long, short)
    agree (longReplies, shortReplies)
    agree (run [ whole 0, Play(hats, eights); whole 6, Change(hats, Part.swing 58<pct>) ], (short, shortReplies))

[<Fact>]
/// <summary>
/// The short name for a mutation on the bass gives what the long line gives.
/// </summary>
let ``the prepared stranger on the bass gives what the long line gives`` () =
    let short, _ = typedAt [ 0L, (fun () -> figure |> Part.play bassNow); 144000L, (fun () -> bassNow |> stranger) ]
    agree (fst (run [ whole 0, Play(bass, figure); whole 6, Change(bass, Part.mutate 10<pct>) ]), short)

[<Fact>]
/// <summary>
/// The short name for a fill gives what the once command gives.
/// </summary>
let ``the prepared fill on the hats gives what the once command gives`` () =
    let short, _ = typedAt [ 0L, (fun () -> eights |> Part.play hatsNow); 144000L, (fun () -> hatsNow |> fill) ]
    agree (fst (run [ whole 0, Play(hats, eights); whole 6, Once(hats, Part.turn 2<step>) ]), short)

[<Fact>]
/// <summary>
/// The short name for an undo gives what the undo command gives.
/// </summary>
let ``the prepared back1 on the bass gives what the undo command gives`` () =
    let short, replies =
        typedAt
            [ 0L, (fun () -> figure |> Part.play bassNow)
              144000L, (fun () -> bassNow |> stranger)
              240000L, (fun () -> bassNow |> back1) ]

    agree (run [ whole 0, Play(bass, figure); whole 6, Change(bass, Part.mutate 10<pct>); whole 10, Undo bass ], (short, replies))

[<Fact>]
/// <summary>
/// A prepared name is a function of a place: given a place that plays nothing it declines as the long line does.
/// </summary>
let ``a prepared name is a function of a place`` () =
    let cell = Cells.make empty
    Home.install (homeAt cell 0L)
    agree ([ Declined [ NothingPlaying kick ]; Declined [ NothingPlaying kick ]; Declined [ NothingToUndo kick ] ], [ swing Band.kick; fill Band.kick; back1 Band.kick ])
    agree (empty, cell.Read())

[<Fact>]
/// <summary>
/// A name bound to a place at home keeps the place whatever a later binding does to the name: the place is a value.
/// </summary>
let ``a place bound at home is a value that later bindings do not change`` () =
    let before = hatsNow
    let hatsNow = Band.kick
    agree (Band.hats, before)
    agree (Band.kick, hatsNow)
