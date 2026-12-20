module Fandango.Playing.Tests.VerbTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Pieces
open Fandango.Playing
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts
open Fandango.Session.Tests.SimulatedSessionTests
open Fandango.Playing.Tests.Driver

let private clap = slot "clap"

let private pad = slot "pad"

/// <summary>
/// The lines typed at samples against a cell of their own, as a player types them one after the other.
/// </summary>
/// <param name="lines">The samples heard and the lines.</param>
/// <returns>The session in the cell at the end, and what each line answered.</returns>
let private typedAt lines =
    let cell = Cells.make empty
    let replies = lines |> List.map (fun (sample, does) -> typed cell { Sample = sample; Does = does })
    cell.Read(), replies

/// <summary>
/// A whole number of beats at 120 beats a minute as the samples heard when it is reached.
/// </summary>
/// <param name="beat">The beat.</param>
/// <returns>The samples.</returns>
let private heardAt beat = 24000L * int64 beat

let private lead = slot "lead"

[<Fact>]
/// <summary>
/// The first approved line of the desk, typed notes into the bass, at beat five and a half gives the session and the answer that the command built by hand gives.
/// </summary>
let ``typed notes played into the bass give what the play command gives`` () =
    let session, replies =
        typedAt [ 132000L, fun () -> [ A3; E4; C4; A4 ] |> Notes.on Sounds.pluck |> Part.play Band.bass ]

    agree (run [ rat 11 2, Play(bass, figure) ], (session, replies))
    agree ([ Landed [ bass, whole 8 ] ], replies)

[<Fact>]
/// <summary>
/// The second line, typed notes into the lead, lands at the next bar.
/// </summary>
let ``typed notes played into the lead land at the next bar`` () =
    let session, replies =
        typedAt [ heardAt 1, fun () -> [ A3; E4; C4; A4 ] |> Notes.on Sounds.pluck |> Part.play Band.lead ]

    agree (run [ whole 1, Play(lead, figure) ], (session, replies))
    agree ([ Landed [ lead, whole 4 ] ], replies)

[<Fact>]
/// <summary>
/// The third line, two named figures in order, gives the same as the command with that part.
/// </summary>
let ``two named figures in order played into the lead give what the play command gives`` () =
    let one = "a1 c2 e2 g1" |> Notes.read
    let other = "e2 g1 a1 c2" |> Notes.read
    let part = [ one; other ] |> Notes.inOrder |> Notes.on Sounds.pluck

    let session, replies =
        typedAt [ 0L, fun () -> [ one; other ] |> Notes.inOrder |> Notes.on Sounds.pluck |> Part.play Band.lead ]

    agree (run [ whole 0, Play(lead, part) ], (session, replies))

[<Fact>]
/// <summary>
/// The first line of the approved page, a text of notes into the bass, gives what the play command with the same part gives.
/// </summary>
let ``a text of notes played into the bass gives what the play command gives`` () =
    let text = "a1! . c2 e2 . g1 a1^ . e2! . a1 c2 . d2 e2~ g1"
    let part = text |> Notes.on Sounds.bass

    let session, replies = typedAt [ 132000L, fun () -> text |> Notes.on Sounds.bass |> Part.play Band.bass ]

    agree (run [ rat 11 2, Play(bass, part) ], (session, replies))
    agree ([ Landed [ bass, whole 8 ] ], replies)

[<Fact>]
/// <summary>
/// A text of hits played into the hats gives what the play command gives.
/// </summary>
let ``a text of hits played into the hats gives what the play command gives`` () =
    let part = "x x x x" |> Hits.on Sounds.tick

    let session, replies = typedAt [ 0L, fun () -> "x x x x" |> Hits.on Sounds.tick |> Part.play Band.hats ]
    agree (run [ whole 0, Play(hats, part) ], (session, replies))

[<Fact>]
/// <summary>
/// A text with a mistake played into a place that plays something leaves what plays untouched and answers every fault, with its place.
/// </summary>
let ``a faulty text played into a place changes nothing and says every fault`` () =
    let faulty = "a1 zz . q9" |> Notes.on Sounds.pluck
    let faults = faultsOf faulty

    let before, _ = typedAt [ 0L, fun () -> [ A3; E4 ] |> Notes.on Sounds.pluck |> Part.play Band.bass ]

    let cell = Cells.make before
    let reply = typed cell { Sample = heardAt 1; Does = fun () -> "a1 zz . q9" |> Notes.on Sounds.pluck |> Part.play Band.bass }
    agree (Declined [ PartFaulty(bass, faults) ], reply)
    agree (before, cell.Read())
    agree (true, List.length faults >= 2)

[<Fact>]
/// <summary>
/// The mute line gives what the mute command gives: the gate changes at the next beat.
/// </summary>
let ``the hats muted give what the mute command gives`` () =
    let session, replies =
        typedAt
            [ 0L, fun () -> ticks |> Part.play Band.hats
              heardAt 11, fun () -> Band.hats |> Part.mute ]

    agree (run [ whole 0, Play(hats, ticks); whole 11, Mute hats ], (session, replies))
    agree (Muting(hats, Muted, whole 11), List.last replies)

[<Fact>]
/// <summary>
/// Muting twice gives the place back (the provisional ruling that mute toggles).
/// </summary>
let ``the hats muted twice are let through again`` () =
    let _, replies =
        typedAt
            [ 0L, fun () -> ticks |> Part.play Band.hats
              heardAt 1, fun () -> Band.hats |> Part.mute
              heardAt 3, fun () -> Band.hats |> Part.mute ]

    agree (Muting(hats, Open, whole 3), List.last replies)

[<Fact>]
/// <summary>
/// The solo line gives what the solo command gives.
/// </summary>
let ``the kick singled out gives what the solo command gives`` () =
    let session, replies =
        typedAt
            [ 0L, fun () -> ticks |> Part.play Band.kick
              heardAt 2, fun () -> Band.kick |> Part.solo ]

    agree (run [ whole 0, Play(kick, ticks); whole 2, Solo kick ], (session, replies))
    agree (Spotting(kick, InSpot, whole 2), List.last replies)

[<Fact>]
/// <summary>
/// The level line gives what the level command gives, with a level in decibels.
/// </summary>
let ``the bass at minus three decibels gives what the level command gives`` () =
    let session, replies =
        typedAt
            [ 0L, fun () -> figure |> Part.play Band.bass
              heardAt 2, fun () -> Band.bass |> Part.level -3.0<dB> ]

    agree (run [ whole 0, Play(bass, figure); whole 2, Level(bass, -3.0<dB>) ], (session, replies))
    agree (Levelling(bass, -3.0<dB>, whole 2), List.last replies)

[<Fact>]
/// <summary>
/// A level that is not a number is declined and changes nothing.
/// </summary>
let ``a level that is not a number is declined`` () =
    let session, replies =
        typedAt
            [ 0L, fun () -> figure |> Part.play Band.bass
              heardAt 2, fun () -> Band.bass |> Part.level (nan * 1.0<dB>) ]

    match List.last replies with
    | Declined [ LevelNotUsable gain ] -> agree (true, System.Double.IsNaN gain)
    | other -> failwith $"expected a refusal of the level, got {other}"

    agree (fst (run [ whole 0, Play(bass, figure) ]), session)

[<Fact>]
/// <summary>
/// The stop line gives what the stop command gives: the place is silent from the next bar.
/// </summary>
let ``the kick stopped gives what the stop command gives`` () =
    let session, replies =
        typedAt
            [ 0L, fun () -> ticks |> Part.play Band.kick
              heardAt 5, fun () -> Band.kick |> Part.stop ]

    agree (run [ whole 0, Play(kick, ticks); whole 5, Stop kick ], (session, replies))
    agree (Landed [ kick, whole 8 ], List.last replies)

[<Fact>]
/// <summary>
/// A desk verb on a place that plays nothing is declined and the session is the one it was.
/// </summary>
let ``stopping a place that plays nothing is declined and changes nothing`` () =
    let session, replies = typedAt [ 0L, fun () -> Band.kick |> Part.stop ]
    agree ([ Declined [ NothingPlaying kick ] ], replies)
    agree (empty, session)

[<Fact>]
/// <summary>
/// The band has six places, each named as the approved lines name it, and no two are the same place.
/// </summary>
let ``the band has six distinct places named as the lines name them`` () =
    let named = [ "bass"; "lead"; "pad"; "kick"; "hats"; "clap" ] |> List.map slot
    agree (named, [ Band.bass; Band.lead; Band.pad; Band.kick; Band.hats; Band.clap ])
    agree (6, named |> List.distinct |> List.length)

[<Fact>]
/// <summary>
/// A part and its place made into a pair for a switch.
/// </summary>
let ``a part made into a place is the place and the part`` () =
    agree ((bass, figure), figure |> Part.into Band.bass)

[<Fact>]
/// <summary>
/// The verbs that take a home give the same answer as the user's verbs that read the installed one.
/// </summary>
let ``the verbs on a home answer what the user's verbs answer`` () =
    let own = Cells.make empty
    let reply = Verbs.play (homeAt own 132000L) bass figure
    let installed = Cells.make empty
    let again = typed installed { Sample = 132000L; Does = fun () -> figure |> Part.play Band.bass }
    agree (reply, again)
    agree (own.Read(), installed.Read())

[<Fact>]
/// <summary>
/// A part played when the sound is on a bar line with nothing handed lands on that bar.
/// </summary>
let ``a part played on a bar line lands on it`` () =
    let _, replies = typedAt [ heardAt 4, fun () -> figure |> Part.play Band.bass ]
    agree ([ Landed [ bass, whole 4 ] ], replies)

[<Fact>]
/// <summary>
/// Lines typed against the cell and stepped over thirty-two bars hand on exactly what the same commands hand on in the pure half's simulated session.
/// </summary>
let ``desk lines stepped over thirty-two bars hand on what the simulation hands on`` () =
    let cell = Cells.make empty

    let lines =
        [ { Sample = 132000L; Does = fun () -> [ A3; E4; C4; A4 ] |> Notes.on Sounds.pluck |> Part.play Band.bass }
          { Sample = heardAt 20; Does = fun () -> Band.bass |> Part.level -6.0<dB> } ]

    let played = stepped policy cell lines (heardEvery 512L (at120 128))

    let simulated =
        empty
        |> Simulation.start [ { At = rat 11 2; Does = Play(bass, figure) }; { At = whole 20; Does = Level(bass, -6.0<dB>) } ]
        |> Simulation.run policy accepting (heardEvery 512L (at120 128))

    agree (List.rev simulated.Received, played.Received)
    agree (simulated.Session, cell.Read())
    agree (33, List.length played.Received)
