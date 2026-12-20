module Fandango.Playing.Tests.LiveVerbTests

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

let private eights = Sounds.tick |> Hits.evenly 8<hit> 8<step>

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
/// The samples heard when a whole beat is reached at 120 beats a minute.
/// </summary>
/// <param name="beat">The beat.</param>
/// <returns>The samples.</returns>
let private heardAt beat = 24000L * int64 beat

/// <summary>
/// Whether a line of section 5 typed at beat 6 over a part playing from 0 gives the session and the answer of the change command built by hand.
/// </summary>
/// <param name="place">The place.</param>
/// <param name="how">The change, as the command is built by hand.</param>
/// <param name="line">The line as typed.</param>
let private agreesWithChange place how line =
    let session, replies =
        typedAt
            [ 0L, fun () -> eights |> Part.play place
              heardAt 6, line ]

    agree (run [ whole 0, Play(place, eights); whole 6, Change(place, how) ], (session, replies))
    agree (Landed [ place, whole 8 ], List.last replies)

[<Fact>]
/// <summary>
/// Hats swung, the first line of section 5, gives what the change command with the swing gives.
/// </summary>
let ``the hats swung give what the change command gives`` () =
    agreesWithChange hats (Part.swing 58<pct>) (fun () -> Band.hats |> Live.change (Part.swing 58<pct>))

[<Fact>]
/// <summary>
/// Hats with ghosts, the second line of section 5.
/// </summary>
let ``the hats with ghosts give what the change command gives`` () =
    agreesWithChange hats (Part.ghosts 25<pct>) (fun () -> Band.hats |> Live.change (Part.ghosts 25<pct>))

[<Fact>]
/// <summary>
/// The clap with a chance at the seventh step, the third line of section 5.
/// </summary>
let ``the clap with a chance gives what the change command gives`` () =
    agreesWithChange clap (Part.chanceAt 7<step> 40<pct>) (fun () -> Band.clap |> Live.change (Part.chanceAt 7<step> 40<pct>))

[<Fact>]
/// <summary>
/// The lead mutated, the fourth line of section 5.
/// </summary>
let ``the lead mutated gives what the change command gives`` () =
    agreesWithChange lead (Part.mutate 10<pct>) (fun () -> Band.lead |> Live.change (Part.mutate 10<pct>))

[<Fact>]
/// <summary>
/// The hats humanised, the fifth line of section 5.
/// </summary>
let ``the hats humanised give what the change command gives`` () =
    agreesWithChange hats (Part.humanise 8<ms> 12<pct>) (fun () -> Band.hats |> Live.change (Part.humanise 8<ms> 12<pct>))

[<Fact>]
/// <summary>
/// The hats turned a step, the seventh line of section 5.
/// </summary>
let ``the hats turned give what the change command gives`` () =
    agreesWithChange hats (Part.turn 1<step>) (fun () -> Band.hats |> Live.change (Part.turn 1<step>))

[<Fact>]
/// <summary>
/// A fill played once gives what the once command gives, and the part returns a bar after it lands.
/// </summary>
let ``a fill played once gives what the once command gives`` () =
    let session, replies =
        typedAt
            [ 0L, fun () -> eights |> Part.play Band.clap
              heardAt 6, fun () -> Band.clap |> Live.once (Part.turn 2<step>) ]

    agree (run [ whole 0, Play(clap, eights); whole 6, Once(clap, Part.turn 2<step>) ], (session, replies))
    agree (Landed [ clap, whole 8 ], List.last replies)

[<Fact>]
/// <summary>
/// An undo gives what the undo command gives: the part before the last change comes back.
/// </summary>
let ``an undo gives what the undo command gives`` () =
    let session, replies =
        typedAt
            [ 0L, fun () -> eights |> Part.play Band.bass
              heardAt 6, fun () -> Band.bass |> Live.change (Part.turn 1<step>)
              heardAt 10, fun () -> Band.bass |> Live.undo ]

    agree (run [ whole 0, Play(bass, eights); whole 6, Change(bass, Part.turn 1<step>); whole 10, Undo bass ], (session, replies))
    agree (Landed [ bass, whole 12 ], List.last replies)

[<Fact>]
/// <summary>
/// An undo of a place that was never given anything is declined and changes nothing.
/// </summary>
let ``an undo with nothing to undo is declined`` () =
    let session, replies = typedAt [ 0L, fun () -> Band.bass |> Live.undo ]
    agree ([ Declined [ NothingToUndo bass ] ], replies)
    agree (empty, session)

[<Fact>]
/// <summary>
/// A change to a place that plays nothing is declined and changes nothing.
/// </summary>
let ``a change of a place that plays nothing is declined`` () =
    let session, replies = typedAt [ 0L, fun () -> Band.hats |> Live.change (Part.swing 58<pct>) ]
    agree ([ Declined [ NothingPlaying hats ] ], replies)
    agree (empty, session)

[<Fact>]
/// <summary>
/// A change that makes a faulty part is declined with the part's faults, and the place keeps playing what it played.
/// </summary>
let ``a change that makes a faulty part is declined and the music is untouched`` () =
    let before, _ = typedAt [ 0L, fun () -> eights |> Part.play Band.hats ]
    let cell = Cells.make before
    let reply = typed cell { Sample = heardAt 1; Does = fun () -> Band.hats |> Live.change (Part.swing 200<pct>) }
    let faults = faultsOf (eights |> Part.swing 200<pct>)
    agree (Declined [ PartFaulty(hats, faults) ], reply)
    agree (before, cell.Read())

[<Fact>]
/// <summary>
/// The tempo line gives what the retempo command gives.
/// </summary>
let ``the tempo line gives what the retempo command gives`` () =
    let session, replies = typedAt [ heardAt 1, fun () -> 132.0<bpm> |> Live.tempo ]
    agree (run [ whole 1, Retempo 132.0 ], (session, replies))

[<Fact>]
/// <summary>
/// A tempo that is not usable is declined and changes nothing.
/// </summary>
let ``a tempo of nought is declined`` () =
    let session, replies = typedAt [ 0L, fun () -> 0.0<bpm> |> Live.tempo ]
    agree ([ Declined [ PaceNotUsable 0.0 ] ], replies)
    agree (empty, session)

[<Fact>]
/// <summary>
/// The switch of section 5, three parts made into three places, gives what the switch command gives, all landing on one bar.
/// </summary>
let ``three parts switched together land on one bar`` () =
    let session, replies =
        typedAt
            [ heardAt 5,
              fun () ->
                  let drop = [ figure |> Part.into Band.bass; ticks |> Part.into Band.kick; eights |> Part.into Band.hats ]
                  drop |> Live.switch ]

    agree (run [ whole 5, Switch [ bass, figure; kick, ticks; hats, eights ] ], (session, replies))
    agree ([ Landed [ bass, whole 8; kick, whole 8; hats, whole 8 ] ], replies)

[<Fact>]
/// <summary>
/// A switch with a faulty part is declined whole: not even the good parts land.
/// </summary>
let ``a switch with a faulty part lands none of its parts`` () =
    let faulty = "a1 zz" |> Notes.on Sounds.pluck

    let session, replies =
        typedAt [ 0L, fun () -> [ figure |> Part.into Band.bass; faulty |> Part.into Band.lead ] |> Live.switch ]

    agree (empty, session)

    match replies with
    | [ Declined [ PartFaulty(place, _) ] ] -> agree (lead, place)
    | other -> failwith $"expected one refusal naming the lead, got {other}"

[<Fact>]
/// <summary>
/// A change is a function of a place to an answer, so it maps over several places and gives one answer for each, in order.
/// </summary>
let ``a change mapped over places answers once for each place`` () =
    let session, _ = typedAt [ 0L, fun () -> eights |> Part.play Band.hats ]
    let cell = Cells.make session
    Home.install (homeAt cell (heardAt 1))
    let replies = [ Band.hats; Band.kick ] |> List.map (Live.change (Part.swing 58<pct>))
    agree ([ Landed [ hats, whole 4 ]; Declined [ NothingPlaying kick ] ], replies)

[<Fact>]
/// <summary>
/// A part played, changed and turned back at the places and beats of the pure half's oracle, typed as lines and stepped over thirty-two bars, renders to the bits of the hand piece written against Fonia.
/// </summary>
let ``the played and changed lines render to the bits of the hand piece`` () =
    let cell = Cells.make empty

    let lines =
        [ { Sample = 132000L; Does = fun () -> [ A3; E4; C4; A4 ] |> Notes.on Sounds.pluck |> Part.play Band.bass }
          { Sample = 516000L; Does = fun () -> Band.bass |> Live.change (Part.turn 1<step>) } ]

    let played = stepped policy cell lines (heardEvery 512L (at120 128))
    let simulated = { Session = cell.Read(); Received = List.rev played.Received; Notices = []; Waiting = [] }
    agree (Ok(), Fandango.Oracle.Oracle.sameSamples (rendered handPiece) (rendered (receivedPhrase 64 simulated)) |> Result.mapError string)
    agree ([ Landed [ bass, whole 8 ]; Landed [ bass, whole 24 ] ], played.Replies)

[<Fact>]
/// <summary>
/// Play, change, tempo and undo typed as lines, stepped over thirty-two bars, hand on exactly what the pure half's simulation hands on for the same commands.
/// </summary>
let ``change tempo and undo lines stepped hand on what the simulation hands on`` () =
    let cell = Cells.make empty

    let lines =
        [ { Sample = 132000L; Does = fun () -> figure |> Part.play Band.bass }
          { Sample = heardAt 21; Does = fun () -> Band.bass |> Live.change (Part.turn 1<step>) }
          { Sample = heardAt 37; Does = fun () -> 132.0<bpm> |> Live.tempo }
          { Sample = heardAt 40; Does = fun () -> Band.bass |> Live.undo } ]

    let played = stepped policy cell lines (heardEvery 512L (at120 128))
    let gesture beat command = { At = whole beat; Does = command }

    let simulated =
        empty
        |> Simulation.start
            [ { At = rat 11 2; Does = Play(bass, figure) }
              gesture 21 (Change(bass, Part.turn 1<step>))
              gesture 37 (Retempo 132.0)
              gesture 40 (Undo bass) ]
        |> Simulation.run policy accepting (heardEvery 512L (at120 128))

    agree (List.rev simulated.Received, played.Received)
    agree (simulated.Session, cell.Read())
