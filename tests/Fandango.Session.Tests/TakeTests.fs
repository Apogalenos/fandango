module Fandango.Session.Tests.TakeTests

open Xunit
open FsCheck
open FsCheck.FSharp
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts
open Fandango.Session.Tests.Generated

let private turnOne = Part.turn 1<step>

let private pace132 = Pace.make 132.0 |> good

let private script =
    [ rat 11 2, Play(bass, figure)
      whole 6, Mute hats
      whole 6, Level(bass, -3.0<dB>)
      whole 7, Change(bass, turnOne)
      rat 13 2, Undo bass
      rat 13 2, Retempo 132.0
      whole 7, Stop kick ]

/// <summary>
/// A moment, built by hand.
/// </summary>
/// <param name="given">The beat it was given at.</param>
/// <param name="lands">The beat it lands at.</param>
/// <param name="decision">What it decided.</param>
/// <returns>The moment.</returns>
let private moment given lands decision = { Given = given; Lands = lands; Applied = decision }

[<Fact>]
/// <summary>
/// The script of the live changes gives these moments, worked by hand, in the order given; the stop of a place that plays nothing is not among them.
/// </summary>
let ``a script is recorded as these moments by hand`` () =
    let session, _ = run script

    agree
        ([ moment (rat 11 2) (whole 8) (Played(bass, figure))
           moment (whole 6) (whole 6) (Gated hats)
           moment (whole 6) (whole 6) (Levelled(bass, -3.0<dB>))
           moment (whole 7) (whole 8) (Changed(bass, turnOne figure))
           moment (rat 13 2) (whole 8) (Reverted bass)
           moment (rat 13 2) (whole 8) (Retimed pace132) ],
         Take.inOrder session.Take)

[<Fact>]
/// <summary>
/// The take holds the newest first, so that recording is a cons.
/// </summary>
let ``the take holds the newest moment first`` () =
    let session, _ = run script
    agree (Reverted bass |> Some, session.Take.Moments |> List.tryItem 1 |> Option.map _.Applied)
    agree (Some(Retimed pace132), session.Take.Moments |> List.tryHead |> Option.map _.Applied)

[<Fact>]
/// <summary>
/// A refused command is not recorded: the session after it has the same take.
/// </summary>
let ``a refused command is not in the take`` () =
    let session, _ = run script
    let after, reply = session |> given (whole 9) (Stop kick)
    agree (Declined [ NothingPlaying kick ], reply)
    agree (session.Take, after.Take)

[<Fact>]
/// <summary>
/// The first part put into a place landed at beat 8, whatever came after, and a place nothing was put into has no beat.
/// </summary>
let ``a place entered at beat eight says so`` () =
    let session, _ = run script
    agree (Some(whole 8), session.Take |> Take.entered bass)
    agree (None, session.Take |> Take.entered kick)
    agree (None, session.Take |> Take.entered hats)

[<Fact>]
/// <summary>
/// A place entered by a switch is entered at the switch's landing.
/// </summary>
let ``a place entered by a switch is entered at its landing`` () =
    let session, _ = run [ rat 11 2, Switch [ kick, ticks; hats, shifted ] ]
    agree (Some(whole 8), session.Take |> Take.entered kick)
    agree (Some(whole 8), session.Take |> Take.entered hats)

[<Fact>]
/// <summary>
/// The levels given to a place are read from the take with the beats they landed at.
/// </summary>
let ``the levels of a place are read from the take`` () =
    let session, _ = run [ whole 0, Level(bass, -3.0<dB>); rat 9 2, Level(kick, -6.0<dB>); whole 7, Level(bass, 0.0<dB>) ]
    agree ([ whole 0, -3.0<dB>; whole 7, 0.0<dB> ], session.Take |> Take.levels bass)
    agree ([ whole 5, -6.0<dB> ], session.Take |> Take.levels kick)
    agree ([], session.Take |> Take.levels hats)

[<Fact>]
/// <summary>
/// The paces given are read from the take with the beats they landed at, the first pace not among them.
/// </summary>
let ``the tempos are read from the take`` () =
    let session, _ = run [ whole 1, Retempo 100.0; whole 9, Retempo 140.0 ]
    agree ([ whole 4, Pace.make 100.0 |> good; whole 12, Pace.make 140.0 |> good ], Take.tempos session.Take)

[<Fact>]
/// <summary>
/// The empty take replays to the empty session.
/// </summary>
let ``the empty take replays to the empty session`` () = agree (empty, Take.replay seed empty.Take)

[<Fact>]
/// <summary>
/// One moment replays to the session that one command made.
/// </summary>
let ``one moment replays to the session it made`` () =
    let session, _ = run [ whole 1, Play(bass, figure) ]
    agree (session, Take.replay seed session.Take)

[<Fact>]
/// <summary>
/// A switch, an undo and a tempo replay to the session they made.
/// </summary>
let ``a switch an undo and a tempo replay to the session they made`` () =
    let session, _ =
        run [ whole 0, Switch [ bass, figure; kick, ticks ]; whole 5, Change(bass, turnOne); whole 6, Undo bass; whole 6, Retempo 90.0; whole 7, Once(kick, turnOne) ]

    agree (session, Take.replay seed session.Take)

[<Fact>]
/// <summary>
/// A replay lands every moment where it landed and never decides again: a moment built by hand with an odd landing is landed there.
/// </summary>
let ``a replay lands each moment where the take says`` () =
    let take = { Moments = [ moment (whole 0) (whole 3) (Played(bass, figure)) ] }
    agree ([ { From = whole 3; Holds = Plays figure } ], (held bass (Take.replay seed take)).Plans)

[<Fact>]
/// <summary>
/// A take records what was decided and not how far the session had read ahead: the replay of a session that had handed beats has the position handed at nought.
/// </summary>
let ``a replay does not carry the position handed`` () =
    let session, _ = run script
    agree ({ session with Handed = whole 0 }, Take.replay seed ({ session with Handed = whole 8 }).Take)

[<Fact>]
/// <summary>
/// The replay has the seed it is given: two seeds give two sessions with the same placements.
/// </summary>
let ``the replay is of the seed given`` () =
    let session, _ = run script
    agree (Seed 7UL, (Take.replay (Seed 7UL) session.Take).Seed)

[<Fact>]
/// <summary>
/// For any generated script, the replay of the take equals the session that was run, whatever was refused on the way.
/// </summary>
let ``for any script the replay of the take equals the session that was run`` () =
    Check.One(
        Config.QuickThrowOnFailure.WithMaxTest(150),
        Prop.forAll arbitraryScripts (fun steps ->
            let session = runFrom (scriptOf steps) empty |> fst
            Take.replay seed session.Take = session)
    )
