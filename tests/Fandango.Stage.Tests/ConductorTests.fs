module Fandango.Stage.Tests.ConductorTests

open Xunit
open Fandango.Stage

/// <summary>
/// A track of empty bars of 100000 samples.
/// </summary>
/// <param name="pace">The tempo, by which the tests tell tracks apart.</param>
/// <param name="bars">How many bars.</param>
/// <returns>The track.</returns>
let private track pace bars =
    { Hertz = 48000
      Pace = pace
      Bars = bars
      Starts = Array.init (bars + 1) (fun bar -> int64 bar * 100000L)
      Passages = Map.empty
      Strikes = []
      Travels = Map.empty }

let private old = track 1.0 4

let private change = track 2.0 4

let private late = { Track = old; Begins = 2400L; Next = 2 }

/// <summary>
/// Every bar ready, whatever the track.
/// </summary>
/// <param name="_track">The track.</param>
/// <param name="_bar">The bar.</param>
/// <returns>Ready.</returns>
let private ready _track _bar = Fit

/// <summary>
/// Every bar of the old track ready, and every bar of the change as told.
/// </summary>
/// <param name="state">How ready the change is.</param>
/// <param name="asked">The track.</param>
/// <param name="_bar">The bar.</param>
/// <returns>How ready the bar is.</returns>
let private changing state asked _bar =
    match asked.Pace = change.Pace with
    | true -> state
    | false -> Fit

/// <summary>
/// A song starts on its first two bars, without waiting for the third.
/// </summary>
[<Fact>]
let ``a song starts once its first two bars are ready`` () =
    let readiness known _track bar = if bar < known then Fit else Preparing
    let opening = Quiet |> Conductor.given old
    Assert.Equal((opening, None), opening |> Conductor.next 0L (readiness 1))
    Assert.Equal((Running(late, None), Some(Start(late, [ 0; 1 ]))), opening |> Conductor.next 0L (readiness 2))
    Assert.Equal<int list>([ 0 ], Conductor.first (track 1.0 1))

/// <summary>
/// The bars that are not ready are worked on in the order they sound in, to the end of the song. A change goes before the song that sounds.
/// </summary>
[<Fact>]
let ``the bar that sounds next is prepared before those after it`` () =
    let song = track 1.0 40
    let from bar = Running({ late with Track = song; Next = bar }, None)
    let except known _track bar = if List.contains bar known then Fit else Preparing
    let bars readiness show = show |> Conductor.urgent readiness |> Seq.map snd |> List.ofSeq
    Assert.Equal<int list>([ 0..39 ], Quiet |> Conductor.given song |> bars (except []))
    Assert.Equal<int list>([ 6..39 ], from 6 |> bars (except []))
    Assert.Equal<int list>(6 :: [ 8..39 ], from 6 |> bars (except [ 7 ]))
    Assert.Equal<int list>([ 39 ], from 6 |> bars (except [ 6..38 ]))
    Assert.Empty(from 6 |> bars ready)
    Assert.Empty(Quiet |> bars (except []))
    let changed = Running({ late with Track = song; Next = 6 }, Some change) |> Conductor.urgent (except (1 :: 3 :: [ 8..39 ]))
    Assert.Equal<(float * int) list>([ change.Pace, 0; change.Pace, 2; song.Pace, 6; song.Pace, 7 ], changed |> Seq.map (fun (track, bar) -> track.Pace, bar) |> List.ofSeq)

/// <summary>
/// The third bar starts at sample 202400, and half a second before it is 178400.
/// </summary>
[<Fact>]
let ``a bar is sent half a second before it sounds`` () =
    let show = Running(late, None)
    Assert.Equal((show, None), show |> Conductor.next 178399L ready)
    Assert.Equal((Running({ late with Next = 3 }, None), Some(Send(late, 2))), show |> Conductor.next 178400L ready)

/// <summary>
/// The change goes on from the bar the old song had reached.
/// </summary>
[<Fact>]
let ``a change lands on the next bar line`` () =
    let show = Running(late, None) |> Conductor.given change
    let landed = { Track = change; Begins = 2400L; Next = 2 }
    Assert.Equal((show, None), show |> Conductor.next 178399L ready)
    Assert.Equal((Running({ landed with Next = 3 }, None), Some(Land(landed, 2))), show |> Conductor.next 178400L ready)

/// <summary>
/// What was sounding goes on, and the change waits for the bar line after.
/// </summary>
[<Fact>]
let ``a change that is not ready waits while the music goes on`` () =
    let after = Running({ late with Next = 3 }, Some change)
    Assert.Equal((after, Some(Send(late, 2))), Running(late, Some change) |> Conductor.next 178400L (changing Preparing))
    let landed = { Track = change; Begins = 2400L; Next = 3 }
    Assert.Equal((Running({ landed with Next = 4 }, None), Some(Land(landed, 3))), after |> Conductor.next 278400L ready)

/// <summary>
/// A change whose bar was refused is told and forgotten.
/// </summary>
[<Fact>]
let ``a change that is refused does not stop the music`` () =
    Assert.Equal((Running(late, None), Some(Refuse(change, [ 2 ]))), Running(late, Some change) |> Conductor.next 178400L (changing Unfit))
    Assert.Equal((Quiet, Some(Refuse(change, [ 0; 1 ]))), Opening change |> Conductor.next 0L (changing Unfit))

/// <summary>
/// There is no third bar in a change of two, so it starts from its first, on the same bar line.
/// </summary>
[<Fact>]
let ``a change that has ended by then starts from its first bar`` () =
    let short = track 2.0 2
    let landed = { Track = short; Begins = 202400L; Next = 0 }
    Assert.Equal((Running({ landed with Next = 1 }, None), Some(Land(landed, 0))), Running(late, Some short) |> Conductor.next 178400L ready)

/// <summary>
/// At sample 210000 the third bar is 7600 samples late, and a tenth of a second is left to send it.
/// </summary>
[<Fact>]
let ``the music waits for a bar that is late`` () =
    let moved = { late with Begins = 2400L + 12400L }
    Assert.Equal((Running({ moved with Next = 3 }, None), Some(Send(moved, 2))), Running(late, None) |> Conductor.next 210000L ready)

/// <summary>
/// After the last bar nothing is sent, and the song is over unless a change is waiting.
/// </summary>
[<Fact>]
let ``a song ends after its last bar`` () =
    let done' = Running({ late with Next = 4 }, None)
    Assert.Equal((done', None), done' |> Conductor.next 900000L ready)
    Assert.Equal((true, false), (Conductor.spent done', Conductor.spent (Running(late, None))))
    Assert.Equal((Quiet, Opening change), (Conductor.over done', Conductor.over (Running(late, Some change))))
