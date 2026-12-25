module Fandango.Written.Tests.TrackerTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Tracker
open Fandango.Written.Tests.Fixtures

let private ba = bass |> Tracker.voice

let private le = pluck |> Tracker.voice

let private ar3 = arp 3<semi>

/// <summary>
/// The strikes of the first beats of a page with the beat each starts at and the beats it lasts.
/// </summary>
/// <param name="beats">The beats asked for.</param>
/// <param name="part">The part.</param>
/// <returns>The strikes in the order of the pattern.</returns>
let private strikes beats part =
    eventsOf 0 beats part
    |> List.map (fun event ->
        let (Fandango.Kernel.Span.Bounds(start, stop)) = event.Whole
        event.Value, start, Rational.subtract stop start)

/// <summary>
/// A page is a part with exactly these strikes in its first beats, in any order.
/// </summary>
/// <param name="beats">The beats asked for.</param>
/// <param name="expected">The strikes, each with its start and its length.</param>
/// <param name="part">The part.</param>
let private sounds beats expected part =
    agree (set (expected |> List.map string), set (strikes beats part |> List.map string))
    agree (List.length expected, List.length (strikes beats part))

/// <summary>
/// A page of two channels whose second says nothing.
/// </summary>
/// <param name="cells">The cells of the first channel.</param>
/// <returns>The part, at two rows to a beat.</returns>
let private alone cells =
    cells |> List.map (fun cell -> cell, (___, __, ___, ___)) |> Tracker.rows 2<row/beat>

/// <summary>
/// A note lasts to the next of its channel, a release or the end, and the page repeats.
/// </summary>
[<Fact>]
let ``a note sounds until the next of its channel and the page repeats`` () =
    let page =
        [ (a_2, ba, ___, ___), (e_4, le, ___, ___)
          (___, __, ___, ___), (___, __, ___, ___)
          (g_1, __, ___, ___), (off, __, ___, ___)
          (___, __, ___, ___), (___, __, ___, ___) ]
        |> Tracker.rows 2<row/beat>

    page
    |> sounds
        4
        [ Strike.Sounded(bass, A2), whole 0, whole 1
          Strike.Sounded(bass, G1), whole 1, whole 1
          Strike.Sounded(pluck, E4), whole 0, whole 1
          Strike.Sounded(bass, A2), whole 2, whole 1
          Strike.Sounded(bass, G1), whole 3, whole 1
          Strike.Sounded(pluck, E4), whole 2, whole 1 ]

/// <summary>
/// A page may begin in silence, and a last note is as long as what is left of the page.
/// </summary>
[<Fact>]
let ``silent rows before the first note stay silent and the last note ends with the page`` () =
    [ (___, __, ___, ___); (___, __, ___, ___); (___, __, ___, ___); (a_2, ba, ___, ___) ]
    |> alone
    |> sounds 2 [ Strike.Sounded(bass, A2), rat 3 2, rat 1 2 ]

/// <summary>
/// A page of nothing lasts and is silent.
/// </summary>
[<Fact>]
let ``an empty page is a silent part`` () =
    [ (___, __, ___, ___) ] |> alone |> sounds 4 []

/// <summary>
/// A hit has no pitch and no length of its own.
/// </summary>
[<Fact>]
let ``a hit is struck and left to ring`` () =
    [ (hit, le, ___, ___); (___, __, ___, ___); (hit, __, ___, ___); (___, __, ___, ___) ]
    |> alone
    |> sounds 2 [ Strike.Struck(pluck, Normal), whole 0, rat 1 2; Strike.Struck(pluck, Normal), whole 1, rat 1 2 ]

/// <summary>
/// The volume of a tracker: sixty-four is the instrument's own, it stays until another instrument or volume is named.
/// </summary>
[<Fact>]
let ``a volume stays in force until an instrument is named again`` () =
    let half = pluck |> Synth.level 0.5

    [ (a_2, le, v32, ___); (c_3, __, ___, ___); (e_3, le, ___, ___); (g_3, __, v64, ___) ]
    |> alone
    |> sounds
        2
        [ Strike.Sounded(half, A2), whole 0, rat 1 2
          Strike.Sounded(half, C3), rat 1 2, rat 1 2
          Strike.Sounded(pluck, E3), whole 1, rat 1 2
          Strike.Sounded(pluck, G3), rat 3 2, rat 1 2 ]

/// <summary>
/// The names of the page are Fonia's notes, checked at the two ends, on every spelling and at the volumes' ends.
/// </summary>
[<Fact>]
let ``the names of three characters are Fonia's notes`` () =
    let expected = [ c_0, C0; cs3, Cs3; db3, Db3; bb1, Bb1; b_8, B8; g_9, G9; a_4, A4; fs5, Fs5 ]
    expected |> List.iter (fun (name, note) -> agree (Some(NoteColumn.Play note), name))

/// <summary>
/// Every mistake is found in one reading.
/// </summary>
[<Fact>]
let ``every fault of a page is given with its row and channel`` () =
    [ (a_2, __, ___, ___), (___, __, v20, ___)
      (___, __, ___, ar3), (g_9, le, ___, ar3) ]
    |> Tracker.rows 0<row/beat>
    |> fun part ->
        agree (
            [ RowsBelowOne("Tracker.rows", 0)
              InstrumentMissing(1, 1)
              EffectWithoutNote(2, 1)
              VolumeWithoutNote(1, 2)
              ArpOutOfRange(2, 2, 3) ],
            faultsOf part
        )

/// <summary>
/// A slide needs a note that sounds and a note to go to, strikes nothing and so has no volume, and a waver has a depth it can have.
/// </summary>
[<Fact>]
let ``a slide or a waver that cannot be played is a fault in its place`` () =
    [ (c_3, le, ___, por)
      (a_2, __, ___, ___)
      (___, __, ___, por)
      (c_3, __, v32, por)
      (___, __, ___, vib 0.0<cent>)
      (hit, __, ___, ___)
      (c_3, __, ___, por)
      (hit, __, ___, por) ]
    |> alone
    |> fun part ->
        agree (
            [ EffectWithoutNote(1, 1)
              SlideWithoutTarget(3, 1)
              VolumeWithoutNote(4, 1)
              VibratoNotUsable(5, 1, 0.0)
              EffectWithoutNote(7, 1)
              SlideWithoutTarget(8, 1) ],
            faultsOf part
        )

/// <summary>
/// A page without a row has no length to repeat.
/// </summary>
[<Fact>]
let ``a page without rows is refused`` () =
    agree ([ PageEmpty "Tracker.rows" ], [] |> alone |> faultsOf)

/// <summary>
/// What is printed is what a player types over.
/// </summary>
[<Fact>]
let ``the empty page is printed as the rows of a list`` () =
    agree ("[ (___, __, ___, ___), (___, __, ___, ___)\n  (___, __, ___, ___), (___, __, ___, ___) ]", Tracker.blank 2<row> 2)

/// <summary>
/// The sizes a page cannot have are brought to the nearest it can.
/// </summary>
[<Fact>]
let ``an empty page always has a row and two to eight channels`` () =
    agree (Tracker.blank 1<row> 2, Tracker.blank 0<row> 1)
    agree (Tracker.blank 1<row> 8, Tracker.blank 1<row> 9)

let private three =
    [ (a_2, ba, ___, ___), (e_4, le, ___, ar3), (hit, ba, ___, ___)
      (___, __, ___, ___), (___, __, ___, ___), (___, __, ___, ___)
      (g_1, __, v32, ___), (off, __, ___, ___), (___, __, ___, ___)
      (___, __, ___, ___), (g_4, __, ___, ___), (hit, __, ___, ___) ]

let private second = three |> List.map (fun (_, cell, _) -> cell)

/// <summary>
/// What sounds and when, with what moves it, in the first beats of a part.
/// </summary>
/// <param name="part">The part.</param>
/// <returns>The strikes, their stretches and their steerings.</returns>
let private heard part =
    eventsOf 0 12 part |> List.map (fun event -> event.Value, event.Whole, event.Steerings)

/// <summary>
/// A channel taken from a page is the page written with that channel alone, effects and repeats included.
/// </summary>
[<Fact>]
let ``a channel of a page is that channel written alone`` () =
    let taken = three |> Tracker.rows 2<row/beat> |> Tracker.channel 2<ch>
    Assert.NotEmpty(heard taken)
    agree (second |> alone |> heard, heard taken)
    agree (three |> List.map (fun (cell, _, _) -> cell) |> alone |> heard, three |> Tracker.rows 2<row/beat> |> Tracker.channel 1<ch> |> heard)

/// <summary>
/// What was done to the page is done to the channel, and the channel takes the verbs of any part.
/// </summary>
[<Fact>]
let ``a channel keeps what was done to its page and is moved like any part`` () =
    let page = three |> List.append three |> Tracker.rows 2<row/beat>
    let channel = second |> List.append second |> alone
    let changes = [ Part.turn 1<step>; Part.shift 0.5<beat>; Part.slip 1<step> 1<bar>; Part.order [ 1<bar>; 1<bar> ]; Part.steer Port.cutoff (Flow.hold 800.0<Hz>); Part.from 3<bar> ]

    changes
    |> List.iter (fun change ->
        Assert.NotEmpty(channel |> change |> heard)
        agree (channel |> change |> heard, page |> change |> Tracker.channel 2<ch> |> heard)
        agree (channel |> change |> heard, page |> Tracker.channel 2<ch> |> change |> heard))

/// <summary>
/// A channel that says nothing is silent for as long as the page.
/// </summary>
[<Fact>]
let ``a channel without a note is silent`` () =
    agree ([], second |> alone |> Tracker.channel 2<ch> |> heard)

/// <summary>
/// The channels are counted from one, up to those the page has, and a melody has none.
/// </summary>
[<Fact>]
let ``a channel that is not in the page is a fault`` () =
    let page = three |> Tracker.rows 2<row/beat>
    agree ([ ChannelNotInPage 0 ], page |> Tracker.channel 0<ch> |> faultsOf)
    agree ([ ChannelNotInPage 4 ], page |> Tracker.channel 4<ch> |> faultsOf)
    agree ([ ChannelNotInPage 1 ], [ A2; C3 ] |> Notes.on bass |> Tracker.channel 1<ch> |> faultsOf)
    agree ([ PageEmpty "Tracker.rows" ], [] |> alone |> Tracker.channel 1<ch> |> faultsOf)
