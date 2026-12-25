module Fandango.Written.Tests.MannerTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Pieces
open Fandango.Written.Tests.Fixtures

let private four = "c4 e4 g4 c5" |> Notes.on pluck

/// <summary>
/// The strength each onset of a part is played at.
/// </summary>
/// <param name="start">The first beat.</param>
/// <param name="stop">The beat the window ends at.</param>
/// <param name="part">The part.</param>
/// <returns>The beat and the strength in per cent, nought when none is written.</returns>
let private strengthsOf start stop part =
    eventsOf start stop part
    |> List.map (fun event ->
        let (Span.Bounds(at, _)) = event.Whole
        at, Manners.strength event |> Option.map (fun share -> int (round (share * 100.0))) |> Option.defaultValue 0)

/// <summary>
/// The beats between which the pedal is down over a window.
/// </summary>
/// <param name="stop">The beat the window ends at, from nought.</param>
/// <param name="part">The part.</param>
/// <returns>The two beats of each stretch, in order.</returns>
let private pedalOf stop part =
    eventsOf 0 stop part
    |> List.collect (Manners.pressed (whole 0) (whole stop))
    |> List.distinct
    |> List.map (fun found -> found.Presses, found.Lifts)
    |> List.sortWith (fun (one, _) (other, _) -> Rational.compare one other)

[<Fact>]
/// <summary>
/// The approved line: one number for each step, the text coming round again after its last bar.
/// </summary>
let ``each note is played as hard as its step says`` () =
    let part = four |> Part.strength "55 45 60 90 | 50 40 55 80"

    agree (
        [ 55; 45; 60; 90; 50; 40; 55; 80; 55; 45; 60; 90 ] |> List.mapi (fun beat share -> whole beat, share),
        strengthsOf 0 12 part
    )

[<Fact>]
/// <summary>
/// A text of fewer steps than the notes covers several notes with each step, and a dot leaves a note as it is.
/// </summary>
let ``a step covers every note that starts in it and a dot covers none`` () =
    agree ([ whole 0, 30; whole 1, 30; whole 2, 0; whole 3, 0 ], strengthsOf 0 4 (four |> Part.strength "30 ."))

[<Fact>]
/// <summary>
/// A later strength replaces an earlier one, but where it has a dot.
/// </summary>
let ``strength given again replaces the first except at its dots`` () =
    agree ([ whole 0, 70; whole 1, 20; whole 2, 70; whole 3, 20 ], strengthsOf 0 4 (four |> Part.strength "20" |> Part.strength "70 . 70 ."))

[<Fact>]
/// <summary>
/// What moves the notes takes their strengths with them.
/// </summary>
let ``strengths go with the notes that are turned, moved, slipped and put in another order`` () =
    let loud = four |> Part.strength "10 20 30 40"
    agree ([ whole 0, 40; whole 1, 10; whole 2, 20; whole 3, 30 ], strengthsOf 0 4 (loud |> Part.turn 1<step>))
    agree ([ whole 4, 40; whole 5, 10; whole 6, 20 ], strengthsOf 4 7 (loud |> Part.shift 1.0<beat>))
    agree ([ whole 4, 40; whole 5, 10; whole 6, 20 ], strengthsOf 4 7 (loud |> Part.slip 1<step> 1<bar>))

    let two = "c4 e4 | g4 c5" |> Notes.on pluck |> Part.strength "10 20 | 30 40"
    agree ([ whole 0, 30; whole 2, 40; whole 4, 10; whole 6, 20 ], strengthsOf 0 8 (two |> Part.order [ 2<bar>; 1<bar> ]))

[<Fact>]
/// <summary>
/// A note that swing delays past its own time keeps its strength.
/// </summary>
let ``a swung note keeps the strength of its step`` () =
    let swung = "c4 e4 g4 c5" |> Notes.on pluck |> Part.strength "10 1 20 2 30 3 40 4" |> Part.swing 75<pct>
    agree ([ 10; 20; 30; 40 ], strengthsOf 0 4 swung |> List.map snd)

[<Fact>]
/// <summary>
/// A rhythm strikes a chord at the strengths written for the bar, before or after it.
/// </summary>
let ``a rhythm keeps the strengths of its bar`` () =
    let chord = [ A3; C4 ] |> Chord.on pluck
    let expected = [ whole 1, 60; whole 1, 60; whole 3, 80; whole 3, 80 ]
    agree (expected, strengthsOf 0 4 (chord |> Part.strength "50 60 70 80" |> Part.rhythm ". x . x"))
    agree (expected, strengthsOf 0 4 (chord |> Part.rhythm ". x . x" |> Part.strength "50 60 70 80"))

[<Fact>]
/// <summary>
/// The approved line: a press lasts until the next press, a dot, or the end of the text.
/// </summary>
let ``the pedal is down from each press to the next press, dot or end`` () =
    agree ([ whole 0, whole 4; whole 4, whole 6; whole 6, whole 8 ], pedalOf 8 (four |> Part.pedal "x ~ ~ ~ | x ~ x ~"))
    agree ([ whole 0, whole 2; whole 3, whole 4 ], pedalOf 4 (four |> Part.pedal "x ~ . x"))
    agree ([], pedalOf 4 (four |> Part.pedal ". ."))

[<Fact>]
/// <summary>
/// The pedal knows when it was down until it was pressed, round the end of the text as well.
/// </summary>
let ``a press after a press is a change of pedal`` () =
    let changes text =
        eventsOf 0 4 (four |> Part.pedal text)
        |> List.collect (Manners.pressed (whole 0) (whole 4))
        |> List.distinct
        |> List.map (fun found -> found.Repressed, found.Followed)

    agree ([ true, true; true, true ], changes "x x")
    agree ([ false, true; true, false ], changes "x x . .")
    agree ([ false, false ], changes "x .")

[<Fact>]
/// <summary>
/// A volume given again replaces the first, and one that is out of range is a fault.
/// </summary>
let ``volume is the last one given and has a range`` () =
    let volumes part = eventsOf 0 4 part |> List.map Manners.volume |> List.distinct
    agree ([ 0.0 ], volumes four)
    agree ([ -4.0 ], volumes (four |> Part.volume 6.0<dB> |> Part.volume -4.0<dB>))
    agree ([ VolumeOutOfRange 24.5 ], faultsOf (four |> Part.volume 24.5<dB>))
    agree ([ VolumeOutOfRange -61.0 ], faultsOf (four |> Part.volume -61.0<dB>))
    agree (1, faultsOf (four |> Part.volume (nan * 1.0<dB>)) |> List.length)

[<Fact>]
/// <summary>
/// The faults of the text and of the part are told together, each with its place.
/// </summary>
let ``a strength and a pedal that cannot be read are faults of the part`` () =
    let sentences part =
        faultsOf part
        |> List.choose (fun fault ->
            match fault with
            | Unreadable(verb, _, sentence) -> Some(verb, sentence)
            | _ -> None)

    agree (
        [ "Part.strength", "101: a strength goes from 1 to 100 at bar 1, step 2, character 4; did you mean 100?"
          "Part.strength", "x: a strength is a whole number from 1 to 100, or a dot at bar 2, step 1, character 10." ],
        sentences (four |> Part.strength "50 101 | x")
    )

    agree (
        [ "Part.pedal", "~: the pedal is not down before this step at bar 1, step 1, character 1; did you mean x?"
          "Part.strength", "The text is empty at bar 1, step 1, character 1." ],
        sentences (four |> Part.strength "" |> Part.pedal "~ x")
    )

[<Fact>]
/// <summary>
/// The approved lines: a drum of Fonia's instruments takes the lines a sound takes, and its ghosts are soft hits of its own.
/// </summary>
let ``an instrument is struck by the same lines as a sound`` () =
    let kinds part =
        eventsOf 0 4 part
        |> List.map (fun event ->
            let (Span.Bounds(at, _)) = event.Whole

            match event.Value with
            | Beaten(musician, level) -> at, Instrument.name musician.Plays, level
            | Struck _
            | Sounded _
            | Accented _
            | Performed _ -> failwith "not a hit on an instrument")

    agree ([ whole 1, Instrument.name Synths.snare, Normal; whole 3, Instrument.name Synths.snare, Normal ], kinds (". x . x" |> Hits.on Synths.snare))
    agree ([ whole 0; whole 2 ], Synths.hat |> Hits.evenly 2<hit> 4<step> |> kinds |> List.map (fun (at, _, _) -> at))
    agree ([ whole 0; rat 3 2 ], "x x" |> Hits.over 3<beat> Synths.hat |> kinds |> List.map (fun (at, _, _) -> at) |> List.truncate 2)
    agree ([ Normal; Soft; Normal; Soft ], Synths.hat |> Hits.evenly 2<hit> 4<step> |> Part.ghosts 100<pct> |> kinds |> List.map (fun (_, _, level) -> level))

/// <summary>
/// Hits on what is an argument of no stated type.
/// </summary>
/// <param name="sound">The sound.</param>
/// <returns>The part.</returns>
let private hitsOn sound = "x . x ." |> Hits.on sound

[<Fact>]
/// <summary>
/// A function of the user's own that strikes a sound needs no type written, as before there were instruments.
/// </summary>
let ``what is struck is a sound when no type is stated`` () =
    agree ("x . x ." |> Hits.on pluck, hitsOn pluck)
