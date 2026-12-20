module Fandango.Written.Tests.NotesTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Written.Tests.Fixtures

[<Fact>]
/// <summary>
/// Four notes share a bar: onsets at nought, one, two and three, each a beat long, and again four beats later.
/// </summary>
let ``four notes on a sound sound on each beat and again a bar later`` () =
    let part = fourNotes |> Notes.on pluck
    let expected = [ A3; E4; C4; A4; A3; E4; C4; A4 ] |> List.mapi (fun index note -> Sounded(pluck, note), whole index)
    agree (expected, onsetsOf 0 8 part)

[<Fact>]
/// <summary>
/// Each of four notes lasts exactly one beat.
/// </summary>
let ``four notes are each one beat long`` () =
    let wholes = fourNotes |> Notes.on pluck |> eventsOf 0 4 |> List.map _.Whole
    let spans = [ 0..3 ] |> List.map (fun index -> Span.make (whole index) (whole (index + 1)) |> Result.defaultWith (fun fault -> failwith $"{fault}"))
    agree (spans, wholes)

[<Fact>]
/// <summary>
/// Three notes share the bar in thirds of four beats.
/// </summary>
let ``three notes sound at nought, four thirds and eight thirds`` () =
    let beats = [ C4; E4; G4 ] |> Notes.on pluck |> beatsOf 0 4
    agree ([ whole 0; rat 4 3; rat 8 3 ], beats)

[<Fact>]
/// <summary>
/// The bar repeats for ever: sixteen beats hold sixteen onsets of four notes.
/// </summary>
let ``the figure repeats bar after bar`` () =
    agree (16, fourNotes |> Notes.on pluck |> beatsOf 0 16 |> List.length)

[<Fact>]
/// <summary>
/// A part is the kernel's endless repeat of the figure laid out in order.
/// </summary>
let ``a part is the endless repeat of its notes in order`` () =
    let step = Length.make (whole 1) |> Result.defaultWith (fun fault -> failwith $"{fault}")
    let figure = fourNotes |> List.map (fun note -> Pattern.value (Sounded(pluck, note)) step) |> Pattern.inOrder
    let expected = Pattern.forever figure |> Result.defaultWith (fun fault -> failwith $"{fault}")

    match fourNotes |> Notes.on pluck with
    | Part.Playable pattern -> agree (expected, pattern)
    | Part.Faulty faults -> failwith $"{faults}"

[<Fact>]
/// <summary>
/// Without notes there is nothing to play, and the part says so.
/// </summary>
let ``no notes is a fault`` () =
    agree ([ NoNotes "Notes.on" ], faultsOf ([] |> Notes.on pluck))

[<Fact>]
/// <summary>
/// Two parts made twice from the same notes are equal.
/// </summary>
let ``parts made the same way are equal`` () =
    agree (fourNotes |> Notes.on pluck, fourNotes |> Notes.on pluck)

[<Fact>]
/// <summary>
/// Other notes, or another sound, make another part.
/// </summary>
let ``parts made another way differ`` () =
    differ (fourNotes |> Notes.on pluck, [ A3; E4; C4; A3 ] |> Notes.on pluck)
    differ (fourNotes |> Notes.on pluck, fourNotes |> Notes.on bass)

[<Fact>]
/// <summary>
/// A sound with a filter and an envelope is equal to the same sound built again, and not to another one.
/// </summary>
let ``a sound with a filter and an envelope has equality`` () =
    let rebuilt = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 3.0) |> Synth.envelope Envelope.pluck
    agree (pluck, rebuilt)
    differ (pluck, bass)

[<Fact>]
/// <summary>
/// A chord sounds all its notes together at the start of each bar, each as long as the bar.
/// </summary>
let ``a chord sounds its notes together for a bar and again`` () =
    let part = [ A4; C5; E5; G5 ] |> Chord.on pluck
    let beats = beatsOf 0 8 part
    agree ([ 0; 0; 0; 0; 4; 4; 4; 4 ] |> List.map whole, beats)
    let (Span.Bounds(_, stop)) = (eventsOf 0 4 part |> List.head).Whole
    agree (whole 4, stop)

[<Fact>]
/// <summary>
/// A chord of no notes is a fault.
/// </summary>
let ``a chord without notes is a fault`` () =
    agree ([ NoNotes "Chord.on" ], faultsOf ([] |> Chord.on pluck))

[<Fact>]
/// <summary>
/// Parts together sound all of their events.
/// </summary>
let ``parts together sound each part`` () =
    let together = Parts.together [ [ A3 ] |> Notes.on pluck; [ C4; E4 ] |> Notes.on bass ]
    agree (3, beatsOf 0 4 together |> List.length)

[<Fact>]
/// <summary>
/// One fault in each of two parts is reported twice, in order, and the good part does not hide them.
/// </summary>
let ``parts together report every fault of every part`` () =
    let faulty = Parts.together [ [] |> Notes.on pluck; [ A3 ] |> Notes.on pluck; [] |> Chord.on pluck ]
    agree ([ NoNotes "Notes.on"; NoNotes "Chord.on" ], faultsOf faulty)

[<Fact>]
/// <summary>
/// No parts together is a fault, not silence.
/// </summary>
let ``no parts together is a fault`` () =
    agree ([ NothingToPlay "Parts.together" ], faultsOf (Parts.together []))
