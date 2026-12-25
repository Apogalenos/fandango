module Fandango.Written.Tests.FigureTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Written.Tests.Fixtures

/// <summary>
/// A figure of notes sharing one bar, made by the internal maker the text reader will use.
/// </summary>
/// <param name="notes">The notes.</param>
/// <returns>The figure.</returns>
let private barOf notes = Figure.ofNotes "Notes.on" notes

let private a = barOf fourNotes

let private b = barOf [ G3; D4 ]

/// <summary>
/// The beats and strikes of the onsets of a part as notes only.
/// </summary>
/// <param name="stop">The beat the window ends at.</param>
/// <param name="part">The part.</param>
/// <returns>Each note and the beat it starts at.</returns>
let private notesOf stop part =
    onsetsOf 0 stop part
    |> List.map (fun (strike, beat) ->
        match strike with
        | Sounded(_, note) -> note, beat
        | Struck _
        | Beaten _
        | Performed _
        | Accented _ -> failwith "a hit among notes")

[<Fact>]
/// <summary>
/// Figures of one bar each put in order share their bars: the notes of each bar are as long as its own share, and the cycle is two bars.
/// </summary>
let ``figures put in order follow one another and repeat after their length`` () =
    let part = Notes.inOrder [ barOf [ A3; C4 ]; barOf [ E4 ] ] |> Notes.on pluck
    agree ([ A3, whole 0; C4, whole 2; E4, whole 4; A3, whole 8; C4, whole 10; E4, whole 12 ], notesOf 16 part)
    let wholes = eventsOf 0 8 part |> List.map _.Whole
    let spans = [ 0, 2; 2, 4; 4, 8 ] |> List.map (fun (first, last) -> Span.make (whole first) (whole last) |> Result.defaultWith (fun fault -> failwith $"{fault}"))
    agree (spans, wholes)

[<Fact>]
/// <summary>
/// A rest of a beat between two figures of a bar puts the second at beat five.
/// </summary>
let ``a rest of one beat between two bars puts the second at beat five`` () =
    let part = Notes.inOrder [ barOf [ A3 ]; Notes.rest 1<beat>; barOf [ E4 ] ] |> Notes.on pluck
    agree ([ A3, whole 0; E4, whole 5; A3, whole 9 ], notesOf 10 part)

[<Fact>]
/// <summary>
/// The bar handed to the function counts from one, in order: three bars give rests of one, two and three beats.
/// </summary>
let ``byBar hands the function the bars in order from one`` () =
    let figure = Notes.byBar 3<bar> (fun bar -> Notes.rest (int bar * 1<beat>))
    agree (Notes.inOrder [ Notes.rest 1<beat>; Notes.rest 2<beat>; Notes.rest 3<beat> ], figure)

[<Fact>]
/// <summary>
/// A function that picks a different figure for the last bar gives a figure of twelve beats and a fill in its third bar.
/// </summary>
let ``byBar with a fill in the third bar gives twelve beats`` () =
    let part = Notes.byBar 3<bar> (fun bar -> match bar with 3<bar> -> b | _ -> a) |> Notes.on pluck

    let expected =
        [ A3, 0; E4, 1; C4, 2; A4, 3; A3, 4; E4, 5; C4, 6; A4, 7; G3, 8; D4, 10; A3, 12 ]
        |> List.map (fun (note, beat) -> note, whole beat)

    agree (expected, notesOf 13 part)

[<Fact>]
/// <summary>
/// A fill every eighth bar, as the approved line writes it, puts the fill in beats twenty-eight to thirty-one of thirty-two.
/// </summary>
let ``byBar with a fill every eighth bar puts it in the last bar of thirty-two beats`` () =
    let part = Notes.byBar 8<bar> (fun bar -> match bar with 8<bar> -> b | _ -> a) |> Notes.on pluck
    agree (G3, fst (List.item 28 (notesOf 32 part)))
    agree (28 + 2, List.length (notesOf 32 part))

[<Fact>]
/// <summary>
/// One bar asks the function once and gives its figure as it is.
/// </summary>
let ``byBar of one bar is the figure of that bar`` () =
    agree (a, Notes.byBar 1<bar> (fun _ -> a))

[<Fact>]
/// <summary>
/// The function runs while the figure is built, not later: a function that fails fails then.
/// </summary>
let ``byBar runs its function when the figure is built`` () =
    Assert.Throws<exn>(fun () -> Notes.byBar 2<bar> (fun _ -> failwith "run") |> ignore) |> ignore

[<Fact>]
/// <summary>
/// Bar nought does not exist: counting is from one, and the function is not asked.
/// </summary>
let ``byBar of nought bars is a fault`` () =
    let part = Notes.byBar 0<bar> (fun _ -> failwith "never asked") |> Notes.on pluck
    agree ([ BarsBelowOne("Notes.byBar", 0) ], faultsOf part)

[<Fact>]
/// <summary>
/// A fault in the figure of one bar is carried to the part with the faults of the other bars.
/// </summary>
let ``byBar carries the faults of every bar together`` () =
    let part = Notes.byBar 3<bar> (fun bar -> match bar with 1<bar> -> a | 2<bar> -> Notes.rest 0<beat> | _ -> barOf []) |> Notes.on pluck
    agree ([ BeatsBelowOne("Notes.rest", 0); NoNotes "Notes.on" ], faultsOf part)

[<Fact>]
/// <summary>
/// A rest below one beat is refused with the number.
/// </summary>
let ``a rest of nought beats is a fault`` () =
    agree ([ BeatsBelowOne("Notes.rest", 0) ], faultsOf (Notes.rest 0<beat> |> Notes.on pluck))
    agree ([ BeatsBelowOne("Notes.rest", -2) ], faultsOf (Notes.rest -2<beat> |> Notes.on pluck))

[<Fact>]
/// <summary>
/// No figures in order have nothing to play, and the faults of the figures that are there are all reported.
/// </summary>
let ``figures in order report an empty list and every fault`` () =
    agree ([ NothingToPlay "Notes.inOrder" ], faultsOf (Notes.inOrder [] |> Notes.on pluck))
    agree ([ NoNotes "Notes.on"; BeatsBelowOne("Notes.rest", 0) ], faultsOf (Notes.inOrder [ barOf []; a; Notes.rest 0<beat> ] |> Notes.on pluck))

[<Fact>]
/// <summary>
/// A list of notes and the figure of the same notes make equal parts.
/// </summary>
let ``a figure piped to notes on is the same part as the list of its notes`` () =
    agree (fourNotes |> Notes.on pluck, a |> Notes.on pluck)

[<Fact>]
/// <summary>
/// Figures made the same way are equal, and another figure is not.
/// </summary>
let ``figures are values with equality`` () =
    agree (Notes.inOrder [ a; b ], Notes.inOrder [ a; b ])
    differ (Notes.inOrder [ a; b ], Notes.inOrder [ b; a ])
    agree (Notes.byBar 4<bar> (fun _ -> a), Notes.byBar 4<bar> (fun _ -> a))

[<Fact>]
/// <summary>
/// The part of a figure is the kernel's endless repeat of the figure's notes and rests in order.
/// </summary>
let ``a figure's part is the endless repeat of its pieces in order`` () =
    let part = Notes.inOrder [ barOf [ A3; C4 ]; Notes.rest 1<beat> ] |> Notes.on pluck

    let expected =
        Pattern.inOrder
            [ Pattern.value (Sounded(pluck, A3)) (beatsLong 2)
              Pattern.value (Sounded(pluck, C4)) (beatsLong 2)
              Pattern.rest (beatsLong 1) ]
        |> Pattern.forever
        |> Result.map Part.made

    agree (Ok part, expected)

[<Fact>]
/// <summary>
/// An empty list of notes is still the fault of notes on, as before the figure existed.
/// </summary>
let ``an empty list piped to notes on is a fault of notes on`` () =
    agree ([ NoNotes "Notes.on" ], faultsOf ([] |> Notes.on pluck))

[<Fact>]
/// <summary>
/// Part verbs work on the part of a figure: ordered bars of a figure of two bars sound A A B A.
/// </summary>
let ``ordering the bars of a figure of two bars plays them in that order`` () =
    let part = Notes.inOrder [ barOf [ A3; E4 ]; barOf [ C4 ] ] |> Notes.on pluck |> Part.order [ 1<bar>; 1<bar>; 2<bar>; 1<bar> ]
    agree ([ A3, 0; E4, 2; A3, 4; E4, 6; C4, 8; A3, 12; E4, 14 ] |> List.map (fun (note, beat) -> note, whole beat), notesOf 16 part)
