module Fandango.Lowering.Tests.SongTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Pieces

let private pluck = Sounds.pluck

/// <summary>
/// A section of a note figure over some bars.
/// </summary>
/// <param name="bars">The bars.</param>
/// <returns>The section.</returns>
let private section bars = [ [ A3; E4 ] |> Notes.on pluck ] |> Bars.together bars

/// <summary>
/// Asserts that two values are equal under F#'s own equality, showing both when they are not.
/// </summary>
/// <param name="expected">The expected value.</param>
/// <param name="actual">The actual value.</param>
let private agree (expected, actual) =
    Assert.True((expected = actual), $"expected %A{expected} but got %A{actual}")

[<Fact>]
/// <summary>
/// Two songs built apart from the same sections are equal, and a song at another tempo is not.
/// </summary>
let ``songs are values with equality`` () =
    let build tempo = [ section 2<bar>; section 1<bar> ] |> Song.inOrder tempo
    agree (build 120.0<bpm>, build 120.0<bpm>)
    Assert.True(build 120.0<bpm> <> build 121.0<bpm>)

[<Fact>]
/// <summary>
/// A song of a two-bar and a one-bar section is twelve beats long, which is six seconds at 120.
/// </summary>
let ``a song of two bars and one bar is twelve beats`` () =
    match [ section 2<bar>; section 1<bar> ] |> Song.inOrder 120.0<bpm> with
    | Song.Made(tempo, pattern) ->
        match Pattern.extent pattern with
        | Finite(Length.Duration total) -> agree ((Rational.ofInteger 12I, 120.0), (total, tempo))
        | Empty | Endless -> failwith "the song has no end"
    | Song.Faulty faults -> failwith $"{faults}"

[<Fact>]
/// <summary>
/// A bad tempo and a section with a fault are reported together; a part that repeats for ever beside them is no fault.
/// </summary>
let ``a bad tempo and a faulty section are reported together and an endless part is no fault`` () =
    let endless = [ A3 ] |> Notes.on pluck
    let faulty = [] |> Notes.on pluck

    match [ section 1<bar>; endless; faulty ] |> Song.inOrder 0.0<bpm> with
    | Song.Faulty faults -> agree ([ TempoNotAbove 0.0; InPart(NoNotes "Notes.on") ], faults)
    | Song.Made _ -> failwith "a song with faults was made"

[<Fact>]
/// <summary>
/// A tempo that is not a number is refused.
/// </summary>
let ``a tempo that is not a number is a fault`` () =
    match [ section 1<bar> ] |> Song.inOrder (nan * 1.0<bpm>) with
    | Song.Faulty [ TempoNotAbove given ] -> Assert.True(System.Double.IsNaN given)
    | _ -> failwith "the tempo was not refused"

[<Fact>]
/// <summary>
/// A song with no sections cannot be played.
/// </summary>
let ``a song of no sections is a fault`` () =
    match [] |> Song.inOrder 120.0<bpm> with
    | Song.Faulty faults -> agree ([ InPart(NothingToPlay "Bars.inOrder") ], faults)
    | Song.Made _ -> failwith "a song of nothing was made"

[<Fact>]
/// <summary>
/// A song that has faults lowers to the same faults, and a good song lowers to a phrase.
/// </summary>
let ``lowering a song gives its faults or a phrase`` () =
    agree (true, [ section 1<bar> ] |> Song.inOrder 120.0<bpm> |> Lowered.song |> Result.isOk)
    agree (Error [ TempoNotAbove -1.0 ], [ section 1<bar> ] |> Song.inOrder -1.0<bpm> |> Lowered.song |> Result.map ignore)
