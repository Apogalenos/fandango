module Fandango.Reading.Tests.MannerTextTests

open Xunit
open Fandango.Reading
open Fandango.Reading.Tests.Fixtures

/// <summary>
/// What each step of a text means, bar by bar.
/// </summary>
/// <param name="reading">What the reader gave.</param>
/// <returns>The meanings, or the kind, the bar and the step of each fault.</returns>
let private meaningsOf reading =
    reading
    |> Result.map (List.map (fun bar -> bar.Steps |> List.map _.Reading))
    |> Result.mapError (List.map (fun fault -> fault.Kind, fault.Place.Bar, fault.Place.Step, fault.Nearest))

/// <summary>
/// Every text made from a text by removing, doubling or replacing one character.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The damaged texts.</returns>
let private damagedOnce text =
    [ for index in 0 .. String.length text - 1 do
          let before, after = text.Substring(0, index), text.Substring(index + 1)
          before + after
          before + string text[index] + string text[index] + after

          for stranger in [ "x"; "~"; "."; "|"; " "; "0"; "9"; "-"; "é"; "\t" ] do
              before + stranger + after ]

/// <summary>
/// Whether each fault of a reading, if it has any, stands where it says it does.
/// </summary>
/// <param name="text">The text.</param>
/// <param name="reading">What the reader gave.</param>
/// <returns>True when the reading is a value or has at least one fault and all are in their places.</returns>
let private isSound text reading =
    match reading with
    | Ok _ -> true
    | Error [] -> false
    | Error faults ->
        faults
        |> List.forall (fun { Fault.Place = place; Fault.Token = token } ->
            let from = place.Character - 1
            from + String.length token <= String.length text && text.Substring(from, String.length token) = token)

[<Fact>]
/// <summary>
/// A text of strengths is whole numbers from one to a hundred and dots.
/// </summary>
let ``strengths are read bar by bar`` () =
    same (Ok [ [ Some 55; Some 1 ]; [ None; Some 100 ] ], meaningsOf (StrengthsReader.read "55 1 | . 100"))

[<Fact>]
/// <summary>
/// Every strength that cannot be used is told, with the nearest that can.
/// </summary>
let ``a strength out of range or not a number is a fault in its place`` () =
    same (
        Error
            [ StrengthBeyondRange, 1, 1, Some "1"
              StrengthBeyondRange, 1, 2, Some "100"
              StrengthBeyondRange, 1, 3, Some "100"
              NotAStrength, 2, 1, None
              NotAStrength, 2, 2, None ],
        meaningsOf (StrengthsReader.read "0 101 99999999999999999999 | -5 4x")
    )

    same (Error [ EmptyText, 1, 1, None ], meaningsOf (StrengthsReader.read null))
    same (Error [ EmptyBar, 2, 1, None ], meaningsOf (StrengthsReader.read "50 |"))

[<Fact>]
/// <summary>
/// A text of pedalling is presses, steps kept down and dots.
/// </summary>
let ``pedalling is read bar by bar`` () =
    same (Ok [ [ Press; Keep; Lift ]; [ Press; Press ] ], meaningsOf (PedalReader.read "x ~ . | x x"))

[<Fact>]
/// <summary>
/// The pedal cannot be kept down when it is up, and other signs are refused.
/// </summary>
let ``a pedal kept from nothing or written with another sign is a fault in its place`` () =
    same (Error [ NothingToKeep, 1, 1, Some "x"; NothingToKeep, 2, 2, Some "x" ], meaningsOf (PedalReader.read "~ ~ | . ~ ~"))
    same (Error [ NotAPedalSign, 1, 1, Some "x"; NotAPedalSign, 1, 2, None; NotAPedalSign, 1, 3, None ], meaningsOf (PedalReader.read "X xx 5"))

[<Fact>]
/// <summary>
/// One character removed, doubled or replaced gives a value or faults in their places, and nothing throws.
/// </summary>
let ``damaged texts of strengths and pedalling read soundly`` () =
    for text in [ "55 45 60 90 | 50 40 . 80"; "100"; ". 7 | 8" ] |> List.collect damagedOnce do
        Assert.True(isSound text (StrengthsReader.read text), text)

    for text in [ "x ~ ~ ~ | x ~ x ~"; "x"; ". x | ~ ." ] |> List.collect damagedOnce do
        Assert.True(isSound text (PedalReader.read text), text)
