module Fandango.Session.Tests.Generated

open FsCheck
open FsCheck.FSharp
open Fonia
open Fonia.Music
open Fandango
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts

/// <summary>
/// What a generated gesture does, as plain data that a test can print, generate and build twice.
/// </summary>
type Gesture =
    | PlayInto of place: int * part: int
    | StopAt of place: int
    | MuteAt of place: int
    | SoloAt of place: int
    | LevelAt of place: int * decibels: int
    | ChangeAt of place: int * change: int
    | OnceAt of place: int * change: int
    | UndoAt of place: int
    | Retime of bpm: int
    | SwitchTo of (int * int) list

/// <summary>
/// A generated gesture and how many quarters of a beat after the one before it the player gives it.
/// </summary>
type Step =
    {
        /// The quarters of a beat since the step before.
        After: int
        /// The gesture.
        Does: Gesture
    }

let private places = [ bass; kick; hats; lead ]

let private parts = [ figure; turned; shifted; ticks; nothing ]

let private changes = [ Part.turn 1<step>; Part.shift 0.5<beat>; Part.slip 1<step> 4<bar>; (fun _ -> nothing) ]

/// <summary>
/// An element of a list chosen by a whole number, counting round.
/// </summary>
/// <param name="items">The items, at least one.</param>
/// <param name="index">The whole number.</param>
/// <returns>The item.</returns>
let private pick items index = List.item (abs index % List.length items) items

/// <summary>
/// The command that a generated gesture stands for.
/// </summary>
/// <param name="gesture">The gesture.</param>
/// <returns>The command.</returns>
let commandOf gesture =
    match gesture with
    | PlayInto(place, part) -> Play(pick places place, pick parts part)
    | StopAt place -> Stop(pick places place)
    | MuteAt place -> Mute(pick places place)
    | SoloAt place -> Solo(pick places place)
    | LevelAt(place, decibels) -> Level(pick places place, float decibels * 1.0<dB>)
    | ChangeAt(place, change) -> Change(pick places place, pick changes change)
    | OnceAt(place, change) -> Once(pick places place, pick changes change)
    | UndoAt place -> Undo(pick places place)
    | Retime bpm -> Retempo(float (60 + abs bpm % 140))
    | SwitchTo pairs -> Switch(pairs |> List.map (fun (place, part) -> pick places place, pick parts part))

/// <summary>
/// The positions and commands of a generated script, each position the sum of the steps up to it, in quarters of a beat.
/// </summary>
/// <param name="steps">The steps.</param>
/// <returns>The script.</returns>
let scriptOf steps =
    steps
    |> List.scan (fun (quarters, _) step -> quarters + abs step.After, Some step.Does) (0, None)
    |> List.choose (fun (quarters, gesture) -> gesture |> Option.map (fun does -> rat quarters 4, commandOf does))

let private gestures =
    let small = Gen.choose (0, 7)

    Gen.oneof
        [ Gen.map2 (fun place part -> PlayInto(place, part)) small small
          Gen.map StopAt small
          Gen.map MuteAt small
          Gen.map SoloAt small
          Gen.map2 (fun place decibels -> LevelAt(place, decibels)) small (Gen.choose (-12, 6))
          Gen.map2 (fun place change -> ChangeAt(place, change)) small small
          Gen.map2 (fun place change -> OnceAt(place, change)) small small
          Gen.map UndoAt small
          Gen.map Retime small
          Gen.map SwitchTo (Gen.listOfLength 3 (Gen.zip small small) |> Gen.resize 3) ]

let scripts =
    let step = Gen.map2 (fun after does -> { After = after; Does = does }) (Gen.choose (0, 14)) gestures
    Gen.sized (fun size -> Gen.listOfLength (min 25 (size + 1)) step)

let arbitraryScripts = Arb.fromGen (Gen.resize 25 scripts)

/// <summary>
/// A script of generated steps run on an empty session, the sessions and replies of every step kept.
/// </summary>
/// <param name="steps">The generated steps.</param>
/// <returns>The session before and after each command, with the position and the reply.</returns>
let trace steps =
    scriptOf steps
    |> List.scan
        (fun (_, before, _, _) (now, command) ->
            let after, reply = Session.apply now command before
            now, after, command, reply)
        (whole 0, empty, Retempo 120.0, Retiming(Pace.initial, whole 0))
    |> List.pairwise
    |> List.map (fun ((_, before, _, _), (now, after, command, reply)) -> before, now, command, after, reply)
