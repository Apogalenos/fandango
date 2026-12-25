namespace Fandango.Host

open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Scene
open Fandango.Session

module Shown =

    /// <summary>
    /// The notes a place strikes in the beat under the caret of the clock, written as the scene's own column already names them.
    /// </summary>
    /// <param name="beat">The beat the device has reached.</param>
    /// <param name="session">The seated sample.</param>
    /// <param name="scene">The scene of that session.</param>
    /// <returns>The scene, with each column's notes filled from the beat.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Scene.at Headphones |> Shown.watch Rational.zero (Session.empty (Seed 0UL))</code></example>
    let watch beat session scene =
        let one = Rational.ofInteger 1I

        let from =
            match Beat.below one beat with
            | true -> Rational.subtract beat one
            | false -> Rational.zero

        let until = Rational.add beat one

        let spelled =
            match Window.sounding from until session with
            | Error _ -> Map.empty
            | Ok events ->
                events
                |> List.groupBy (fun event ->
                    let (Slot.Named name) = event.Slot
                    name)
                |> List.map (fun (name, struck) ->
                    name, struck |> List.map (fun event ->
                        match event.Strike with
                        | Sounded(_, note)
                        | Accented(_, note)
                        | Performed(_, note, _) -> string note
                        | Struck(_, Soft)
                        | Beaten(_, Soft) -> "x"
                        | Struck(_, Normal)
                        | Beaten(_, Normal) -> "X"))
                |> Map.ofList

        { scene with
            Columns =
                scene.Columns
                |> List.map (fun column ->
                    let notes = spelled |> Map.tryFind column.Name |> Option.defaultValue []
                    { column with Notes = notes; Sounding = not notes.IsEmpty }) }
