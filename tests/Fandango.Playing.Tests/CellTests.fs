module Fandango.Playing.Tests.CellTests

open System.Threading.Tasks
open Xunit
open Fonia.Music
open Fandango.Playing
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts
open Fandango.Playing.Tests.Driver

[<Fact>]
/// <summary>
/// A cell reads the session it was made with.
/// </summary>
let ``a cell reads the session it was made with`` () =
    let cell = Cells.make empty
    agree (empty, cell.Read())

[<Fact>]
/// <summary>
/// A swap keeps the session the function gave and answers what the function answered.
/// </summary>
let ``a swap keeps what the function gave and answers its reply`` () =
    let cell = Cells.make empty
    let reply = cell.Swap(fun session -> Session.apply (whole 0) (Retempo 132.0) session)
    let expected, expectedReply = Session.apply (whole 0) (Retempo 132.0) empty
    agree (expectedReply, reply)
    agree (expected, cell.Read())

[<Fact>]
/// <summary>
/// A swap that is declined leaves the cell holding what it held.
/// </summary>
let ``a declined swap leaves the cell as it was`` () =
    let cell = Cells.make empty
    let reply = cell.Swap(fun session -> Session.apply (whole 0) (Stop bass) session)
    agree (Declined [ NothingPlaying bass ], reply)
    agree (empty, cell.Read())

[<Fact>]
/// <summary>
/// When another swap gets in between, the function is applied again to what the cell now holds, and both effects are kept.
/// </summary>
let ``a swap that meets another swap is applied again on top of it`` () =
    let cell = Cells.make empty

    cell.Swap(fun session ->
            match session.Take.Moments with
            | [] -> cell.Swap(fun inner -> Session.apply (whole 0) (Retempo 90.0) inner) |> ignore
            | _ :: _ -> ()

            Session.apply (whole 0) (Retempo 132.0) session)
    |> ignore

    let expected, _ = runFrom [ whole 0, Retempo 90.0; whole 0, Retempo 132.0 ] empty
    agree (expected, cell.Read())

[<Fact>]
/// <summary>
/// Eight tasks each swap two hundred paces into one cell: every swap is kept and none is lost.
/// </summary>
let ``many swaps from several tasks lose none`` () =
    let cell = Cells.make empty

    let work task =
        Task.Run(fun () ->
            for pace in 1..200 do
                cell.Swap(fun session -> Session.apply (whole 0) (Retempo(float (100 + task * 200 + pace))) session)
                |> ignore)

    [ 0..7 ] |> List.map work |> List.toArray |> Task.WaitAll
    agree (1600, List.length (cell.Read()).Take.Moments)

[<Fact>]
/// <summary>
/// The installed home is the one the verbs act on, and a home put in later takes its place.
/// </summary>
let ``the home that was installed last is the one in use`` () =
    let first = homeAt (Cells.make empty) 0L
    let second = homeAt (Cells.make empty) 48000L
    Home.install first
    agree (true, obj.ReferenceEquals(first.Cell.Read(), (Home.current ()).Cell.Read()))
    Home.install second
    agree (48000L, (Home.current ()).Heard.Position())
