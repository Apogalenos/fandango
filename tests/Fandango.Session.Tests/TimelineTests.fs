module Fandango.Session.Tests.TimelineTests

open Xunit
open Fonia.Music
open Fandango.Session
open Fandango.Session.Tests.Fixtures

/// <summary>
/// An entry of a number that holds from a whole beat.
/// </summary>
/// <param name="beat">The beat.</param>
/// <param name="value">The number.</param>
/// <returns>The entry.</returns>
let private entry beat value = { From = whole beat; Holds = value }

[<Fact>]
/// <summary>
/// Before the first entry nothing holds.
/// </summary>
let ``before the first entry nothing holds`` () =
    agree (None, [ entry 4 1 ] |> Timeline.at (whole 3))
    agree (true, [] |> Timeline.at (whole 3) |> Option.isNone)

[<Fact>]
/// <summary>
/// An entry holds from its own beat, and its value is the one in force until the next entry starts.
/// </summary>
let ``an entry holds from its own beat until the next`` () =
    let entries = [ entry 0 10; entry 8 20; entry 16 30 ]
    agree (Some 10, entries |> Timeline.at (whole 0))
    agree (Some 10, entries |> Timeline.at (rat 31 4))
    agree (Some 20, entries |> Timeline.at (whole 8))
    agree (Some 30, entries |> Timeline.at (whole 100))

[<Fact>]
/// <summary>
/// Setting a value at a beat that an entry already has replaces that entry: the last gesture wins at one beat.
/// </summary>
let ``setting at the same beat replaces the entry`` () =
    agree ([ entry 0 10; entry 8 99 ], [ entry 0 10; entry 8 20 ] |> Timeline.set (whole 8) 99)

[<Fact>]
/// <summary>
/// Setting a value rewrites the future from its beat: entries after it are gone.
/// </summary>
let ``setting a value drops the entries after it`` () =
    agree ([ entry 0 10; entry 6 99 ], [ entry 0 10; entry 8 20; entry 12 30 ] |> Timeline.set (whole 6) 99)

[<Fact>]
/// <summary>
/// Setting a value after every entry appends it.
/// </summary>
let ``setting after every entry appends`` () =
    agree ([ entry 0 10; entry 8 20 ], [ entry 0 10 ] |> Timeline.set (whole 8) 20)

[<Fact>]
/// <summary>
/// Whatever is set, the entries stay strictly ascending.
/// </summary>
let ``the entries stay ascending after every set`` () =
    let beats = [ 5; 3; 9; 3; 0; 12; 7 ]
    let built = beats |> List.fold (fun entries beat -> entries |> Timeline.set (whole beat) beat) []
    agree (true, Timeline.ascending built)
    agree ([ entry 0 0; entry 7 7 ], built)
