module Fandango.Host.Tests.MenuTests

open Xunit
open Fandango.Scene
open Fandango.Host

let private menu =
    [ 0..9 ]
    |> List.map (fun index -> { Shown = string index; Written = string index; Dropped = 0; Past = 0; Holes = [] })
    |> Menu.over Songs
    |> Option.get

/// <summary>
/// The choice goes round at both ends.
/// </summary>
[<Fact>]
let ``a menu goes round at either end`` () =
    Assert.Equal(9, (menu |> Menu.step -1).Chosen)
    Assert.Equal(0, (menu |> Menu.step -1 |> Menu.step 1).Chosen)
    Assert.True(([] |> Menu.over Songs).IsNone)

/// <summary>
/// The chosen row is always among the rows shown.
/// </summary>
[<Fact>]
let ``the chosen row stays in sight`` () =
    let seen steps = menu |> Menu.step steps |> Menu.seen 4 |> List.map (fun (row, chosen) -> row.Shown, chosen)
    Assert.Equal<(string * bool) list>([ "0", true; "1", false; "2", false; "3", false ], seen 0)
    Assert.Equal<(string * bool) list>([ "3", false; "4", false; "5", false; "6", true ], seen 6)

/// <summary>
/// One letter written is told from a letter erased, a paste and a move of the caret.
/// </summary>
[<Fact>]
let ``what happened to an editor is told apart`` () =
    let before = { Text = "ab"; Caret = 1 }
    Assert.Equal(Same, Menu.change before before)
    Assert.Equal(Wrote 'x', Menu.change before { Text = "axb"; Caret = 2 })
    Assert.Equal(Erased, Menu.change before { Text = "b"; Caret = 0 })
    Assert.Equal(Moved, Menu.change before { Text = "ab"; Caret = 2 })
    Assert.Equal(Moved, Menu.change before { Text = "axyb"; Caret = 3 })

/// <summary>
/// In a tracker page both versions offer the words of the column, ask no server for names, and leave the row whole.
/// </summary>
[<Fact>]
let ``a cell of a tracker page is filled in place`` () =
    let head = "let pl = Synths.brightPluck |> Tracker.voice\nlet page =\n    [ (c_4, "
    let moment = { Moment.Text = head + "__, v51, ___) ]"; Caret = head.Length }
    let prompt = moment |> Menu.prompted (Foresight.from []) false None
    let menu = prompt.Menu |> Option.get
    Assert.Equal(None, prompt.Asking)
    Assert.Equal("pl", menu.Rows[0].Shown)
    let filled = menu.Rows[0] |> Menu.taken moment
    Assert.Equal(head + "pl, v51, ___) ]", filled.Text)
    Assert.Equal(head.Length + 4, filled.Caret)
