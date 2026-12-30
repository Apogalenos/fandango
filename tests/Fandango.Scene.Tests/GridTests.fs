module Fandango.Scene.Tests.GridTests

open Xunit
open Fandango.Scene

/// <summary>
/// The grid of the text at the place a script marks with a caret sign.
/// </summary>
/// <param name="script">The script, with the sign ‸.</param>
/// <returns>The grid, or nothing.</returns>
let private found script =
    let script = string script
    Grid.at (script.Replace("‸", "")) (script.IndexOf '‸')

/// <summary>
/// The script once something is done to the text at its caret sign, and written.
/// </summary>
/// <param name="change">What is done.</param>
/// <param name="script">The script, with the sign ‸.</param>
/// <returns>The script.</returns>
let private after change script =
    let plain = (string script).Replace("‸", "")

    match found script |> Option.get |> change |> Grid.kept plain with
    | None -> plain
    | Some(put, _) -> plain.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)

/// <summary>
/// What a text says is known from what it is given to.
/// </summary>
/// <param name="script">The script, with the sign ‸.</param>
/// <param name="title">What it is called.</param>
/// <param name="bar">The open bar.</param>
/// <param name="step">The open step.</param>
[<Theory>]
[<InlineData("let a = \"x . ‸x x\" |> Hits.on Synths.hat", "a · hits", 0, 2)>]
[<InlineData("let a = \"x . x . | ‸%\" |> Hits.on Synths.hat", "a · hits", 1, 0)>]
[<InlineData("let a = tune |> Part.strength \"50 70 | 5‸5 90 :4\"", "a · strengths", 1, 0)>]
[<InlineData("let a = tune |> Part.pedal \"x ~ ‸~ . | x\"", "a · pedal", 0, 2)>]
[<InlineData("let a = tune |> Part.rhythm \"x . x‸x x\"", "a · rhythm", 0, 2)>]
[<InlineData("let a = \"a1 .‸ c2 e2\" |> Notes.on Synths.tightBass", "a · notes", 0, 1)>]
[<InlineData("\"x ‸x\" |> Hits.on Synths.hat", "hits", 0, 1)>]
let ``a text is opened as what it is given to`` script title bar step =
    Assert.Equal(Some(title, bar, step), found script |> Option.map (fun grid -> grid.Title, grid.Bar, grid.Step))

/// <summary>
/// A text that cannot be read, that is not music or that is not played has no grid.
/// </summary>
/// <param name="script">The script, with the sign ‸.</param>
[<Theory>]
[<InlineData("let a = \"hello ‸there\"")>]
[<InlineData("let a = \"x ‸q x\" |> Hits.on Synths.hat")>]
[<InlineData("// \"x ‸x\" |> Hits.on Synths.hat")>]
[<InlineData("let a = 1‸2")>]
[<InlineData("let a = \". ‸.\"")>]
[<InlineData("‸")>]
let ``where no steps are written there is no grid`` script = Assert.Equal(None, found script)

/// <summary>
/// A touch writes a hit and takes it away again, and nothing else changes.
/// </summary>
[<Fact>]
let ``a step is touched on and off`` () =
    let line = "let a = \"x . ‸x  x\" |> Hits.on Synths.hat"
    let touch step grid = grid |> Grid.dabbed (Paint(step, grid |> Grid.touched step))
    Assert.Equal("let a = \"x x x  x\" |> Hits.on Synths.hat", line |> after (touch 1))
    Assert.Equal("let a = \"x . .  x\" |> Hits.on Synths.hat", line |> after (touch 2))
    Assert.Equal("let a = \"x xxx x  x\" |> Hits.on Synths.hat", line |> after (Grid.dabbed (Brush 3) >> touch 1))
    Assert.Equal(line.Replace("‸", ""), line |> after (touch 1 >> touch 1))

/// <summary>
/// A word that is played several times changes everywhere, or in the one place that was touched, when that is what was asked for.
/// </summary>
[<Fact>]
let ``all that is repeated is changed, or this one place`` () =
    let line = "let a = \". x :2 | ‸% | %\" |> Hits.on Synths.snare"
    let grid = found line |> Option.get
    Assert.Equal(6, Grid.times grid)
    Assert.True(Grid.shared grid)
    Assert.Equal("let a = \"x x :2 | % | %\" |> Hits.on Synths.snare", line |> after (Grid.dabbed (Paint(2, 1))))
    Assert.Equal("let a = \". x :2 | . x x x | . x :2\" |> Hits.on Synths.snare", line |> after (Grid.dabbed (Alone true) >> Grid.dabbed (Paint(2, 1))))
    let first = "let a = \". ‸x :2 | % | %\" |> Hits.on Synths.snare"
    Assert.Equal("let a = \". . . x | . x :2 | %\" |> Hits.on Synths.snare", first |> after (Grid.dabbed (Alone true) >> Grid.dabbed (Paint(1, 0))))

/// <summary>
/// Whatever is changed in one place alone, every other step plays what it played.
/// </summary>
[<Fact>]
let ``a change in one place leaves every other step as it was`` () =
    let line = "let a = \"x . :2 | % | xx . . x | % | %\" |> Hits.on ‸Synths.hat"
    let line = line.Replace("‸", "").Insert(10, "‸")
    let grid = found line |> Option.get
    let played grid = grid |> Grid.bars |> List.map (List.map _.Word)

    for bar in 0..4 do
        for step in 0..3 do
            let next = grid |> Grid.dabbed (Alone true) |> Grid.dabbed (Bar bar) |> Grid.dabbed (Paint(step, 3))
            let expected = played grid |> List.mapi (fun index words -> if index = bar then words |> List.updateAt step "xxx" else words)
            Assert.Equal<string list list>(expected, played next)

/// <summary>
/// A pedal goes from pressed to kept down to up. When the press goes, what was kept is pressed in its place.
/// </summary>
[<Fact>]
let ``a pedal is pressed, kept and let go`` () =
    let line = "let a = tune |> Part.pedal \"‸x ~ ~ .\""
    let touch step grid = grid |> Grid.dabbed (Paint(step, grid |> Grid.touched step))
    Assert.Equal("let a = tune |> Part.pedal \". x ~ .\"", line |> after (Grid.dabbed (Paint(0, 0))))
    Assert.Equal("let a = tune |> Part.pedal \"x ~ ~ x\"", line |> after (touch 3))
    Assert.Equal("let a = tune |> Part.pedal \"x ~ ~ ~\"", line |> after (touch 3 >> touch 3))
    Assert.Equal("let a = tune |> Part.pedal \"x ~ . .\"", line |> after (touch 2))

/// <summary>
/// A strength is painted between one and a hundred, and nought leaves the step alone.
/// </summary>
[<Fact>]
let ``strengths are painted`` () =
    let line = "let a = tune |> Part.strength \"50 ‸70 90\""
    Assert.Equal("let a = tune |> Part.strength \"50 100 90\"", line |> after (Grid.dabbed (Paint(1, 130))))
    Assert.Equal("let a = tune |> Part.strength \"50 70 .\"", line |> after (Grid.dabbed (Paint(2, 0))))
    Assert.Equal("let a = tune |> Part.strength \"50 75 90\"", line |> after (Grid.stepped false 0 1))
    Assert.Equal("let a = tune |> Part.strength \"50 69 90\"", line |> after (Grid.stepped true 0 -1))

/// <summary>
/// On a roll of notes a touch puts a key down beside those that are down, or takes it away, and a note is held as long as it is drawn.
/// </summary>
[<Fact>]
let ``notes are drawn on a roll`` () =
    let line = "let a = \"a3 ‸. c4+e4 .\" |> Notes.on Synths.darkPad"
    let grid = found line |> Option.get
    Assert.Equal(60, grid.Pitch)
    Assert.Equal("let a = \"a3 e4 c4+e4 .\" |> Notes.on Synths.darkPad", line |> after (Grid.dabbed (Key(1, 64))))
    Assert.Equal("let a = \"a3 . c4+e4+g4 .\" |> Notes.on Synths.darkPad", line |> after (Grid.dabbed (Key(2, 67))))
    Assert.Equal("let a = \"a3 . e4 .\" |> Notes.on Synths.darkPad", line |> after (Grid.dabbed (Key(2, 60))))
    Assert.Equal("let a = \". . c4+e4 .\" |> Notes.on Synths.darkPad", line |> after (Grid.dabbed (Key(0, 57))))
    Assert.Equal("let a = \"a3~~ . c4+e4 .\" |> Notes.on Synths.darkPad", line |> after (Grid.dabbed (Step 0) >> Grid.dabbed (Hold 2)))
    Assert.Equal("let a = \"a3 . c4~+e4~ .\" |> Notes.on Synths.darkPad", line |> after (Grid.dabbed (Step 2) >> Grid.stepped true 1 0))

/// <summary>
/// Steps are cut in two and joined again, a repeat staying one, and what cannot be joined without a loss is left alone.
/// </summary>
/// <param name="script">The script, with the sign ‸.</param>
/// <param name="finer">The text with finer steps.</param>
[<Theory>]
[<InlineData("let a = \"x‸ xx . :2\" |> Hits.on Synths.hat", "x . xx . . . :2")>]
[<InlineData("let a = tune |> Part.strength \"50 ‸.\"", "50 50 . .")>]
[<InlineData("let a = tune |> Part.pedal \"x ~ ‸.\"", "x ~ ~ ~ . .")>]
[<InlineData("let a = \"a3~ ‸. c4!+e4\" |> Notes.on Synths.darkPad", "a3~~~ . . . c4!~+e4~ .")>]
let ``steps are cut in two and joined again`` script finer =
    let grid = found script |> Option.get
    let next = grid |> Grid.dabbed Finer
    Assert.Equal(finer, next.Stands)
    Assert.Equal(grid.Stands, (next |> Grid.dabbed Coarser).Stands)

/// <summary>
/// What would be lost by joining two steps is not joined, and a bar has at most sixty-four steps.
/// </summary>
[<Fact>]
let ``nothing is lost when steps are joined`` () =
    let refuses script = Assert.False(found script |> Option.get |> Grid.takes Coarser)
    refuses "let a = \"x‸ x\" |> Hits.on Synths.hat"
    refuses "let a = \"x‸ . .\" |> Hits.on Synths.hat"
    refuses "let a = \"x‸\" |> Hits.on Synths.hat"
    refuses "let a = \"a3 ‸.\" |> Notes.on Synths.darkPad"
    refuses "let a = tune |> Part.strength \"50 ‸60\""
    Assert.False(found "let a = \"x‸ :64\" |> Hits.on Synths.hat" |> Option.get |> Grid.takes Finer)

/// <summary>
/// The keys go over the ends of a bar into the next one, and stop at the ends of the text.
/// </summary>
[<Fact>]
let ``the keys go from bar to bar`` () =
    let grid = found "let a = \"‸x . | x\" |> Hits.on Synths.hat" |> Option.get
    let at { Grid.Bar = bar; Step = step } = bar, step
    Assert.Equal((0, 0), at grid)
    Assert.Equal<(int * int) list>([ 0, 0; 0, 1; 1, 0; 1, 0 ], [ 1..3 ] |> List.scan (fun grid _ -> grid |> Grid.stepped false 1 0) grid |> List.map at)
    Assert.Equal((0, 0), at (grid |> Grid.stepped false -1 0))

/// <summary>
/// Opened and put back, a text is written to the letter as it was.
/// </summary>
[<Fact>]
let ``a grid put back is written as it was`` () =
    let line = "let a = \" x  . :2 |  %\" |> Hits.on ‸Synths.hat".Replace("‸", "").Insert(11, "‸")
    Assert.Equal(line.Replace("‸", ""), line |> after id)
    Assert.Equal(line.Replace("‸", ""), line |> after (Grid.dabbed (Paint(1, 2)) >> Grid.dabbed Finer >> Grid.putBack))
    Assert.Equal(None, found line |> Option.get |> Grid.dabbed (Paint(1, 1)) |> Grid.kept "let a = \"x . x\"")

/// <summary>
/// One character is taken out, doubled or changed at a time: whatever opens, all that can be done to it is done without a failure and leaves a text that opens again.
/// </summary>
/// <param name="line">The script.</param>
[<Theory>]
[<InlineData("let a = \"x . xx :2 | % | x\" |> Hits.on Synths.hat")>]
[<InlineData("let a = t |> Part.pedal \"x ~ . | % | x :2\"")>]
[<InlineData("let a = \"a3~ . c4!+eb4 | %\" |> Notes.on Synths.darkPad")>]
let ``a damaged text never makes the grid fail`` line =
    let line = string line
    let dabs = [ Paint(1, 1); Paint(0, 0); Key(1, 60); Hold 1; Finer; Coarser; Alone true; Paint(1, 2); Bar 1; Paint(0, 1); Key(0, 61) ]

    for at in 0 .. line.Length - 1 do
        for damaged in [ line.Remove(at, 1); line.Insert(at, string line[at]); line.Remove(at, 1).Insert(at, "%") ] do
            for place in [ 9..4 .. damaged.Length ] do
                match Grid.at damaged place with
                | None -> ()
                | Some grid ->
                    let next = dabs |> List.fold (fun grid dab -> grid |> Grid.dabbed dab) grid

                    match next |> Grid.kept damaged with
                    | None -> ()
                    | Some(put, _) ->
                        let written = damaged.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
                        Assert.Equal(damaged.Substring(0, grid.From), written.Substring(0, grid.From))
                        Assert.EndsWith(damaged.Substring(grid.From + String.length grid.Written), written)
