module Fandango.Scene.Tests.CellsTests

open Xunit
open Fandango.Scene

let private voices =
    "let pl = Synths.brightPluck |> Tracker.voice\nlet ha = Synths.hat |> Tracker.voice\n"

let private page =
    voices
    + "let page =\n    [ (b_3, pl, v51, ___), (hit, ha, ___, ___)\n      (fs4, __, v29, ___), (hit, __, v16, ___)\n"

/// <summary>
/// The guesses at the place a script marks with a caret sign.
/// </summary>
/// <param name="script">The script, with the sign ‸ where the caret stands.</param>
/// <returns>The guesses, or nothing outside a page.</returns>
let private guesses script =
    let script = string script
    Cells.at (script.Replace("‸", "")) (script.IndexOf '‸')

/// <summary>
/// What the guesses show.
/// </summary>
/// <param name="script">The script, with the caret sign.</param>
/// <returns>The labels, none outside a page.</returns>
let private labels script =
    guesses script |> Option.defaultValue [] |> List.map _.Label

/// <summary>
/// The script once a guess is taken, with the caret sign after what was written.
/// </summary>
/// <param name="label">What the guess shows.</param>
/// <param name="script">The script, with the caret sign.</param>
/// <returns>The script.</returns>
let private taken label script =
    let script = string script
    let guess = guesses script |> Option.defaultValue [] |> List.find (fun guess -> guess.Label = label)
    let caret = script.IndexOf '‸'
    script.Substring(0, caret - guess.Drops) + guess.Adds + "‸" + script.Substring(caret + 1 + guess.Past)

/// <summary>
/// Each column offers its own words, those of the nearest row first, though the rest of the row stands after the caret.
/// </summary>
[<Fact>]
let ``each column of a written row offers its own words`` () =
    Assert.Equal<string list>([ "fs4"; "b_3" ], labels (page + "      (‸___, __, ___, ___), (___, __, ___, ___) ]") |> List.truncate 2)
    Assert.Equal<string list>([ "hit"; "off"; "___" ], labels (page + "      (___, __, ___, ___), (‸___, __, ___, ___) ]") |> List.truncate 3)
    Assert.Equal<string list>([ "__"; "pl"; "ha" ], labels (page + "      (___, ‸__, ___, ___), (___, __, ___, ___) ]"))
    Assert.Equal<string list>([ "___"; "v29"; "v51" ], labels (page + "      (___, __, ‸___, ___), (___, __, ___, ___) ]") |> List.truncate 3)
    Assert.Contains("por", labels (page + "      (___, __, ___, ___‸), (___, __, ___, ___) ]"))

/// <summary>
/// The first note of a channel is offered an instrument before an empty column.
/// </summary>
[<Fact>]
let ``a channel without an instrument is offered the voices first`` () =
    Assert.Equal<string list>([ "pl"; "ha"; "__" ], labels (voices + "let page =\n    [ (c_4, ‸"))

/// <summary>
/// Letters narrow what is offered.
/// </summary>
[<Fact>]
let ``typing in a cell narrows its words`` () =
    let found = labels (page + "      (fs‸___, __, ___, ___), (___, __, ___, ___) ]")
    Assert.Equal("fs4", List.head found)
    Assert.All(found, fun name -> Assert.StartsWith("fs", name))
    Assert.Empty(labels (page + "      (zz‸, __, ___, ___), (___, __, ___, ___) ]"))

/// <summary>
/// Taking a word replaces the whole column and goes on to the next one, then to the next channel, and leaves the row whole.
/// </summary>
[<Fact>]
let ``taking a word fills the column and goes on to the next`` () =
    let start = page + "      (f‸___, __, ___, ___), (___, __, ___, ___) ]"
    let first = start |> taken "fs4"
    Assert.EndsWith("      (fs4, ‸__, ___, ___), (___, __, ___, ___) ]", first)
    let crossed = first |> taken "pl" |> taken "v29" |> taken "por"
    Assert.EndsWith("      (fs4, pl, v29, por), (‸___, __, ___, ___) ]", crossed)
    Assert.EndsWith("(hit, __, ___, ___)‸ ]", crossed |> taken "hit" |> taken "__" |> taken "___" |> taken "___")

/// <summary>
/// The commas and the bracket of a cell come by themselves.
/// </summary>
[<Fact>]
let ``a new cell is closed as it is filled`` () =
    let cell = page + "      (‸" |> taken "b_3" |> taken "__" |> taken "v51" |> taken "___"
    Assert.EndsWith("      (b_3, __, v51, ___)‸", cell)
    Assert.EndsWith("(b_3, __, v51, ___), (___, __, ___, ___)‸", cell |> taken ", (___, __, ___, ___)")

/// <summary>
/// The first guess in a finished column is what stands there, so that a key pressed twice changes nothing.
/// </summary>
[<Fact>]
let ``a finished column keeps what it holds`` () =
    for place in [ "(‸b_4, __"; "(b‸_4, __"; "(b_4‸, __" ] do
        let script = page + $"      {place}, v10, ___), (___, __, ___, ___) ]"
        Assert.Equal("b_4", labels script |> List.head)
        Assert.EndsWith("      (b_4, ‸__, v10, ___), (___, __, ___, ___) ]", script |> taken "b_4")

/// <summary>
/// After a row, and on the empty line below it, a row as wide is offered.
/// </summary>
[<Fact>]
let ``a new row is offered below a row`` () =
    let empty = "(___, __, ___, ___), (___, __, ___, ___)"
    Assert.Equal<string list>([ empty; "(fs4, __, v29, ___), (hit, __, v16, ___)" ], labels (page + "      ‸"))
    Assert.Equal(page + "      " + empty + "‸", page + "‸" |> taken empty)
    Assert.Equal(page + "      " + empty + "‸", page.TrimEnd() + "‸" |> taken empty)

/// <summary>
/// A closed page, a call and a text are none of this.
/// </summary>
[<Fact>]
let ``nothing is offered outside a page`` () =
    Assert.Equal(None, guesses (page.TrimEnd() + " ]\n‸"))
    Assert.Equal(None, guesses (page.TrimEnd() + " ]\nlet tune = \"c4 ‸"))
    Assert.Equal(None, guesses "let sum = List.map (‸")
    Assert.Equal(None, guesses "‸")

/// <summary>
/// Every note and volume offered is one the pages know.
/// </summary>
[<Fact>]
let ``every note and volume offered is one a page knows`` () =
    let known =
        typeof<Fandango.NoteColumn>.Assembly.GetType("Fandango.Tracker").GetProperties()
        |> Seq.map _.Name
        |> Set.ofSeq

    let offered =
        [ for letter in "abcdefgv" do
              for next in "_sb0123456" do
                  for column in [ $"({letter}{next}‸"; $"(___, __, {letter}{next}‸" ] do
                      labels (page + "      " + column) ]
        |> List.concat

    Assert.NotEmpty offered
    Assert.All(offered, fun name -> Assert.True(Set.contains name known, name))

/// <summary>
/// No place of a damaged page throws.
/// </summary>
[<Fact>]
let ``any place of a damaged page can be asked`` () =
    for cut in 0 .. page.Length - 1 do
        let damaged = page.Remove(cut, 1)

        for caret in [ 0; cut; damaged.Length ] do
            Cells.at damaged caret |> ignore
