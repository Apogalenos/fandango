module Fandango.Scene.Tests.RollTests

open Xunit
open Fandango.Scene

let private script =
    "let pl = Synths.brightPluck |> Tracker.voice\nlet ki = kick |> Tracker.voice\n\nlet page =\n    [ (b_3, pl, v51, ___), (hit, ki, ___, ___), (___, __, ___, ___)\n      (___, __, ___, vib 30.0<cent>), (___, __, ___, ___), (___, __, ___, ___)\n      (fs4, __, v29, ___), (hit, __, v16, ___), (___, __, ___, ___)\n      (off, __, ___, ___), (___, __, ___, ___), (___, __, ___, ___) ]\n    |> Tracker.rows 4<row/beat>\n\nlet lead = page |> Tracker.channel 1<ch>"

/// <summary>
/// The page of the script, open at a cell.
/// </summary>
/// <param name="row">The row, from nought.</param>
/// <param name="channel">The channel, from nought.</param>
/// <param name="column">The column.</param>
/// <returns>The page.</returns>
let private opened row channel column =
    Roll.at script (script.IndexOf "b_3") |> Option.get |> Roll.poked (Poke.Go(row, channel, column))

/// <summary>
/// The script once what stands on a page is written.
/// </summary>
/// <param name="roll">The page.</param>
/// <returns>The script.</returns>
let private written roll =
    match roll |> Roll.kept script with
    | None -> script
    | Some(put, _) -> script.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)

/// <summary>
/// The words of the open cell.
/// </summary>
/// <param name="roll">The page.</param>
/// <returns>The words, with commas between them.</returns>
let private says roll =
    [ Slot.Pitch; Slot.Voice; Slot.Volume; Slot.Effect ]
    |> List.map (fun column -> roll |> Roll.word roll.Row roll.Channel column)
    |> String.concat ", "

/// <summary>
/// A page opens at the cell, and in the column, that a character stands in.
/// </summary>
/// <param name="words">What to look for in the script.</param>
/// <param name="onward">How many characters further the hand is.</param>
/// <param name="row">The row that is to open.</param>
/// <param name="channel">The channel.</param>
/// <param name="column">The place of the column.</param>
[<Theory>]
[<InlineData("(b_3", 2, 0, 0, 0)>]
[<InlineData("pl, v51", 1, 0, 0, 1)>]
[<InlineData("v29", 1, 2, 0, 2)>]
[<InlineData("vib", 4, 1, 0, 3)>]
[<InlineData("), (hit, ki", 2, 0, 0, 0)>]
[<InlineData("(hit, __, v16", 1, 2, 1, 0)>]
[<InlineData("v16", 0, 2, 1, 2)>]
[<InlineData("      (fs4", 2, 2, 0, 0)>]
let ``a page opens where the hand is`` words onward row channel column =
    let roll = Roll.at script (script.IndexOf(string words) + onward) |> Option.get
    let columns = [ Slot.Pitch; Slot.Voice; Slot.Volume; Slot.Effect ]
    Assert.Equal((row, channel, columns[column]), (roll.Row, roll.Channel, roll.Column))
    Assert.Equal((4, 3), (Roll.rows roll, Roll.channels roll))
    Assert.Equal<string list>([ "lead"; "page"; "page" ], roll.Parts)
    Assert.Equal<string list>([ "pl"; "ki" ], roll.Voices)

/// <summary>
/// No page opens outside one, in a remark, or where the rows are not alike.
/// </summary>
[<Fact>]
let ``no page opens where there is none`` () =
    for words in [ "let pl"; "|> Tracker.rows"; "let lead"; "let page" ] do
        Assert.Equal(None, Roll.at script (script.IndexOf words))

    Assert.Equal(None, Roll.at "// (b_3, pl, v51, ___)" 5)
    Assert.Equal(None, Roll.at "[ (b_3, pl, v51, ___); (b_3, pl, v51, ___) ]" 5)
    Assert.Equal(None, Roll.at "[ (b_3, pl, v51, ___), (hit, ki, ___, ___)\n  (b_3, pl, v51, ___) ]" 5)
    Assert.Equal(None, Roll.at "" 0)

/// <summary>
/// A note, a voice and a volume hold until the channel says something else.
/// </summary>
[<Fact>]
let ``what a channel said goes on`` () =
    let roll = opened 0 0 Slot.Pitch
    Assert.Equal<bool list>([ true; true; true; false ], [ for row in 0..3 -> roll |> Roll.rings row 0 ])
    Assert.Equal<bool list>([ false; false; false; false ], [ for row in 0..3 -> roll |> Roll.rings row 1 ])
    Assert.Equal<int list>([ 51; 51; 29; 29 ], [ for row in 0..3 -> roll |> Roll.loudness row 0 ])
    Assert.Equal<int list>([ 64; 64; 16; 16 ], [ for row in 0..3 -> roll |> Roll.loudness row 1 ])
    Assert.Equal((Some "pl", None), (roll |> Roll.voice 3 0, roll |> Roll.voice 3 2))

/// <summary>
/// A key writes its note and leaves the rest of the cell. The same key again takes the note away, and it can be had back.
/// </summary>
[<Fact>]
let ``a note is written, taken away and had back`` () =
    let roll = opened 2 0 Slot.Pitch |> Roll.poked (Poke.Press 60)
    Assert.Equal(script.Replace("(fs4, __, v29, ___)", "(c_4, __, v29, ___)"), written roll)
    let empty = roll |> Roll.poked (Poke.Press 60)
    Assert.Equal("___, __, ___, ___", says empty)
    Assert.True(empty |> Roll.back 0)
    Assert.Equal("c_4, __, v29, ___", empty |> Roll.poked (Poke.Bring 0) |> says)
    let other = roll |> Roll.poked (Poke.Remove 1)
    Assert.Equal((1, "___, __, ___, ___"), (other.Channel, says other))
    Assert.Equal(written (opened 2 0 Slot.Pitch), script)

/// <summary>
/// A cell never says what the page refuses: a volume or an effect without a note, a slide from nothing, or a note without a voice.
/// </summary>
[<Fact>]
let ``a cell only says what the page takes`` () =
    Assert.Equal("off, pl, ___, ___", opened 0 0 Slot.Pitch |> Roll.poked Poke.Off |> says)
    Assert.Equal("___, pl, ___, ___", opened 0 0 Slot.Pitch |> Roll.poked (Poke.Remove 0) |> says)
    Assert.Equal("___, __, ___, ___", opened 1 1 Slot.Volume |> Roll.poked (Poke.Volume 30) |> says)
    Assert.Equal("off, __, ___, ___", opened 3 0 Slot.Effect |> Roll.poked (Poke.Effect "arp 3<semi>") |> says)
    Assert.Equal("fs4, __, ___, por", opened 2 0 Slot.Effect |> Roll.poked (Poke.Effect "por") |> says)
    Assert.Equal("fs4, __, v40, ___", opened 2 0 Slot.Effect |> Roll.poked (Poke.Effect "por") |> Roll.poked (Poke.Volume 40) |> says)
    Assert.Equal("b_3, pl, v51, ___", opened 0 0 Slot.Effect |> Roll.poked (Poke.Effect "por") |> says)
    Assert.Equal("c_4, pl, ___, ___", opened 1 2 Slot.Pitch |> Roll.poked (Poke.Press 60) |> says)
    Assert.Equal("hit, __, ___, ___", opened 1 1 Slot.Pitch |> Roll.poked Poke.Hit |> says)
    Assert.Equal("b_3, pl, v51, ___", opened 0 0 Slot.Voice |> Roll.erased |> says)
    Assert.Equal("___, pl, ___, ___", opened 0 0 Slot.Pitch |> Roll.poked Poke.Wipe |> says)

/// <summary>
/// A word of another length brings every channel in line again, and going back leaves the script as it was.
/// </summary>
[<Fact>]
let ``the columns of the script stay in line`` () =
    let roll = opened 2 0 Slot.Effect |> Roll.poked (Poke.Effect "arp 12<semi>")
    let lines = (written roll).Split '\n' |> Array.filter (fun line -> line.Contains "__, ")
    Assert.Equal(4, lines.Length)
    let starts line = [ for at, letter in Seq.indexed (string line) do if letter = '(' then at ]
    Assert.Single(lines |> Array.map starts |> Array.distinct) |> ignore
    let _, kept = roll |> Roll.kept script |> Option.get
    let back, _ = kept |> Roll.putBack |> Roll.kept (written roll) |> Option.get
    Assert.Equal(script, (written roll).Remove(back.Start, back.Gone).Insert(back.Start, back.Put))

/// <summary>
/// A key of the computer plays a note and opens the next row, up to the last one.
/// </summary>
[<Fact>]
let ``playing goes down the page`` () =
    let roll = opened 0 0 Slot.Pitch
    let after = [ 0; 4; 7; 12; 16 ] |> List.fold (fun roll key -> roll |> Roll.played key) { roll with Lowest = 3 }
    Assert.Equal<string list>([ "c_3"; "e_3"; "g_3"; "e_4" ], [ for row in 0..3 -> after |> Roll.word row 0 Slot.Pitch ])
    Assert.Equal(3, after.Row)
    let still = opened 0 0 Slot.Volume
    Assert.Equal(still, still |> Roll.played 0)

/// <summary>
/// The arrows go from column to column and from row to row, and stop at the ends. The next channel after the last is the first.
/// </summary>
[<Fact>]
let ``the hand goes over the page and not beyond it`` () =
    let at roll = roll.Row, roll.Channel, roll.Column
    Assert.Equal((0, 1, Slot.Pitch), opened 0 0 Slot.Effect |> Roll.stepped 1 0 |> at)
    Assert.Equal((0, 0, Slot.Pitch), opened 0 0 Slot.Pitch |> Roll.stepped -1 -1 |> at)
    Assert.Equal((3, 2, Slot.Effect), opened 3 2 Slot.Effect |> Roll.stepped 1 1 |> at)
    Assert.Equal((1, 0, Slot.Volume), opened 1 2 Slot.Volume |> Roll.beyond 1 |> at)
    Assert.Equal((1, 2, Slot.Volume), opened 1 0 Slot.Volume |> Roll.beyond -1 |> at)

/// <summary>
/// The next voice, volume and effect are had without a pointer.
/// </summary>
[<Fact>]
let ``a column turns to its next word`` () =
    Assert.Equal("b_3, ki, v51, ___", opened 0 0 Slot.Voice |> Roll.turned false 1 |> says)
    Assert.Equal("b_3, pl, v55, ___", opened 0 0 Slot.Volume |> Roll.turned false 1 |> says)
    Assert.Equal("b_3, pl, v50, ___", opened 0 0 Slot.Volume |> Roll.turned true -1 |> says)
    Assert.Equal("b_3, pl, v51, arp 3<semi>", opened 0 0 Slot.Effect |> Roll.turned false 1 |> says)
    Assert.Equal("b_3, pl, v51, ___", opened 0 0 Slot.Effect |> Roll.turned false -1 |> says)

/// <summary>
/// A damaged page opens nothing, or something that is written back as it is.
/// </summary>
[<Fact>]
let ``a damaged page opens nothing or can still be read`` () =
    let from = script.IndexOf "[ (b_3"

    for at in from .. from + 160 do
        for damaged in [ script.Remove(at, 1); script.Insert(at, script[at].ToString()) ] do
            match Roll.at damaged (from + 20) with
            | None -> ()
            | Some roll ->
                Assert.Equal(roll.Written, damaged.Substring(roll.From, roll.Written.Length))
                Assert.Equal(None, roll |> Roll.kept damaged)
                let from, count = Roll.span roll
                Assert.Equal(('(', ')'), (damaged[from], damaged[from + count - 1]))
