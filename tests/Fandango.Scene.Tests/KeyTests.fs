module Fandango.Scene.Tests.KeyTests

open Xunit
open Fandango.Scene

/// <summary>
/// The keyboard of the note at the place a script marks with a caret sign, and the script without it.
/// </summary>
/// <param name="marked">The script, with the sign ‸.</param>
/// <returns>The script, and the keyboard or nothing.</returns>
let private found marked =
    let marked = string marked
    let script = marked.Replace("‸", "")
    script, Key.at script (marked.IndexOf '‸')

/// <summary>
/// A script once a keyboard is done with it.
/// </summary>
/// <param name="gesture">What the hand does.</param>
/// <param name="marked">The script, with the sign ‸.</param>
/// <returns>The script.</returns>
let private after gesture marked =
    let script, key = found marked

    match key |> Option.get |> gesture |> Key.kept script with
    | None -> script
    | Some(put, _) -> script.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)

/// <summary>
/// The keyboard opens on a note wherever it is clicked, and says which one of its bar it is.
/// </summary>
[<Fact>]
let ``a note is found wherever it is clicked`` () =
    let script = "let bass = \"a1 . fs2!~ e2 | g1 :4\" |> Notes.on Synths.tightBass"
    let from = script.IndexOf "fs2"

    for at in from .. from + 5 do
        let key = Key.at script at |> Option.get
        Assert.Equal((from, "fs2!~", "bass · note 3 of 4", "bass", 1), (key.From, key.Written, key.Title, key.Part, key.Times))
        Assert.Equal(Some { Number = 42; Accented = true; Held = 1 }, key.Stands)

    let again = Key.at script (script.IndexOf "g1") |> Option.get
    Assert.Equal(("bass · note 1 of 1", 4), (again.Title, again.Times))
    Assert.Equal("Played 4 times in this text", Key.told again)

/// <summary>
/// A note of a bar that is played again counts every time it is heard.
/// </summary>
[<Fact>]
let ``a bar that is said again counts its notes again`` () =
    let _, key = found "\"a‸1 c2 | % | %\""
    Assert.Equal(3, (Option.get key).Times)

/// <summary>
/// Nothing opens where no text of notes can be read.
/// </summary>
/// <param name="marked">The script, with a caret sign.</param>
[<Theory>]
[<InlineData("let a = \"x . ‸x .\"")>]
[<InlineData("let a = \"3‸0 40 50\"")>]
[<InlineData("let a = \". ‸. .\"")>]
[<InlineData("let a = \"a‸1 h2\"")>]
[<InlineData("let a = \"a1  ‸  c2\"")>]
[<InlineData("let a = \"a1 c2 ‸:4\"")>]
[<InlineData("let a = \"a1‸")>]
[<InlineData("let a‸1 = \"a1\"")>]
[<InlineData("// \"a‸1 c2\"")>]
[<InlineData("(* \"a‸1 c2\" *)")>]
[<InlineData("\"\"‸")>]
[<InlineData("‸")>]
let ``no keyboard opens on what is not a note`` marked =
    Assert.Equal(None, found marked |> snd)

/// <summary>
/// Another key takes the place of the note and keeps its marks. The rest of the script is untouched.
/// </summary>
[<Fact>]
let ``another key is written with the marks of the note`` () =
    Assert.Equal("let a = \"a1 c2!~~ e2\" // \"c2\"", "let a = \"a1 g‸1!~~ e2\" // \"c2\"" |> after (Key.touched (Press 36)))
    Assert.Equal("\"cs3 .\"", "\"c‸3 .\"" |> after (Key.stepped 1))
    Assert.Equal("\"b2 .\"", "\"c‸3 .\"" |> after (Key.stepped -1))
    Assert.Equal("\"c4 .\"", "\"c‸3 .\"" |> after (Key.stepped 12))

/// <summary>
/// Black keys are flats where the text writes flats, and sharps elsewhere.
/// </summary>
[<Fact>]
let ``black keys are spelt as the text spells them`` () =
    Assert.Equal("\"eb3 bb2\"", "\"d‸3 bb2\"" |> after (Key.stepped 1))
    Assert.Equal("\"ab3 c2\"", "\"b‸b3 c2\"" |> after (Key.stepped -2))
    Assert.Equal("\"ds3 fs2\"", "\"d‸3 fs2\"" |> after (Key.stepped 1))
    Assert.Equal("\"ds3 b2\"", "\"d‸3 b2\"" |> after (Key.stepped 1))

/// <summary>
/// The marks are set and taken off, and a note becomes a rest and a rest a note.
/// </summary>
[<Fact>]
let ``accent, hold and rest are set and taken off`` () =
    Assert.Equal("\"a1! c2\"", "\"a‸1 c2\"" |> after (Key.touched Accent))
    Assert.Equal("\"a1~ c2\"", "\"a‸1~! c2\"" |> after (Key.touched Accent))
    Assert.Equal("\"a1~~ .\"", "\"a‸1~ .\"" |> after (Key.touched Longer))
    Assert.Equal("\"a1 .\"", "\"a‸1~ .\"" |> after (Key.touched Shorter))
    Assert.Equal("\"a1 .\"", "\"a‸1 .\"" |> after (Key.touched Shorter))
    Assert.Equal("\". c2\"", "\"a‸1! c2\"" |> after (Key.touched Rest))
    Assert.Equal("\"a1! c2\"", "\"a‸1! c2\"" |> after (Key.touched Rest >> Key.touched Rest >> Key.touched Accent))
    Assert.Equal("\"a1 a1 c2\"", "\"a1 ‸. c2\"" |> after (Key.touched Rest))
    Assert.Equal("\"a1 g1 c2\"", "\"a1 ‸. c2\"" |> after (Key.touched (Press 31)))
    Assert.Equal("\"a1 . c2\"", "\"a1 ‸. c2\"" |> after (Key.touched Accent))

/// <summary>
/// In a chord only the note that is pointed at changes, and it cannot be a rest.
/// </summary>
[<Fact>]
let ``one note of a chord is changed alone`` () =
    Assert.Equal("\"a3+d4+e4 .\"", "\"a3+c‸4+e4 .\"" |> after (Key.touched (Press 62)))
    Assert.Equal("\"b3+c4+e4 .\"", "\"‸a3+c4+e4 .\"" |> after (Key.touched (Press 59)))
    Assert.Equal("\"a3+c4+f4 .\"", "\"a3+c4+e4‸ .\"" |> after (Key.touched (Press 65)))
    Assert.Equal("\"a3+c4+e4 .\"", "\"a3+c‸4+e4 .\"" |> after (Key.touched Rest))

/// <summary>
/// Opened and left, or put back, a note is written as it was, whatever way it was spelt.
/// </summary>
/// <param name="marked">The script, with a caret sign.</param>
[<Theory>]
[<InlineData("\"a‸1^ c2\"")>]
[<InlineData("\"a‸1~!~ c2\"")>]
[<InlineData("\"b‸b1 fs2\"")>]
[<InlineData("\"a1 ‸. c2\"")>]
let ``a note put back is written as it was`` marked =
    let script, key = found marked
    Assert.Equal(None, key |> Option.get |> Key.kept script)
    let put, moved = key |> Option.get |> Key.stepped 1 |> Key.stepped 1 |> Key.kept script |> Option.get
    let changed = script.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
    let back, home = moved |> Key.putBack |> Key.kept changed |> Option.get
    Assert.Equal(script, changed.Remove(back.Start, back.Gone).Insert(back.Start, back.Put))
    Assert.Equal((Option.get key).Stands, home.Stands)

/// <summary>
/// Every key in sight, touched in its middle, is written, and found again it is the same key.
/// </summary>
[<Fact>]
let ``every key that is seen can be touched and is read back as itself`` () =
    for lowest in 0..8 do
        let _, key = found "\"c‸4 .\""
        let key = { Option.get key with Lowest = lowest }

        for number, black, middle in Key.sight key do
            let down =
                match black with
                | true -> 0.3
                | false -> 0.9

            Assert.Equal(Some number, key |> Key.under middle down)
            let written = "\"c‸4 .\"" |> after (Key.touched (Press number))
            Assert.Equal(Some number, Key.at written 1 |> Option.bind _.Stands |> Option.map _.Number)

/// <summary>
/// The keyboard stays inside the notes a script can name, and a key that is chosen is always in sight.
/// </summary>
[<Fact>]
let ``the keyboard ends where the notes end`` () =
    let _, key = found "\"c‸4 .\""
    let key = Option.get key

    for steps in -60 .. 7 .. 80 do
        let moved = key |> Key.stepped steps
        let number = (Option.get moved.Stands).Number
        Assert.InRange(number, 12, 127)
        Assert.Contains(number, moved |> Key.sight |> List.map (fun (number, _, _) -> number))

    Assert.Equal(None, key |> Key.under -0.1 0.5)
    Assert.Equal(None, key |> Key.under 14.1 0.5)
    Assert.Equal(None, key |> Key.under 3.0 1.1)
    Assert.Equal(0, (List.replicate 20 Lower |> List.fold (fun key touch -> Key.touched touch key) key).Lowest)
    Assert.Equal(8, (List.replicate 20 Higher |> List.fold (fun key touch -> Key.touched touch key) key).Lowest)

/// <summary>
/// A script damaged by one character never throws, and a script that has changed under the keyboard is not written in.
/// </summary>
[<Fact>]
let ``damaged scripts open nothing or something that can be read`` () =
    let script = "let bass = \"a1!~ . fs2+c3 | % | bb1 :4\" |> Notes.on Synths.tightBass"

    for place in 0 .. String.length script - 1 do
        for damaged in [ script.Remove(place, 1); script.Insert(place, string script[place]); script.Remove(place, 1).Insert(place, "\"") ] do
            for at in 0 .. String.length damaged do
                Key.at damaged at |> Option.iter (fun key -> Assert.Equal(key.Written, damaged.Substring(key.From, Key.length key)))

    let key = Key.at script 13 |> Option.get |> Key.stepped 2
    Assert.Equal(None, key |> Key.kept (" " + script))
    Assert.Equal(None, key |> Key.kept "")

let private page =
    "let page =\n    [ (b_3, pl, v51, ___), (b_1, ac, ___, ___), (hit, ki, ___, ___)\n      (fs4, __, v29, arp 3<semi>), (___, __, ___, ___), (___, __, ___, ___)\n      (off, __, ___, ___), (cut, __, ___, ___), (hit, __, v16, ___) ]\n    |> Tracker.rows 4<row/beat>\n\nlet lead volume = page |> Tracker.channel 1<ch> |> Part.volume volume"

/// <summary>
/// The page with one of its signs marked, once a keyboard is done with it.
/// </summary>
/// <param name="cell">The cell as it is written.</param>
/// <param name="gesture">What the hand does.</param>
/// <param name="becomes">What the cell is to say then.</param>
let private rewrites cell gesture becomes =
    let place = page.IndexOf(string cell)
    let marked = page.Insert(place + 2, "‸")
    Assert.Equal(page.Remove(place, String.length cell).Insert(place, becomes), marked |> after gesture)

/// <summary>
/// The keyboard opens on the note column of a tracker page, wherever in the note it is clicked, and says the part and the row.
/// </summary>
[<Fact>]
let ``a note of a tracker page is found wherever it is clicked`` () =
    let from = page.IndexOf "fs4"

    for at in from .. from + 3 do
        let key = Key.at page at |> Option.get
        Assert.Equal((from, "fs4", "lead · row 2 of 3", "lead"), (key.From, key.Written, key.Title, key.Part))
        Assert.Equal(Some 66, key.Stands |> Option.map _.Number)

    let low = Key.at page (page.IndexOf "b_1") |> Option.get
    Assert.Equal(("page · row 1 of 3", Some 35), (low.Title, low.Stands |> Option.map _.Number))

/// <summary>
/// A note is written as wide as it was, so that the columns stay in line.
/// </summary>
[<Fact>]
let ``a note of a tracker page is written in the way of the page`` () =
    rewrites "(b_3, pl, v51, ___)" (Key.stepped 1) "(c_4, pl, v51, ___)"
    rewrites "(b_3, pl, v51, ___)" (Key.stepped -1) "(as3, pl, v51, ___)"
    rewrites "(fs4, __, v29, arp 3<semi>)" (Key.touched (Press 67)) "(g_4, __, v29, arp 3<semi>)"

/// <summary>
/// An empty field and an ended note take a note, and a note that is ended keeps neither its volume nor its effect.
/// </summary>
[<Fact>]
let ``a tracker page takes a note where there was none and an end where there was one`` () =
    rewrites "(off, __, ___, ___)" (Key.touched (Press 60)) "(c_4, __, ___, ___)"
    rewrites "(cut, __, ___, ___)" (Key.touched (Press 60)) "(c_4, __, ___, ___)"
    rewrites "(b_3, pl, v51, ___)" (Key.touched Rest) "(off, pl, ___, ___)"
    rewrites "(fs4, __, v29, arp 3<semi>)" (Key.touched Rest) "(off, __, ___, ___        )"
    rewrites "(b_3, pl, v51, ___)" (Key.touched Clear) "(___, pl, ___, ___)"
    rewrites "(b_3, pl, v51, ___)" (Key.tapped 59) "(___, pl, ___, ___)"
    rewrites "(b_3, pl, v51, ___)" (Key.tapped 60) "(c_4, pl, v51, ___)"
    rewrites "(b_3, pl, v51, ___)" (Key.touched Clear >> Key.touched Clear) "(b_3, pl, v51, ___)"
    rewrites "(off, __, ___, ___)" (Key.touched Clear) "(___, __, ___, ___)"
    let gap = page.IndexOf "(___, __, ___, ___)"
    let marked = page.Insert(gap + 1, "‸")
    Assert.Equal(page.Remove(gap + 1, 3).Insert(gap + 1, "b_1"), marked |> after (Key.touched Clear))
    Assert.Equal(page.Remove(gap + 1, 3).Insert(gap + 1, "off"), marked |> after (Key.touched Rest))

/// <summary>
/// A cell has no sign for an accent or a longer note, so neither is taken.
/// </summary>
[<Fact>]
let ``a cell takes no accent and no longer note`` () =
    for touch in [ Accent; Longer; Shorter ] do
        rewrites "(b_3, pl, v51, ___)" (Key.touched touch) "(b_3, pl, v51, ___)"

/// <summary>
/// A note that was ended and is put back has its volume and its effect again.
/// </summary>
[<Fact>]
let ``a cell put back is written as it was`` () =
    let key = Key.at page (page.IndexOf "fs4") |> Option.get |> Key.touched Rest
    let put, ended = key |> Key.kept page |> Option.get
    let changed = page.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
    let back, _ = ended |> Key.putBack |> Key.kept changed |> Option.get
    Assert.Equal(page, changed.Remove(back.Start, back.Gone).Insert(back.Start, back.Put))

/// <summary>
/// No keyboard opens on a hit, on another column, in a channel without notes, or in a remark.
/// </summary>
[<Fact>]
let ``only the notes of a tracker page open a keyboard`` () =
    for sign in [ "hit"; "pl,"; "v51"; "arp"; "ac,"; "Tracker.rows" ] do
        Assert.Equal(None, Key.at page (page.IndexOf sign + 1))

    let last = page.IndexOf("(___, __, ___, ___)\n") + 2
    Assert.Equal(None, Key.at page last)
    Assert.Equal(None, found "// (b‸_3, pl, v51, ___)" |> snd)
    Assert.Equal(None, found "(* (b‸_3, pl, v51, ___) *)" |> snd)

/// <summary>
/// Every note a keyboard can write in a cell is read back as the same key.
/// </summary>
[<Fact>]
let ``every note written in a cell is read back as itself`` () =
    let at = page.IndexOf "b_3"

    for number in 12..127 do
        let marked = page.Insert(at, "‸")
        let written = marked |> after (Key.touched (Press number))
        Assert.Equal(Some number, Key.at written at |> Option.bind _.Stands |> Option.map _.Number)

/// <summary>
/// With the whole chord under the hand a key goes down beside the others and comes up again, and the last one stays.
/// </summary>
[<Fact>]
let ``a chord is built with several keys down`` () =
    let chord = Key.touched Chord
    Assert.Equal("\"a3+c4+e4+g4 .\"", "\"a3+c‸4+e4 .\"" |> after (chord >> Key.touched (Press 67)))
    Assert.Equal("\"a3+e4 .\"", "\"a3+c‸4+e4 .\"" |> after (chord >> Key.touched (Press 60)))
    Assert.Equal("\"c4+e4 .\"", "\"a3+c‸4+e4 .\"" |> after (chord >> Key.touched (Press 57)))
    Assert.Equal("\"a1+c2 .\"", "\"a‸1 .\"" |> after (chord >> Key.touched (Press 36)))
    Assert.Equal("\"a1 .\"", "\"a‸1 .\"" |> after (chord >> Key.touched (Press 33)))
    Assert.Equal("\"a3~+c4~ .\"", "\"a3+c‸4 .\"" |> after (chord >> Key.touched Longer))
    Assert.Equal("\"e4+c4^ .\"", "\"e‸4+c4^ .\"" |> after (chord >> Key.touched (Press 67) >> Key.putBack))
    let _, key = found "\"a3+c‸4+e4 .\""
    Assert.Equal<int list>([ 57; 64 ], key |> Option.get |> Key.beneath)

/// <summary>
/// A note that the text plays several times changes everywhere, or in the bar that was opened alone, and then what was written out can be put back.
/// </summary>
[<Fact>]
let ``a note that is repeated changes everywhere or in one place`` () =
    Assert.Equal("\". e1 :2 | %\"", "\". a‸1 :2 | %\"" |> after (Key.touched (Press 28)))
    let script, key = found "let a = \". a‸1 :2 | % | c2\""
    let put, key = key |> Option.get |> Key.touched Single |> Key.touched (Press 28) |> Key.kept script |> Option.get
    let next = script.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
    Assert.Equal("let a = \". e1 . a1 | . a1 :2 | c2\"", next)
    Assert.Equal("e1", next.Substring(key.From, Key.length key))
    let put, key = key |> Key.touched (Press 31) |> Key.kept next |> Option.get
    let third = next.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)
    Assert.Equal("let a = \". g1 . a1 | . a1 :2 | c2\"", third)
    let put, key = key |> Key.putBack |> Key.kept third |> Option.get
    Assert.Equal(script, third.Remove(put.Start, put.Gone).Insert(put.Start, put.Put))
    Assert.Equal("a1", script.Substring(key.From, Key.length key))
    Assert.False(found "\"a‸1 c2\"" |> snd |> Option.get |> Key.takes Single)
