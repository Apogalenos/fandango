namespace Fandango.Scene

open System
open System.Text.RegularExpressions

module Verse =

    let private worded = Regex @"\S+"

    let private times = Regex @"^:(\d+)$"

    /// <summary>
    /// The words of a bar, apart from its repeat.
    /// </summary>
    /// <param name="bar">The bar as it is written.</param>
    /// <returns>The words, and how many times they are played.</returns>
    let private split bar =
        let words = worded.Matches(string bar) |> Seq.map _.Value |> List.ofSeq

        match words |> List.tryLast |> Option.map times.Match with
        | Some repeat when repeat.Success -> words |> List.take (List.length words - 1), int repeat.Groups[1].Value
        | Some _
        | None -> words, 1

    /// <summary>
    /// A bar with other words in it, and with the spaces around them as they were.
    /// </summary>
    /// <param name="words">The words.</param>
    /// <param name="bar">The bar as it is written.</param>
    /// <returns>The bar.</returns>
    let private filled words bar =
        let bar = string bar
        let inner = bar.Trim()
        bar.Replace(inner, String.concat " " words)

    /// <summary>
    /// The bar that says what a bar plays: itself, or the one before it when it says the same again.
    /// </summary>
    /// <param name="bars">The bars as they are written.</param>
    /// <param name="bar">The bar, from nought.</param>
    /// <returns>The bar, from nought.</returns>
    let rec private source bars bar =
        match bar > 0 && (List.item bar bars |> string).Trim() = "%" with
        | true -> source bars (bar - 1)
        | false -> bar

    /// <summary>
    /// The bars of a text.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>The bars as they are written.</returns>
    let private barsOf text = (string text).Split '|' |> List.ofArray

    /// <summary>
    /// The text with one bar written out and changed, while every other bar plays what it played.
    /// </summary>
    /// <param name="bar">The bar, from nought.</param>
    /// <param name="change">What becomes of its words, given how many times they are played. It gives the words back with their repeat.</param>
    /// <param name="text">The text.</param>
    /// <returns>The text.</returns>
    let private parted bar change text =
        let bars = barsOf text
        let said = bars |> List.item (source bars bar)

        bars
        |> List.mapi (fun index written ->
            match index - bar, written.Trim() with
            | 0, _ -> written |> filled (split said |> change)
            | 1, "%" -> written |> filled [ said.Trim() ]
            | _, _ -> written)
        |> String.concat "|"

    /// <summary>
    /// The text with one step of one bar changed, and no other: a repeat it is in is written out, and so is the bar when it was the same again.
    /// </summary>
    /// <param name="bar">The bar, from nought.</param>
    /// <param name="step">The step of the bar as it is played, from nought.</param>
    /// <param name="word">What the step says then.</param>
    /// <param name="text">The text.</param>
    /// <returns>The text.</returns>
    /// <example><code>"x . :2 | %" |> Verse.alone 1 2 "."</code></example>
    let alone bar step word text =
        text |> parted bar (fun (words, times) -> words |> List.replicate times |> List.concat |> List.updateAt step word)

    /// <summary>
    /// The text with the words of a bar changed wherever they are played.
    /// </summary>
    /// <param name="only">Whether only this bar changes, and not the others that say the same.</param>
    /// <param name="bar">The bar, from nought.</param>
    /// <param name="change">What becomes of its words.</param>
    /// <param name="text">The text.</param>
    /// <returns>The text.</returns>
    /// <example><code>"x x | %" |> Verse.barred false 1 (List.collect (fun word -> [ word; "." ]))</code></example>
    let barred only bar change text =
        let changed (words, times) =
            match times with
            | 1 -> change words
            | some -> change words @ [ $":{some}" ]

        let bars = barsOf text

        match only with
        | true -> text |> parted bar changed
        | false ->
            let bar = source bars bar
            bars |> List.mapi (fun index written -> if index = bar then written |> filled (split written |> changed) else written) |> String.concat "|"

    /// <summary>
    /// The words a bar plays, once, without their repeat.
    /// </summary>
    /// <param name="bar">The bar, from nought.</param>
    /// <param name="text">The text.</param>
    /// <returns>The words.</returns>
    /// <example><code>"x . :2 | %" |> Verse.words 1</code></example>
    let words bar text =
        let bars = barsOf text
        bars |> List.item (source bars bar) |> split |> fst

    /// <summary>
    /// The quoted text a character of a script stands in.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>Where the text begins, after its quotation mark, and the text. Nothing outside a text, and in a remark.</returns>
    /// <example><code>12 |> Verse.at "let bass = \"a1 . c2 e2\""</code></example>
    let at text character =
        let text = string text
        let begins = 1 + text.LastIndexOf('\n', max 0 (min character (String.length text) - 1))
        let line = text.Substring(begins).Split('\n')[0]

        line
        |> Syntax.runs
        |> List.tryPick (fun (from, count, word) ->
            match word with
            | Quoted when count >= 2 && line[from + count - 1] = '"' && begins + from < character && character < begins + from + count ->
                Some(begins + from + 1, line.Substring(from + 1, count - 2))
            | Quoted
            | Remark
            | Keyword
            | Number
            | Owner -> None)
        |> Option.filter (fun (from, _) -> not (Fader.remarked text from))

    /// <summary>
    /// What is to be replaced for one text to become another: as little as can be.
    /// </summary>
    /// <param name="from">Where the text begins in the script.</param>
    /// <param name="before">The text as it is written.</param>
    /// <param name="after">The text as it is to be.</param>
    /// <returns>The replacement, or nothing when they are the same.</returns>
    /// <example><code>Verse.replaced 11 "x . x ." "x . . ."</code></example>
    let replaced from before after =
        let same = Seq.zip before after |> Seq.takeWhile (fun (one, other) -> one = other) |> Seq.length
        let room = min (String.length before) (String.length after) - same
        let tail = Seq.zip (Seq.rev before) (Seq.rev after) |> Seq.truncate room |> Seq.takeWhile (fun (one, other) -> one = other) |> Seq.length

        match before = after with
        | true -> None
        | false ->
            Some
                { Start = from + same
                  Gone = String.length before - same - tail
                  Put = after.Substring(same, String.length after - same - tail) }
