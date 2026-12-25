namespace Fandango.Scene

open System
open Fandango.Reading

/// <summary>
/// The texts of music known when the next signs are guessed.
/// </summary>
type Heard =
    {
        /// The other texts of the same writing in the script.
        Own: string list
        /// The texts of the same writing in the example songs.
        Others: string list
    }

/// <summary>
/// What was heard, counted once for every guess in a text.
/// </summary>
type private Counted =
    {
        /// The signs in this script's other texts.
        Signs: string list
        /// The signs in the example songs.
        Taught: string list
        /// How often each run of two or three signs stands in this script's other texts.
        Runs: Map<string list, int>
        /// How often each run of two or three signs stands in the example songs.
        TaughtRuns: Map<string list, int>
        /// How often each place of a bar holds a rest, from nought to one, over all the texts.
        Rests: Map<int, float>
    }

module Tunes =

    /// <summary>
    /// The bars of a text, each its signs.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>The bars. The last may be unfinished or empty.</returns>
    /// <example><code>"a1 . | c2 e2" |> Tunes.barred</code></example>
    let barred text =
        (string text).Split '|'
        |> Array.map (fun bar -> bar.Split([| ' '; '\t' |], StringSplitOptions.RemoveEmptyEntries) |> Array.toList)
        |> Array.toList

    /// <summary>
    /// The number found most often. The larger one, when two are found as often.
    /// </summary>
    /// <param name="usual">The answer when there is none.</param>
    /// <param name="counts">The numbers.</param>
    /// <returns>The number.</returns>
    let private commonest usual counts =
        match counts with
        | [] -> usual
        | _ -> counts |> List.countBy id |> List.maxBy (fun (count, times) -> times, count) |> fst

    /// <summary>
    /// The height of a note sign, in semitones.
    /// </summary>
    /// <param name="sign">The sign.</param>
    /// <returns>The height, or nothing for a rest or a hit.</returns>
    let private height sign =
        let sign = string sign

        match sign |> Seq.tryHead, sign |> Seq.tryFindIndex Char.IsDigit with
        | Some letter, Some digit when letter >= 'a' && letter <= 'g' ->
            let step = [ 9; 11; 0; 2; 4; 5; 7 ][int letter - int 'a']

            let bent =
                match sign.Substring(1, digit - 1) with
                | "s" -> 1
                | "b" -> -1
                | _ -> 0

            Some(12 * (int sign[digit] - int '0') + step + bent)
        | _ -> None

    /// <summary>
    /// The sign without the marks of loudness after it.
    /// </summary>
    /// <param name="sign">The sign.</param>
    /// <returns>The plain sign.</returns>
    let private plain sign = (string sign).TrimEnd('!', '^', '~')

    /// <summary>
    /// The runs of two and of three signs in lines of signs, counted.
    /// </summary>
    /// <param name="lines">The lines.</param>
    /// <returns>The counts.</returns>
    let private runs lines =
        lines
        |> List.collect (fun line -> List.windowed 2 line @ List.windowed 3 line)
        |> List.countBy id
        |> Map.ofList

    /// <summary>
    /// What was heard, counted.
    /// </summary>
    /// <param name="heard">The texts known. A text of rests alone is left out.</param>
    /// <returns>The counts.</returns>
    let private counted heard =
        let sounding texts =
            texts
            |> List.map (barred >> List.map (List.map plain))
            |> List.filter (List.concat >> List.exists ((<>) "."))

        let own, others = sounding heard.Own, sounding heard.Others

        { Signs = own |> List.collect List.concat
          Taught = others |> List.collect List.concat
          Runs = own |> List.map List.concat |> runs
          TaughtRuns = others |> List.map List.concat |> runs
          Rests =
            own @ others
            |> List.concat
            |> List.collect List.indexed
            |> List.groupBy fst
            |> List.map (fun (index, found) ->
                index, found |> List.averageBy (fun (_, sign) -> match sign with "." -> 1.0 | _ -> 0.0))
            |> Map.ofList }

    /// <summary>
    /// The signs that may come next in a bar, the likeliest first.
    /// </summary>
    /// <param name="heard">What was heard.</param>
    /// <param name="finished">The finished bars of this text.</param>
    /// <param name="bar">The signs of the bar so far.</param>
    /// <returns>The signs.</returns>
    /// <remarks>
    /// A sign counts for what followed the same signs elsewhere, for a rest where the bar before rests, for lying near the
    /// last note, and for a pitch the script already uses.
    /// </remarks>
    let private likely heard finished bar =
        let here = List.concat finished @ bar |> List.map plain
        let mine = runs [ here ]
        let own = here @ heard.Signs

        let pool =
            let known =
                match own |> List.distinct |> List.length with
                | few when few < 5 -> own @ heard.Taught
                | _ -> own

            List.distinct known

        let last = here |> List.rev |> List.tryPick height
        let classes = own |> List.choose height |> List.map (fun high -> high % 12) |> Set.ofList
        let index = List.length bar

        let follows width sign counts =
            match List.length here >= width with
            | false -> 0.0
            | true ->
                counts
                |> Map.tryFind (List.skip (List.length here - width) here @ [ sign ])
                |> Option.defaultValue 0
                |> float

        let before = finished |> List.tryLast |> Option.bind (List.tryItem index) |> Option.map plain
        let resting = heard.Rests |> Map.tryFind index |> Option.defaultValue 0.3

        let score sign =
            let habit =
                3.0 * (follows 2 sign mine + follows 2 sign heard.Runs)
                + follows 1 sign mine
                + follows 1 sign heard.Runs
                + follows 2 sign heard.TaughtRuns
                + 0.3 * follows 1 sign heard.TaughtRuns
                |> min 9.0

            let shape =
                match before, sign = "." with
                | None, true -> 24.0 * (resting - 0.5)
                | None, false -> 0.0
                | Some there, rest when (there = ".") = rest -> 5.0
                | Some _, _ -> -5.0

            let near =
                match Option.map2 (fun high low -> abs (high - low)) (height sign) last with
                | Some 0 -> -2.0
                | Some apart -> -0.35 * float apart
                | None -> 0.0

            let inKey =
                match height sign with
                | Some high when Set.isEmpty classes || Set.contains (high % 12) classes -> 2.0
                | Some _ -> -3.0
                | None -> 0.0

            habit + shape + near + inKey

        pool |> List.sortByDescending score

    /// <summary>
    /// The rest of a bar, sign after sign.
    /// </summary>
    /// <param name="heard">The texts known.</param>
    /// <param name="size">How many signs the bar holds.</param>
    /// <param name="finished">The finished bars.</param>
    /// <param name="bar">The signs so far.</param>
    /// <returns>The whole bar.</returns>
    [<TailCall>]
    let rec private filled heard size finished bar =
        match List.length bar >= size, lazy (likely heard finished bar |> List.tryHead) with
        | true, _ -> bar
        | false, next ->
            match next.Value with
            | None -> bar
            | Some sign -> filled heard size finished (bar @ [ sign ])

    /// <summary>
    /// What may be written next inside a text of music, the likeliest first.
    /// </summary>
    /// <param name="writing">Notes or hits.</param>
    /// <param name="heard">The texts known.</param>
    /// <param name="shut">Whether the closing quote is already written after the caret.</param>
    /// <param name="inside">The text from its opening quote to the caret.</param>
    /// <returns>How many characters before the caret each replaces, and what is written.</returns>
    /// <remarks>The rest of the bar comes first, then single signs. A full bar offers another bar, or the end of the text once it is as long as the others.</remarks>
    /// <example><code>"a1 . " |> Tunes.next NoteText { Own = []; Others = [ "a1 . c2 e2" ] } false</code></example>
    let next writing heard shut inside =
        let inside = string inside

        let reads text =
            match writing with
            | NoteText -> NotesReader.read text |> Result.isOk
            | HitText -> HitsReader.read text |> Result.isOk

        let spaced = inside = "" || Char.IsWhiteSpace inside[String.length inside - 1] || inside.EndsWith '|'
        let bars = barred inside
        let finished = bars |> List.truncate (List.length bars - 1)
        let bar = List.last bars

        let partial =
            match spaced, List.tryLast bar with
            | false, Some sign when not (reads sign) -> sign
            | _ -> ""

        let whole =
            match partial with
            | "" -> bar
            | _ -> List.truncate (List.length bar - 1) bar

        let texts = heard.Own @ heard.Others |> List.map barred
        let known = counted heard

        let size =
            match finished with
            | [] ->
                let usual lines = lines |> List.collect (barred >> List.map List.length) |> List.filter ((<) 1)

                match usual heard.Own with
                | [] -> usual heard.Others |> commonest 4
                | own -> commonest 4 own
            | _ -> finished |> List.last |> List.length |> max 1

        let long = texts |> List.map List.length |> commonest 4 |> max 1

        let gap =
            match spaced, partial with
            | true, _ -> ""
            | false, "" -> " "
            | false, _ -> ""

        let another () =
            let lead =
                match inside.EndsWith ' ' with
                | true -> "| "
                | false -> " | "

            0, lead + String.concat " " (filled known size (finished @ [ whole ]) [])

        let close =
            match shut with
            | true -> []
            | false -> [ 0, "\"" ]

        let written signs = String.length partial, gap + String.concat " " signs

        let offered =
            match List.length whole >= size && partial = "", List.length bars >= long with
            | true, true -> close @ [ another () ]
            | true, false -> another () :: close
            | false, _ ->
                let begun = likely known finished whole |> List.filter (fun sign -> sign.StartsWith partial)

                let ahead =
                    begun
                    |> List.truncate 1
                    |> List.map (fun sign -> filled known size finished (whole @ [ sign ]) |> List.skip (List.length whole) |> written)

                ahead @ (begun |> List.truncate 4 |> List.map (List.singleton >> written))

        offered
        |> List.distinct
        |> List.filter (fun (dropped, added) ->
            let text = inside.Substring(0, String.length inside - dropped) + added
            text.TrimEnd '"' |> reads)
