namespace Fandango.Scene

open System
open System.Text.RegularExpressions
open Fonia

/// <summary>
/// What a curve is of.
/// </summary>
type Bend =
    | Loudness
    | Passing of cutoff: float option
    | Movement of rises: bool list

/// <summary>
/// A point of a curve that a hand takes hold of, with the numbers it changes by going across and by going up.
/// </summary>
type Knob =
    {
        /// Which number goes across, if one does.
        Across: int option
        /// Which number goes up, if one does.
        Up: int option
    }

/// <summary>
/// Some numbers of a script that make a curve together, while they are held in the hand.
/// </summary>
type Curve =
    {
        /// The character it starts at, from nought.
        From: int
        /// How many characters it takes.
        Long: int
        /// What it is of.
        Bend: Bend
        /// Its numbers, in the order the curve needs them.
        Numbers: Fader list
        /// Which of its points is held.
        Held: int
        /// How many bars the page of a movement holds.
        Room: float
        /// The name it is written under, and what it is.
        Title: string
        /// That name alone, or an empty text.
        Part: string
    }

module Curve =

    let private number = @"-?\d+(?:\.\d+)?"

    let private loudness =
        Regex $@"\{{\s*Attack\s*=\s*(?<n>{number})<s>\s*[;\n]\s*Decay\s*=\s*(?<n>{number})<s>\s*[;\n]\s*Sustain\s*=\s*(?<n>{number})\s*[;\n]\s*Release\s*=\s*(?<n>{number})<s>\s*\}}"

    let private passing =
        Regex $@"Filter\.(?:lowPassAt\s+(?<n>{number})<Hz>|lowPass\s+Port\.cutoff)\s+\(\s*Q\s+(?<n>{number})\s*\)"

    let private moving =
        Regex $@"Flow\.(?<way>rise|fall)\s+(?<n>{number})(?:<Hz>)?\s+(?<n>{number})(?:<Hz>)?\s+(?<n>\d+)<bar>(?:\s*\|>\s*Flow\.(?<way>thenFall)\s+(?<n>{number})(?:<Hz>)?\s+(?<n>\d+)<bar>)*"

    /// <summary>
    /// A number of a curve.
    /// </summary>
    /// <param name="law">How its values lie.</param>
    /// <param name="unit">Its unit, or an empty text.</param>
    /// <param name="grain">Its finest step.</param>
    /// <param name="found">Where it stands in the script.</param>
    /// <returns>The number.</returns>
    let private figure law unit grain found =
        let found = found :> Capture

        { Gauge = { Unit = unit; Law = law; Grain = grain; Marks = []; Whole = not (found.Value.Contains '.') }
          From = found.Index
          Written = found.Value
          First = found.Value
          Stands = float found.Value
          Title = ""
          Part = ""
          Taps = [] }

    let private hertz = figure (Ratio(20.0, 20000.0)) "Hz" 0.01

    let private quality = figure (Ratio(0.3, 40.0)) "" 0.01

    let private share = figure (Even(0.0, 1.0)) "" 0.01

    let private bars = figure (Even(1.0, 128.0)) "bar" 1.0

    /// <summary>
    /// A number of seconds.
    /// </summary>
    /// <param name="least">The least it can be.</param>
    /// <param name="most">The most.</param>
    /// <returns>What makes the number from its place in the script.</returns>
    let private seconds least most = figure (Ratio(least, most)) "s" 0.01

    /// <summary>
    /// The points of a curve that can be held.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <returns>The points, from the left.</returns>
    /// <example><code>curve |> Curve.knobs</code></example>
    let knobs curve =
        match curve.Bend with
        | Loudness ->
            [ { Across = Some 0; Up = None }
              { Across = Some 1; Up = Some 2 }
              { Across = None; Up = Some 2 }
              { Across = Some 3; Up = None } ]
        | Passing None -> [ { Across = Some 0; Up = Some 1 } ]
        | Passing(Some _) -> [ { Across = None; Up = Some 0 } ]
        | Movement legs ->
            { Across = None; Up = Some 0 }
            :: (legs |> List.mapi (fun leg _ -> { Across = Some(2 * leg + 2); Up = Some(2 * leg + 1) }))

    /// <summary>
    /// What one of its numbers says.
    /// </summary>
    /// <param name="index">Which.</param>
    /// <param name="curve">The curve.</param>
    /// <returns>The value, in its unit.</returns>
    let private value index curve = (List.item index curve.Numbers).Stands

    /// <summary>
    /// How many bars a movement lasts up to one of its points.
    /// </summary>
    /// <param name="point">Which point, nought being its beginning.</param>
    /// <param name="curve">The curve.</param>
    /// <returns>The bars.</returns>
    let private until point curve =
        [ 1..point ] |> List.sumBy (fun leg -> curve |> value (2 * leg))

    /// <summary>
    /// A page that holds a movement with room to make it longer.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <returns>The curve.</returns>
    let private roomy curve =
        match curve.Bend with
        | Movement legs ->
            let whole = curve |> until (List.length legs)
            { curve with Room = [ 4.0; 8.0; 16.0; 32.0; 64.0; 128.0 ] |> List.tryFind (fun room -> room >= 1.2 * whole) |> Option.defaultValue (1.2 * whole) }
        | Loudness
        | Passing _ -> curve

    /// <summary>
    /// The curve that is written at a character of a script.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The curve, held at the number that stands there, or nothing. One with a number that is worked out elsewhere is left alone.</returns>
    /// <example><code>30 |> Curve.at "saw |> Filter.lowPassAt 800.0&lt;Hz&gt; (Q 1.1)"</code></example>
    let at text character =
        let text = string text

        let within rule =
            (rule :> Regex).Matches text
            |> Seq.tryFind (fun found -> found.Index <= character && character <= found.Index + found.Length && not (Fader.asleep text found.Index))

        let part = text.Substring(0, character) |> Fader.under |> Option.defaultValue ""

        let made name bend numbers found =
            let found = found :> Match

            let curve =
                { From = found.Index
                  Long = found.Length
                  Bend = bend
                  Numbers = numbers
                  Held = 0
                  Room = 1.0
                  Title =
                    match part with
                    | "" -> name
                    | part -> $"{part} · {name}"
                  Part = part }

            let near =
                numbers
                |> List.tryFindIndex (fun fader -> character <= fader.From + String.length fader.Written)
                |> Option.defaultValue (List.length numbers - 1)

            let held =
                knobs curve
                |> List.tryFindIndex (fun knob -> knob.Across = Some near)
                |> Option.orElseWith (fun () -> knobs curve |> List.tryFindIndex (fun knob -> knob.Up = Some near))
                |> Option.defaultValue 0

            let inside =
                numbers
                |> List.forall (fun fader ->
                    match fader.Gauge.Law with
                    | Ratio(least, most)
                    | Even(least, most) -> fader.Stands >= least && fader.Stands <= most
                    | Bent _
                    | Picked _ -> true)

            match inside with
            | true -> Some(roomy { curve with Held = held })
            | false -> None

        let written found = [ for one in (found :> Match).Groups["n"].Captures -> one ]

        within loudness
        |> Option.bind (fun found ->
            match written found with
            | [ attack; decay; sustain; release ] ->
                found |> made "envelope" Loudness [ attack |> seconds 0.0005 4.0; decay |> seconds 0.005 10.0; share sustain; release |> seconds 0.005 10.0 ]
            | _ -> None)
        |> Option.orElseWith (fun () ->
            within passing
            |> Option.bind (fun found ->
                match written found with
                | [ cutoff; sharp ] -> found |> made "filter" (Passing None) [ hertz cutoff; quality sharp ]
                | [ sharp ] -> found |> made "filter" (Passing(Some(float Port.cutoff.Default))) [ quality sharp ]
                | _ -> None))
        |> Option.orElseWith (fun () ->
            within moving
            |> Option.bind (fun found ->
                let level =
                    match found.Value.Contains "<Hz>" with
                    | true -> hertz
                    | false -> share

                let numbers =
                    written found
                    |> List.mapi (fun index one ->
                        match index > 0 && index % 2 = 0 with
                        | true -> bars one
                        | false -> level one)

                let ways = [ for way in found.Groups["way"].Captures -> way.Value = "rise" ]
                found |> made "movement" (Movement ways) numbers))

    /// <summary>
    /// How loud a note is at a moment, as Fonia shapes it: straight up, straight down to the level it holds, and straight to nothing once it is let go.
    /// </summary>
    /// <param name="holds">The seconds it is held.</param>
    /// <param name="second">The second.</param>
    /// <param name="curve">The curve of an envelope.</param>
    /// <returns>The level, from nought to one.</returns>
    /// <example><code>envelope |> Curve.loud 1.0 0.02</code></example>
    let rec loud holds second curve =
        let attack, decay, sustain, release = value 0 curve, value 1 curve, value 2 curve, value 3 curve

        match second < holds, second < attack, second < attack + decay with
        | true, true, _ -> second / attack
        | true, false, true -> 1.0 + (sustain - 1.0) * (second - attack) / decay
        | true, false, false -> sustain
        | false, _, _ -> loud (holds + 1.0) holds curve * max 0.0 (1.0 - (second - holds) / release)

    /// <summary>
    /// How strongly a frequency passes through the filter, which is the one Fonia uses: twelve decibels an octave, with a peak at the cutoff as high as its Q.
    /// </summary>
    /// <param name="cutoff">The cutoff, in hertz.</param>
    /// <param name="sharp">The Q.</param>
    /// <param name="frequency">The frequency, in hertz.</param>
    /// <returns>The decibels.</returns>
    /// <remarks>The filter bends its scale towards half the sample rate, so that at 48 kHz the curve is drawn as it is heard.</remarks>
    /// <example><code>500.0 |> Curve.passed 1000.0 4.0</code></example>
    let passed cutoff sharp frequency =
        let warped hertz = tan (Math.PI * min 23900.0 hertz / 48000.0)
        let ratio = warped frequency / warped (min 21600.0 cutoff)
        let square = ratio * ratio
        -10.0 * Math.Log10((1.0 - square) * (1.0 - square) + square / (sharp * sharp))

    let private quietest = -36.0

    let private loudest = 36.0

    /// <summary>
    /// Where some decibels stand on the page of a filter.
    /// </summary>
    /// <param name="decibels">The decibels.</param>
    /// <returns>From nought to one.</returns>
    let private raised decibels =
        (decibels - quietest) / (loudest - quietest) |> max 0.0 |> min 1.0

    /// <summary>
    /// How far along its scale one of the numbers stands.
    /// </summary>
    /// <param name="index">Which.</param>
    /// <param name="curve">The curve.</param>
    /// <returns>From nought to one.</returns>
    let private along index curve =
        let fader = curve.Numbers |> List.item index
        fader |> Fader.along fader.Stands

    let private widths = 0.24, 0.3, 0.14, 0.32

    /// <summary>
    /// Where the points that can be held are.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <returns>For each how far from the left and how far from the foot, from nought to one.</returns>
    /// <example><code>curve |> Curve.points</code></example>
    let points curve =
        match curve.Bend with
        | Loudness ->
            let first, second, third, fourth = widths
            let peak = first * along 0 curve
            let settled = peak + second * along 1 curve
            let level = curve |> value 2
            [ peak, 1.0; settled, level; settled + third, level; settled + third + fourth * along 3 curve, 0.0 ]
        | Passing None -> [ along 0 curve, raised (20.0 * Math.Log10(value 1 curve)) ]
        | Passing(Some cutoff) -> [ Math.Log(cutoff / 20.0) / Math.Log 1000.0, raised (20.0 * Math.Log10(value 0 curve)) ]
        | Movement legs -> [ 0 .. List.length legs ] |> List.map (fun point -> until point curve / curve.Room, along (max 0 (2 * point - 1)) curve)

    /// <summary>
    /// The line of the curve.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <returns>Its points, from nought to one across and up.</returns>
    /// <remarks>The parts of an envelope are straight, each on a scale of its own. A movement in hertz goes evenly in hertz, which is bent on a scale of octaves.</remarks>
    /// <example><code>curve |> Curve.line</code></example>
    let line curve =
        match curve.Bend with
        | Loudness -> (0.0, 0.0) :: points curve
        | Passing given ->
            let cutoff, sharp =
                match given with
                | Some cutoff -> cutoff, value 0 curve
                | None -> value 0 curve, value 1 curve

            [ for step in 0..160 ->
                  let place = float step / 160.0
                  place, 20.0 * Math.Pow(1000.0, place) |> passed cutoff sharp |> raised ]
        | Movement legs ->
            let scale = List.head curve.Numbers

            [ for leg in 0 .. List.length legs - 1 do
                  let from, last = value (max 0 (2 * leg - 1)) curve, value (2 * leg + 1) curve
                  let begins, ends = until leg curve, until (leg + 1) curve

                  for step in 0..24 do
                      let gone = float step / 24.0
                      (begins + (ends - begins) * gone) / curve.Room, scale |> Fader.along (from + (last - from) * gone) ]
            @ [ 1.0, scale |> Fader.along (value (2 * List.length legs - 1) curve) ]

    /// <summary>
    /// Whether Fandango takes the curve: a movement that rises ends higher than it began, and one that falls lower.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <returns>True when it does.</returns>
    let private taken curve =
        match curve.Bend with
        | Loudness
        | Passing _ -> true
        | Movement legs ->
            legs
            |> List.indexed
            |> List.forall (fun (leg, rises) ->
                let from, last = value (max 0 (2 * leg - 1)) curve, value (2 * leg + 1) curve

                match rises with
                | true -> last > from
                | false -> last < from)

    /// <summary>
    /// A curve with one of its numbers changed, unless Fandango would refuse it.
    /// </summary>
    /// <param name="index">Which number.</param>
    /// <param name="change">What becomes of it.</param>
    /// <param name="curve">The curve.</param>
    /// <returns>The curve.</returns>
    let private changed index change curve =
        let next = { curve with Numbers = curve.Numbers |> List.mapi (fun other fader -> match other = index with true -> change fader | false -> fader) }

        match taken next with
        | true -> next
        | false -> curve

    /// <summary>
    /// A curve whose held point is led to a place.
    /// </summary>
    /// <param name="step">The step of its numbers, fine or coarse.</param>
    /// <param name="across">How far from the left, from nought to one.</param>
    /// <param name="up">How far from the foot, from nought to one.</param>
    /// <param name="curve">The curve.</param>
    /// <returns>The curve.</returns>
    /// <example><code>curve |> Curve.led Fader.coarse (0.4, 0.8)</code></example>
    let led step (across, up) curve =
        let knob = knobs curve |> List.item curve.Held
        let before = points curve |> List.truncate curve.Held |> List.tryLast |> Option.map fst |> Option.defaultValue 0.0
        let first, second, _, fourth = widths

        let sideways index =
            match curve.Bend, index with
            | Loudness, 0 -> changed index (Fader.pulled step (across / first))
            | Loudness, 1 -> changed index (Fader.pulled step ((across - before) / second))
            | Loudness, _ -> changed index (Fader.pulled step ((across - before) / fourth))
            | Passing _, _ -> changed index (Fader.pulled step across)
            | Movement _, _ -> changed index (fun fader -> { fader with Stands = Math.Round((across - before) * curve.Room) |> max 1.0 |> min 128.0 })

        let upwards index =
            match curve.Bend with
            | Passing _ ->
                changed index (fun fader ->
                    let sharp = Math.Pow(10.0, (quietest + up * (loudest - quietest)) / 20.0)
                    fader |> Fader.pulled step (fader |> Fader.along sharp))
            | Loudness
            | Movement _ -> changed index (Fader.pulled step up)

        let lead way index curve =
            match index with
            | Some index -> way index curve
            | None -> curve

        curve |> lead sideways knob.Across |> lead upwards knob.Up

    /// <summary>
    /// A curve whose held point goes by steps.
    /// </summary>
    /// <param name="step">The step, fine or coarse.</param>
    /// <param name="across">How many steps to the right.</param>
    /// <param name="up">How many steps up.</param>
    /// <param name="curve">The curve.</param>
    /// <returns>The curve.</returns>
    /// <example><code>curve |> Curve.stepped Fader.coarse 1 0</code></example>
    let stepped step across up curve =
        let knob = knobs curve |> List.item curve.Held

        let by count index curve =
            match index, count with
            | Some index, count when count <> 0 -> curve |> changed index (Fader.stepped step count)
            | _, _ -> curve

        curve |> by across knob.Across |> by up knob.Up |> roomy

    /// <summary>
    /// Another point of the curve, taken into the hand.
    /// </summary>
    /// <param name="point">Which, from nought.</param>
    /// <param name="curve">The curve.</param>
    /// <returns>The curve.</returns>
    /// <example><code>curve |> Curve.holding 2</code></example>
    let holding point curve =
        let count = List.length (knobs curve)
        { curve with Held = (point + count) % count }

    /// <summary>
    /// The point nearest to a place.
    /// </summary>
    /// <param name="wide">How wide the page is.</param>
    /// <param name="high">How high.</param>
    /// <param name="across">How far from the left the place is, from nought to one.</param>
    /// <param name="up">How far from the foot.</param>
    /// <param name="curve">The curve.</param>
    /// <returns>Which point.</returns>
    /// <example><code>curve |> Curve.nearest (300.0, 100.0) (0.4, 0.8)</code></example>
    let nearest (wide, high) (across, up) curve =
        points curve
        |> List.indexed
        |> List.minBy (fun (_, (x, y)) -> Math.Pow(wide * (x - across), 2.0) + Math.Pow(high * (y - up), 2.0))
        |> fst

    /// <summary>
    /// A curve back as it was when it was opened.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <returns>The curve.</returns>
    /// <example><code>curve |> Curve.putBack</code></example>
    let putBack curve =
        roomy { curve with Numbers = curve.Numbers |> List.map Fader.putBack }

    /// <summary>
    /// What is to be written when the hand lets go: all of the curve in one, so that it is one step to undo.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="curve">The curve.</param>
    /// <returns>The replacement, and the curve once it is made. Nothing, when the script says so already, or says something else there now.</returns>
    /// <example><code>curve |> Curve.led Fader.coarse (0.4, 0.8) |> Curve.kept text</code></example>
    let kept text curve =
        let text = string text

        let there =
            curve.From + curve.Long <= text.Length
            && curve.Numbers |> List.forall (fun fader -> text.AsSpan().Slice(min fader.From text.Length).StartsWith(fader.Written.AsSpan(), StringComparison.Ordinal))

        match there with
        | false -> None
        | true ->
            let before = text.Substring(curve.From, curve.Long)

            let written, numbers, further =
                (((before, [], 0)), curve.Numbers)
                ||> List.fold (fun (words, numbers, further) fader ->
                    let put = Fader.figure fader
                    let at = fader.From - curve.From + further
                    let words = words.Remove(at, String.length fader.Written).Insert(at, put)
                    words, { fader with From = fader.From + further; Written = put } :: numbers, further + String.length put - String.length fader.Written)

            match written = before with
            | true -> None
            | false -> Some({ Start = curve.From; Gone = curve.Long; Put = written }, roomy { curve with Long = curve.Long + further; Numbers = List.rev numbers })

    /// <summary>
    /// The held point in words.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <returns>What it changes, and what that says now.</returns>
    /// <example><code>curve |> Curve.shown</code></example>
    let shown curve =
        let said index = curve.Numbers |> List.item index |> Fader.shown
        let percent index = $"{Math.Round(100.0 * value index curve)} %%"

        match curve.Bend, curve.Held with
        | Loudness, 0 -> $"Attack {said 0}"
        | Loudness, 1 -> $"Decay {said 1} · {percent 2}"
        | Loudness, 2 -> $"Sustain {percent 2}"
        | Loudness, _ -> $"Release {said 3}"
        | Passing None, _ -> $"{said 0} · Q {value 1 curve}"
        | Passing(Some _), _ -> $"Q {value 0 curve}"
        | Movement _, point ->
            let level index =
                match (List.item index curve.Numbers).Gauge.Unit with
                | "" -> percent index
                | _ -> said index

            match point with
            | 0 -> $"from {level 0}"
            | point -> $"{level (2 * point - 1)} · {said (2 * point)}"
