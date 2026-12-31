namespace Fandango.Scene

open System
open System.Text.RegularExpressions

/// <summary>
/// How the values of a unit lie along a scale.
/// </summary>
type Law =
    | Bent of points: (float * float) list
    | Even of least: float * most: float
    | Ratio of least: float * most: float
    | Picked of values: float list

/// <summary>
/// What a number may be, by its unit and by what it is given to.
/// </summary>
type Gauge =
    {
        /// The unit, as it stands between its brackets.
        Unit: string
        /// How its values lie along the scale.
        Law: Law
        /// The finest step the hand makes. On a scale of ratios it is a share of the value.
        Grain: float
        /// The values marked on the scale.
        Marks: float list
        /// Whether the script says it without a decimal point.
        Whole: bool
    }

/// <summary>
/// A number with a unit written in a script, a volume above all, while it is held in the hand.
/// </summary>
type Fader =
    {
        /// What it may be.
        Gauge: Gauge
        /// The character its number starts at, from nought.
        From: int
        /// The number as the script says it now.
        Written: string
        /// The number as the script said it when the fader was opened.
        First: string
        /// Where the hand holds it, in its unit.
        Stands: float
        /// The name it is written under, and what it is.
        Title: string
        /// That name alone, or an empty text.
        Part: string
        /// When its beat was tapped, in seconds, the latest first.
        Taps: float list
    }

/// <summary>
/// What a script is to say in the place of something.
/// </summary>
type Replacement =
    {
        /// The character it starts at, from nought.
        Start: int
        /// How many characters go.
        Gone: int
        /// What comes in their place.
        Put: string
    }

module Fader =

    let least = -60.0

    let most = 24.0

    let coarse = 0.5

    let fine = 0.1

    let private volumes = Regex(@"(?<![\w.])(?<number>-?\d+(\.\d+)?)<dB>")

    let private names = Regex(@"^let\s+(?:inline\s+|private\s+|rec\s+)*(?<name>\w+)", RegexOptions.Multiline)

    let private measures = Regex(@"(?<![\w.])(?<number>-?\d+(\.\d+)?)<(?<unit>Hz|s|ms|pct|semi|cent|degree|metre|bar|beat|step|hit|row|row/beat|bpm)>")

    let private plain = Regex(@"\b(?:Q|level|Sustain\s*=)\s+(?<number>\d+\.\d+)(?![\w.<])")

    let private verb = Regex(@"(?<verb>\w+)\s*(=\s*)?$")

    let private scale = [ least, 0.0; -30.0, 0.2; -10.0, 0.52; 0.0, 0.74; most, 1.0 ]

    /// <summary>
    /// A value carried from one side of a scale to the other.
    /// </summary>
    /// <param name="points">The points of the scale, each on both sides, in order.</param>
    /// <param name="value">The value on the first side.</param>
    /// <returns>The value on the second, held between its ends.</returns>
    let private across points value =
        points
        |> List.pairwise
        |> List.tryFind (fun (_, (upper, _)) -> value <= upper)
        |> Option.map (fun ((lower, from), (upper, until)) -> from + (until - from) * (max lower value - lower) / (upper - lower))
        |> Option.defaultValue (points |> List.last |> snd)

    /// <summary>
    /// How far along its scale a volume stands.
    /// </summary>
    /// <param name="decibels">The volume.</param>
    /// <returns>From nought to one.</returns>
    /// <remarks>The scale is widest where a musician works, as on a mixing desk.</remarks>
    /// <example><code>0.0 |> Fader.share</code></example>
    let share decibels = decibels |> across scale

    /// <summary>
    /// The volume at a place of the scale.
    /// </summary>
    /// <param name="along">How far along, from nought to one.</param>
    /// <returns>The decibels.</returns>
    /// <example><code>0.5 |> Fader.decibels</code></example>
    let decibels along =
        along |> across (scale |> List.map (fun (volume, place) -> place, volume))

    let marks = [ -60.0; -30.0; -20.0; -10.0; 0.0; 10.0; 24.0 ]

    let private volume = { Unit = "dB"; Law = Bent scale; Grain = fine; Marks = marks; Whole = false }

    /// <summary>
    /// What a number may be.
    /// </summary>
    /// <param name="unit">Its unit.</param>
    /// <param name="given">The verb or the field it is given to.</param>
    /// <param name="whole">Whether it is written without a decimal point.</param>
    /// <param name="value">What it says now.</param>
    /// <returns>The gauge.</returns>
    let private gauged unit given whole value =
        let evenly least most grain marks =
            { Unit = unit; Law = Even(least, most); Grain = grain; Marks = marks; Whole = whole }

        let byRatio least most marks =
            { Unit = unit; Law = Ratio(least, most); Grain = 0.01; Marks = marks; Whole = whole }

        let among values =
            let values = value :: values |> List.distinct |> List.sort
            { Unit = unit; Law = Picked values; Grain = 1.0; Marks = values; Whole = whole }

        match unit, given with
        | "Hz", _ when value < 20.0 -> byRatio 0.05 20.0 [ 0.05; 0.2; 1.0; 5.0; 20.0 ]
        | "Hz", _ -> byRatio 20.0 20000.0 [ 20.0; 100.0; 500.0; 2000.0; 20000.0 ]
        | "s", "Attack" -> byRatio 0.0005 2.0 [ 0.0005; 0.005; 0.05; 0.5; 2.0 ]
        | "s", _ -> byRatio 0.005 10.0 [ 0.005; 0.05; 0.5; 2.0; 10.0 ]
        | "ms", "humanise" -> evenly 0.0 50.0 1.0 [ 0.0; 10.0; 20.0; 30.0; 40.0; 50.0 ]
        | "ms", _ -> byRatio 1.0 2000.0 [ 1.0; 10.0; 100.0; 500.0; 2000.0 ]
        | "pct", "swing" -> evenly 50.0 80.0 1.0 [ 50.0; 55.0; 60.0; 67.0; 75.0; 80.0 ]
        | "pct", _ -> evenly 0.0 100.0 1.0 [ 0.0; 25.0; 50.0; 75.0; 100.0 ]
        | "semi", _ -> evenly -24.0 24.0 1.0 [ -24.0; -12.0; 0.0; 12.0; 24.0 ]
        | "cent", _ -> evenly -200.0 200.0 1.0 [ -200.0; -100.0; 0.0; 100.0; 200.0 ]
        | "degree", _ -> evenly -360.0 360.0 1.0 [ -360.0; -180.0; -90.0; 0.0; 90.0; 180.0; 360.0 ]
        | "metre", _ -> byRatio 0.1 20.0 [ 0.1; 0.5; 1.0; 5.0; 20.0 ]
        | "bpm", _ -> evenly 40.0 240.0 1.0 [ 40.0; 80.0; 120.0; 160.0; 200.0; 240.0 ]
        | "beat", _ when not whole -> among [ 0.125; 0.25; 0.5; 0.75; 1.0; 1.5; 2.0; 3.0; 4.0; 6.0; 8.0; 16.0 ]
        | ("beat" | "step" | "hit"), _ -> among [ 1.0; 2.0; 3.0; 4.0; 5.0; 6.0; 7.0; 8.0; 9.0; 12.0; 16.0; 32.0 ]
        | "", "Q" -> { Unit = unit; Law = Ratio(0.3, 40.0); Grain = 0.01; Marks = [ 0.3; 1.0; 3.0; 10.0; 40.0 ]; Whole = whole }
        | "", _ -> evenly 0.0 1.0 0.01 [ 0.0; 0.25; 0.5; 0.75; 1.0 ]
        | "row/beat", _ -> among [ 1.0; 2.0; 3.0; 4.0; 6.0; 8.0; 12.0; 16.0 ]
        | _, _ -> among [ 1.0; 2.0; 3.0; 4.0; 6.0; 8.0; 12.0; 16.0; 24.0; 32.0; 48.0; 64.0 ]

    /// <summary>
    /// The ends of a scale.
    /// </summary>
    /// <param name="gauge">The scale.</param>
    /// <returns>The least and the most.</returns>
    let private ends gauge =
        match gauge.Law with
        | Bent points -> points |> List.head |> fst, points |> List.last |> fst
        | Even(least, most)
        | Ratio(least, most) -> least, most
        | Picked values -> List.head values, List.last values

    /// <summary>
    /// How far along its own scale a value stands.
    /// </summary>
    /// <param name="value">The value.</param>
    /// <param name="fader">The fader.</param>
    /// <returns>From nought to one.</returns>
    /// <example><code>fader |> Fader.along 440.0</code></example>
    let along value fader =
        let least, most = ends fader.Gauge

        match fader.Gauge.Law with
        | Bent points -> value |> across points
        | Even _ -> (value - least) / (most - least) |> max 0.0 |> min 1.0
        | Ratio _ -> Math.Log(max least value / least) / Math.Log(most / least) |> min 1.0
        | Picked [ _ ] -> 0.0
        | Picked values -> value |> across (values |> List.mapi (fun index value -> value, float index / float (List.length values - 1)))

    /// <summary>
    /// The value at a place of its own scale.
    /// </summary>
    /// <param name="place">How far along, from nought to one.</param>
    /// <param name="fader">The fader.</param>
    /// <returns>The value.</returns>
    /// <example><code>fader |> Fader.value 0.5</code></example>
    let value place fader =
        let least, most = ends fader.Gauge
        let place = place |> max 0.0 |> min 1.0

        match fader.Gauge.Law with
        | Bent points -> place |> across (points |> List.map (fun (value, share) -> share, value))
        | Even _ -> least + place * (most - least)
        | Ratio _ -> least * Math.Pow(most / least, place)
        | Picked values -> values |> List.item (int (Math.Round(place * float (List.length values - 1))))

    /// <summary>
    /// A value brought to the nearest one that the hand can stop at.
    /// </summary>
    /// <param name="step">The step, fine or coarse.</param>
    /// <param name="value">The value.</param>
    /// <param name="fader">The fader.</param>
    /// <returns>The value, within the ends of the scale.</returns>
    let private settled step value fader =
        let least, most = ends fader.Gauge

        let near =
            match fader.Gauge.Law with
            | Ratio _ ->
                let figures =
                    match step > fine with
                    | true -> 0.1
                    | false -> 0.01

                let unit = figures * Math.Pow(10.0, floor (Math.Log10 value + 1e-9))

                match fader.Gauge.Whole with
                | true -> Math.Round value
                | false -> Math.Round(Math.Round(value / unit) * unit, 6)
            | Picked values -> values |> List.minBy (fun offered -> abs (offered - value))
            | Bent _
            | Even _ ->
                let unit = step / fine * fader.Gauge.Grain
                Math.Round(value / unit) * unit

        near |> max least |> min most

    /// <summary>
    /// A value as a person would write it.
    /// </summary>
    /// <param name="fader">The fader.</param>
    /// <returns>The number, without a decimal point where the script has none, and otherwise with one decimal at least.</returns>
    let private said fader =
        let value = decimal (fader.Stands + 0.0)
        let culture = Globalization.CultureInfo.InvariantCulture

        match fader.Gauge.Whole, fader.Gauge.Law with
        | true, _ -> Math.Round(value).ToString("0", culture)
        | false, Bent _ -> string (Math.Round(value, 1) + 0.0m)
        | false, _ -> value.ToString("0.0#####", culture)

    /// <summary>
    /// What the script says when the hand lets go. A volume put back where it was is written as it was.
    /// </summary>
    /// <param name="fader">The fader.</param>
    /// <returns>The number.</returns>
    /// <example><code>fader |> Fader.figure</code></example>
    let figure fader =
        match fader.Stands = float fader.First, fader.Stands = float fader.Written with
        | true, _ -> fader.First
        | false, true -> fader.Written
        | false, false -> said fader

    /// <summary>
    /// A number of beats, bars or steps in as few characters as there are.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The words, with the sign of a fraction where there is one.</returns>
    let private brief value =
        let whole = floor (abs value)

        let part =
            match abs value - whole with
            | 0.125 -> "⅛"
            | 0.25 -> "¼"
            | 0.375 -> "⅜"
            | 0.5 -> "½"
            | 0.625 -> "⅝"
            | 0.75 -> "¾"
            | 0.875 -> "⅞"
            | 0.0 -> ""
            | rest -> (string (Math.Round(rest, 3))).TrimStart '0'

        let sign =
            match value < 0.0 with
            | true -> "−"
            | false -> ""

        match whole, part with
        | 0.0, "" -> "0"
        | 0.0, part -> sign + part
        | _, _ -> sign + string whole + part

    /// <summary>
    /// A value of a scale as it stands under its mark.
    /// </summary>
    /// <param name="value">The value.</param>
    /// <param name="fader">The fader.</param>
    /// <returns>The words.</returns>
    /// <example><code>fader |> Fader.marked 2000.0</code></example>
    let marked value fader =
        match fader.Gauge.Law, fader.Gauge.Unit with
        | Bent _, _ when value > 0.0 -> "+" + brief value
        | Ratio _, "Hz" when value >= 1000.0 -> brief (value / 1000.0) + "k"
        | Ratio _, "s" when value < 1.0 -> string (Math.Round(1000.0 * value, 1)) + "ms"
        | Ratio _, "s" -> brief value + "s"
        | Ratio _, _ -> string value
        | (Bent _ | Even _ | Picked _), _ -> brief value

    /// <summary>
    /// The value as it is shown, with its unit, and a volume with its sign.
    /// </summary>
    /// <param name="fader">The fader.</param>
    /// <returns>The words.</returns>
    /// <example><code>fader |> Fader.shown</code></example>
    let shown fader =
        let number = (said fader).Replace('-', '−')

        let counted words =
            match fader.Stands with
            | one when one <= 1.0 -> $"{brief one} {words}"
            | some -> $"{brief some} {words}s"

        match fader.Gauge.Unit, fader.Stands with
        | "dB", stands when stands > 0.0 -> $"+{number} dB"
        | "Hz", stands when stands >= 1000.0 -> $"{Math.Round(stands / 1000.0, 3)} kHz"
        | "s", stands when stands < 1.0 -> $"{Math.Round(1000.0 * stands, 3)} ms"
        | "pct", _ -> $"{number} %%"
        | "degree", _ -> $"{number}°"
        | "metre", _ -> $"{number} m"
        | "semi", _ -> $"{number} semitones"
        | "cent", _ -> $"{number} cents"
        | "row/beat", _ -> counted "row" + " a beat"
        | ("bar" | "beat" | "step" | "hit" | "row" as unit), _ -> counted unit
        | "", _ -> number
        | unit, _ -> $"{number} {unit}"

    /// <summary>
    /// Whether a character of a script is inside a remark between brackets.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character.</param>
    /// <returns>True inside one.</returns>
    /// <example><code>3 |> Fader.remarked "(* a remark *)"</code></example>
    let remarked text character =
        let before = (string text).Substring(0, character)
        before.LastIndexOf("(*", StringComparison.Ordinal) > before.LastIndexOf("*)", StringComparison.Ordinal)

    /// <summary>
    /// Whether a character of a script is inside a remark or a quoted text.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character.</param>
    /// <returns>True when what stands there is not played.</returns>
    /// <example><code>14 |> Fader.asleep "let quiet = \"-7.0\""</code></example>
    let asleep text character =
        let text = string text
        let begins = 1 + text.LastIndexOf('\n', max 0 (character - 1))
        let line = text.Substring(begins).Split('\n')[0]

        remarked text character
        || line
           |> Syntax.runs
           |> List.exists (fun (from, count, word) ->
               match word with
               | Remark
               | Quoted -> begins + from <= character && character < begins + from + count
               | Keyword
               | Number
               | Owner -> false)

    /// <summary>
    /// The name that a place of a script is written under.
    /// </summary>
    /// <param name="before">The script up to the place.</param>
    /// <returns>The name, or nothing before the first one.</returns>
    /// <example><code>"let bass = sound" |> Fader.under</code></example>
    let under before =
        names.Matches(string before) |> Seq.tryLast |> Option.map (fun found -> found.Groups["name"].Value)

    /// <summary>
    /// What a volume is called: the name it is bound under, and the verb it is given to.
    /// </summary>
    /// <param name="before">The script up to the volume.</param>
    /// <returns>The title, and the name alone.</returns>
    let private titled before =
        let given = verb.Match before

        match under before, given.Success with
        | Some name, true when given.Groups["verb"].Value <> name -> name + " · " + given.Groups["verb"].Value, name
        | Some name, _ -> name, name
        | None, true -> given.Groups["verb"].Value, ""
        | None, false -> "volume", ""

    /// <summary>
    /// Whether a sign before a number belongs to a sum, so that another sign cannot be written there.
    /// </summary>
    /// <param name="before">The script up to the number.</param>
    /// <returns>True in <c>a-7.0</c>.</returns>
    let private summed before =
        match before |> Seq.tryLast with
        | Some('-' | '+' | '*' | '/') -> true
        | Some _
        | None -> false

    /// <summary>
    /// The fader of the volume that stands at a character of a script.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The fader, or nothing when no volume is written there, or one that cannot be moved.</returns>
    /// <example><code>25 |> Fader.at "let bass = sound |> Part.volume -7.0&lt;dB&gt;"</code></example>
    let at text character =
        volumes.Matches(string text)
        |> Seq.tryFind (fun found -> found.Index <= character && character <= found.Index + found.Length)
        |> Option.bind (fun found ->
            let number = found.Groups["number"].Value
            let before = (string text).Substring(0, found.Index)
            let stands = float number

            match stands >= least && stands <= most, summed before || asleep text found.Index with
            | true, false ->
                let title, part = titled before

                Some
                    { Gauge = volume
                      Taps = []
                      From = found.Index
                      Written = number
                      First = number
                      Stands = stands
                      Title = title
                      Part = part }
            | _, _ -> None)

    /// <summary>
    /// The fader of any other number with a unit that stands at a character of a script.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The fader, with the range of its unit and of what it is given to. Nothing where no such number is written, or one beyond its range.</returns>
    /// <example><code>25 |> Fader.measured "let bass = sound |> Part.swing 58&lt;pct&gt;"</code></example>
    let measured text character =
        let text = string text

        [ measures; plain ]
        |> Seq.collect (fun rule -> rule.Matches text)
        |> Seq.tryFind (fun found -> found.Index <= character && character <= found.Index + found.Length)
        |> Option.bind (fun found ->
            let place = found.Groups["number"].Index
            let number = found.Groups["number"].Value
            let before = text.Substring(0, place)
            let title, part = titled before
            let given = (verb.Match before).Groups["verb"].Value
            let gauge = gauged found.Groups["unit"].Value given (not (number.Contains '.')) (float number)
            let least, most = ends gauge

            match float number >= least && float number <= most, summed before || asleep text place with
            | true, false ->
                Some
                    { Gauge = gauge
                      Taps = []
                      From = place
                      Written = number
                      First = number
                      Stands = float number
                      Title =
                        match gauge.Unit, part with
                        | "bpm", "" -> "tempo"
                        | "bpm", part -> part + " · tempo"
                        | _, _ -> title
                      Part = part }
            | _, _ -> None)

    /// <summary>
    /// The unit of a number as the script says it.
    /// </summary>
    /// <param name="fader">The fader.</param>
    /// <returns>The unit between its brackets, or nothing where it has none.</returns>
    let private bracketed fader =
        match fader.Gauge.Unit with
        | "" -> ""
        | unit -> $"<{unit}>"

    /// <summary>
    /// How many characters the volume takes in the script, its unit included.
    /// </summary>
    /// <param name="fader">The fader.</param>
    /// <returns>The number.</returns>
    /// <example><code>fader |> Fader.length</code></example>
    let length fader = String.length fader.Written + String.length (bracketed fader)

    /// <summary>
    /// A fader pulled to a place of its scale.
    /// </summary>
    /// <param name="step">The step it keeps to, fine or coarse.</param>
    /// <param name="place">How far along, from nought to one. What is further is held at the end.</param>
    /// <param name="fader">The fader.</param>
    /// <returns>The fader.</returns>
    /// <example><code>fader |> Fader.pulled Fader.coarse 0.5</code></example>
    let pulled step place fader =
        { fader with Stands = fader |> settled step (fader |> value place) }

    /// <summary>
    /// A fader moved by steps.
    /// </summary>
    /// <param name="step">The step, fine or coarse.</param>
    /// <param name="count">How many steps up, or down when it is below nought.</param>
    /// <param name="fader">The fader.</param>
    /// <returns>The fader.</returns>
    /// <example><code>fader |> Fader.stepped Fader.fine -1</code></example>
    let stepped step count fader =
        let stands = fader.Stands
        let count = float count * step / fine

        match fader.Gauge.Law with
        | Bent _
        | Even _ -> { fader with Stands = fader |> settled fine (stands + count * fader.Gauge.Grain) }
        | Ratio(least, _) ->
            let pushed = max least stands * Math.Pow(1.0 + fader.Gauge.Grain, count)
            let near = fader |> settled fine pushed

            match near = stands && fader.Gauge.Whole with
            | true -> { fader with Stands = fader |> settled fine (stands + float (sign count)) }
            | false -> { fader with Stands = near }
        | Picked values ->
            let here = values |> List.findIndex ((=) stands)
            { fader with Stands = values |> List.item (here + sign count |> max 0 |> min (List.length values - 1)) }

    /// <summary>
    /// Whether it goes from one value to the next, with nothing between them.
    /// </summary>
    /// <param name="fader">The fader.</param>
    /// <returns>True for bars, beats and steps.</returns>
    /// <example><code>fader |> Fader.stepping</code></example>
    let stepping fader =
        match fader.Gauge.Law with
        | Picked _ -> true
        | Bent _
        | Even _
        | Ratio _ -> false

    /// <summary>
    /// The tempo once its beat is tapped. It takes two taps to say one, and more to say it well.
    /// </summary>
    /// <param name="now">When it was tapped, in seconds.</param>
    /// <param name="fader">The fader of a tempo. Any other stays as it is.</param>
    /// <returns>The fader. After two seconds without a tap it begins anew.</returns>
    /// <example><code>fader |> Fader.tapped 10.0 |> Fader.tapped 10.5</code></example>
    let tapped now fader =
        let taps =
            match fader.Taps with
            | last :: _ when now - last < 2.0 && now > last -> now :: fader.Taps |> List.truncate 9
            | _ -> [ now ]

        match fader.Gauge.Unit, taps with
        | "bpm", _ :: _ :: _ ->
            let lasts = (List.head taps - List.last taps) / float (List.length taps - 1)
            { fader with Taps = taps; Stands = fader |> settled fine (60.0 / lasts) }
        | "bpm", _ -> { fader with Taps = taps }
        | _, _ -> fader

    /// <summary>
    /// A fader back where it stood when it was opened.
    /// </summary>
    /// <param name="fader">The fader.</param>
    /// <returns>The fader.</returns>
    /// <example><code>fader |> Fader.putBack</code></example>
    let putBack fader =
        { fader with Stands = float fader.First }

    /// <summary>
    /// What is to be written when the hand lets go.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="fader">The fader.</param>
    /// <returns>The replacement, and the fader once it is made. Nothing, when the script says so already, or says something else there now.</returns>
    /// <example><code>fader |> Fader.pulled Fader.coarse 0.5 |> Fader.kept "let bass = sound |> Part.volume -7.0&lt;dB&gt;"</code></example>
    let kept text fader =
        let put = figure fader
        let there = (string text).AsSpan().Slice(min fader.From (String.length text))

        match there.StartsWith($"{fader.Written}{bracketed fader}".AsSpan(), StringComparison.Ordinal), put = fader.Written with
        | true, false ->
            Some(
                { Start = fader.From
                  Gone = String.length fader.Written
                  Put = put },
                { fader with Written = put }
            )
        | true, true
        | false, _ -> None

    /// <summary>
    /// The script with another volume in the place of the one held, by which the notes it belongs to are found.
    /// </summary>
    /// <param name="decibels">The other volume.</param>
    /// <param name="text">The script.</param>
    /// <param name="fader">The fader.</param>
    /// <returns>The script.</returns>
    /// <example><code>fader |> Fader.asking -1.3203125 "let bass = sound |> Part.volume -7.0&lt;dB&gt;"</code></example>
    let asking decibels text fader =
        (string text).Remove(fader.From, String.length fader.Written).Insert(fader.From, string (decibels + 0.0))

    /// <summary>
    /// Every number that has a fader between two characters of a script, volumes and all others.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="from">The first character, from nought.</param>
    /// <param name="until">The character after the last.</param>
    /// <returns>The faders, in the order of the script. What cannot be moved is left out.</returns>
    /// <example><code>Fader.among "let bass = sound |> Part.swing 58&lt;pct&gt; |> Part.volume -7.0&lt;dB&gt;" 0 66</code></example>
    let among text from until =
        let text = string text

        [ volumes; measures; plain ]
        |> List.collect (fun rule -> [ for found in rule.Matches(text.Substring(0, until), from) -> found.Groups["number"].Index ])
        |> List.sort
        |> List.choose (fun place -> place |> at text |> Option.orElseWith (fun () -> place |> measured text))

    /// <summary>
    /// A stretch of a script with several of its numbers written anew, all in one, so that it is one step to undo.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="from">The character the stretch starts at.</param>
    /// <param name="long">How many characters it takes.</param>
    /// <param name="faders">Its numbers, in the order of the script.</param>
    /// <returns>The replacement, and the numbers once it is made. Nothing, when the script says so already, or says something else there now.</returns>
    /// <example><code>faders |> Fader.rewritten text 0 66</code></example>
    let rewritten text from long faders =
        let text = string text

        let there =
            from + long <= text.Length
            && faders |> List.forall (fun fader -> text.AsSpan().Slice(min fader.From text.Length).StartsWith(fader.Written.AsSpan(), StringComparison.Ordinal))

        match there with
        | false -> None
        | true ->
            let before = text.Substring(from, long)

            let written, numbers, _ =
                ((before, [], 0), faders)
                ||> List.fold (fun (words, numbers, further) fader ->
                    let put = figure fader
                    let at = fader.From - from + further
                    let words = words.Remove(at, String.length fader.Written).Insert(at, put)
                    words, { fader with From = fader.From + further; Written = put } :: numbers, further + String.length put - String.length fader.Written)

            match written = before with
            | true -> None
            | false -> Some({ Start = from; Gone = long; Put = written }, List.rev numbers)
