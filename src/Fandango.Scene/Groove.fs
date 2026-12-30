namespace Fandango.Scene

open System
open System.Text.RegularExpressions
open Fandango
open Fandango.Kernel
open Fonia
open Fonia.Music

/// <summary>
/// Something a part strikes in a bar.
/// </summary>
type Stroke =
    {
        /// The beat of the bar it is struck at.
        Beat: float
        /// How many beats it has to itself.
        Lasts: float
        /// How likely it is to sound, one being always.
        Likely: float
        /// Whether it is a soft one between the others.
        Ghost: bool
    }

/// <summary>
/// One bar of a part as its groove makes it.
/// </summary>
type Groove =
    {
        /// What is struck, in order.
        Strokes: Stroke list
        /// How many beats early or late a stroke may come.
        Loose: float
        /// How likely one is to be so.
        Loosened: float
        /// How likely a note is to be changed for the one before it.
        Changed: float
    }

/// <summary>
/// Hits spread evenly over the steps of a bar, and turned, while they are held in the hand.
/// </summary>
type Ring =
    {
        /// The character it starts at, from nought.
        From: int
        /// What the script says now.
        Written: string
        /// What it said when the ring was opened.
        First: string
        /// How many steps are struck.
        Hits: int
        /// How many steps there are.
        Count: int
        /// By how many steps they are turned.
        Turn: int
        /// The words between the steps and the turn, or an empty text when none was written.
        Joint: string
        /// The name it is written under, and what it is.
        Title: string
        /// That name alone, or an empty text.
        Part: string
    }

/// <summary>
/// What a hand does to a ring.
/// </summary>
[<RequireQualifiedAccess>]
type Spin =
    | Hits of count: int
    | Steps of count: int
    | Turn of count: int

module Groove =

    let private sound = Synth.sineAt 440.0<Hz>

    let private number = @"-?\d+(?:\.\d+)?"

    let private verbs =
        Regex $@"Part\.(?<verb>turn|swing|ghosts|chanceAt|mutate|humanise|shift)\s+(?<first>{number})<\w+>(?:\s+(?<second>{number})<\w+>)?"

    let private quoted = Regex "\"(?<text>[^\"]*)\"\\s*\\|>\\s*(?<verb>Hits|Notes)\\.on\\b"

    let private spread = Regex @"Hits\.evenly\s+(?<hits>\d+)<hit>\s+(?<steps>\d+)<step>"

    let private bound = Regex(@"^[ \t]*let\s+(?<name>\w+)[^=\n]*=\s*", RegexOptions.Multiline)

    let private named = Regex @"\G(?<name>[a-z]\w*)\s*\|>"

    let private elsewhere = Regex @"Part\.(?:slip|order|rhythm)\b"

    let private tempo = Regex $@"(?<beats>{number})<bpm>"

    /// <summary>
    /// What a part strikes in one bar.
    /// </summary>
    /// <param name="bar">The bar, from nought.</param>
    /// <param name="part">The part.</param>
    /// <returns>The beats of the bar and how long each stroke lasts, or nothing for a part Fandango refuses.</returns>
    let private struck bar part =
        match part with
        | Part.Faulty _ -> None
        | Part.Playable pattern ->
            let begins = Time.ofBars (Time.ofInt bar)

            Span.make begins (Time.ofBars (Time.ofInt (bar + 1)))
            |> Result.toOption
            |> Option.map (fun window ->
                let float time = time |> Time.toFloat |> Result.defaultValue 0.0

                pattern
                |> Pattern.query (Seed 0UL) window
                |> List.map (fun event ->
                    let (Span.Bounds(start, stop)) = event.Whole
                    float start - float begins, float stop - float start)
                |> List.filter (fun (beat, _) -> beat >= 0.0))

    /// <summary>
    /// The binding that a character of a script stands in.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character.</param>
    /// <returns>What is bound: the text up to the next name.</returns>
    let private binding text character =
        let found = [ for one in bound.Matches(string text) -> one ]

        found
        |> List.tryFindIndexBack (fun one -> one.Index <= character)
        |> Option.map (fun index ->
            let begins = found[index].Index + found[index].Length

            let ends =
                found
                |> List.tryItem (index + 1)
                |> Option.map _.Index
                |> Option.defaultValue (String.length text)

            (string text).Substring(begins, ends - begins), found[index].Index)

    /// <summary>
    /// The part that a binding begins with, and all its verbs of groove, those of the parts it is made from first.
    /// </summary>
    /// <param name="depth">How many names it may still go back.</param>
    /// <param name="text">The script.</param>
    /// <param name="character">The character the binding is found by.</param>
    /// <returns>The plain part and the verbs, or nothing when it begins with something else than a text of hits or notes, or an even spread.</returns>
    let rec private chained depth text character =
        binding text character
        |> Option.bind (fun (words, begins) ->
            let own = [ for one in verbs.Matches words -> one.Groups["verb"].Value, [ for group in [ one.Groups["first"]; one.Groups["second"] ] |> List.filter _.Success -> float group.Value ] ]

            match quoted.Match words, spread.Match words, named.Match words with
            | _, _, _ when elsewhere.IsMatch words -> None
            | text, _, _ when text.Success && text.Groups["verb"].Value = "Hits" -> Some(text.Groups["text"].Value |> Hits.on sound, own)
            | text, _, _ when text.Success -> Some(text.Groups["text"].Value |> Notes.on sound, own)
            | _, even, _ when even.Success -> Some(sound |> Hits.evenly (int even.Groups["hits"].Value * 1<hit>) (int even.Groups["steps"].Value * 1<step>), own)
            | _, _, name when name.Success && depth > 0 ->
                bound.Matches(string text)
                |> Seq.filter (fun one -> one.Index < begins && one.Groups["name"].Value = name.Groups["name"].Value)
                |> Seq.tryLast
                |> Option.bind (fun one -> chained (depth - 1) text one.Index)
                |> Option.map (fun (part, before) -> part, before @ own)
            | _, _, _ -> None)

    /// <summary>
    /// A part with its verbs of groove, of which the chances may be made sure.
    /// </summary>
    /// <param name="ghosts">Whether every ghost sounds, or none.</param>
    /// <param name="silenced">Which of the verbs that leave a step to chance leaves it out for certain, if any.</param>
    /// <param name="verbs">The verbs.</param>
    /// <param name="part">The plain part.</param>
    /// <returns>The part.</returns>
    let private grooved ghosts silenced verbs part =
        verbs
        |> List.indexed
        |> List.fold
            (fun part (index, verb) ->
                match verb with
                | "turn", [ steps ] -> part |> Part.turn (int steps * 1<step>)
                | "swing", [ share ] -> part |> Part.swing (int share * 1<pct>)
                | "ghosts", [ _ ] when ghosts -> part |> Part.ghosts 100<pct>
                | "chanceAt", [ step; _ ] when silenced = Some index -> part |> Part.chanceAt (int step * 1<step>) 0<pct>
                | "shift", [ beats ] -> part |> Part.shift (beats * 1.0<beat>)
                | _, _ -> part)
            part

    /// <summary>
    /// What the groove round a character of a script does to one bar of its part.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character.</param>
    /// <returns>The first bar in which something is struck, or nothing when the part is made in a way that cannot be read here.</returns>
    /// <remarks>What is struck and when is asked of the part itself. What is left to chance is shown by how likely it is, never as if it had been drawn.</remarks>
    /// <example><code>40 |> Groove.at "let a = \"x x x x\" |> Hits.on hat |> Part.swing 58&lt;pct&gt;"</code></example>
    let at text character =
        chained 3 text character
        |> Option.bind (fun (part, verbs) ->
            let played ghosts silenced bar =
                part |> grooved ghosts silenced verbs |> struck bar |> Option.defaultValue []

            let last verb =
                verbs |> List.filter (fst >> (=) verb) |> List.tryLast |> Option.map snd |> Option.defaultValue []

            [ 0..7 ]
            |> List.tryFind (fun bar -> played false None bar <> [])
            |> Option.map (fun bar ->
                let plain = played false None bar

                let leaving =
                    verbs
                    |> List.indexed
                    |> List.choose (fun (index, verb) ->
                        match verb with
                        | "chanceAt", [ _; share ] -> Some(share / 100.0, played false (Some index) bar |> List.map fst |> Set.ofList)
                        | _, _ -> None)

                let sure beat =
                    leaving
                    |> List.filter (fun (_, others) -> not (Set.contains beat others))
                    |> List.fold (fun sure (share, _) -> sure * share) 1.0

                let struck = plain |> List.map fst |> Set.ofList

                let haunted =
                    match last "ghosts" with
                    | [ share ] -> played true None bar |> List.filter (fun (beat, _) -> not (Set.contains beat struck)) |> List.map (fun (beat, lasts) -> { Beat = beat; Lasts = lasts; Likely = share / 100.0; Ghost = true })
                    | _ -> []

                let loose, loosened =
                    match last "humanise" with
                    | [ milliseconds; share ] ->
                        let found = tempo.Match(string text)

                        let beats =
                            match found.Success with
                            | true -> float found.Groups["beats"].Value
                            | false -> 120.0

                        milliseconds / 60000.0 * beats, share / 100.0
                    | _ -> 0.0, 0.0

                { Strokes = (plain |> List.map (fun (beat, lasts) -> { Beat = beat; Lasts = lasts; Likely = sure beat; Ghost = false })) @ haunted |> List.sortBy _.Beat
                  Loose = loose
                  Loosened = loosened
                  Changed =
                    match last "mutate" with
                    | [ share ] -> share / 100.0
                    | _ -> 0.0 }))

    /// <summary>
    /// What a number of groove does, while it is held in the hand.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="fader">The number.</param>
    /// <returns>The bar with the number where the hand holds it, or nothing for a number that belongs to no groove.</returns>
    /// <example><code>fader |> Groove.under text</code></example>
    let under text fader =
        let put = Fader.figure fader
        let verb = verbs.Matches(string text) |> Seq.tryFind (fun one -> one.Index < fader.From && fader.From < one.Index + one.Length)

        match verb with
        | Some one when one.Groups["verb"].Value <> "shift" && one.Groups["verb"].Value <> "turn" ->
            fader.From |> at ((string text).Remove(fader.From, String.length fader.Written).Insert(fader.From, put))
        | Some _
        | None -> None

module Ring =

    let private rule =
        Regex @"Hits\.evenly\s+(?<hits>\d+)<hit>\s+(?<steps>\d+)<step>(?:(?<joint>\s*\|>\s*Part\.turn\s+)(?<turn>-?\d+)<step>)?"

    let private most = 64

    /// <summary>
    /// The even spread that is written at a character of a script.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The ring, or nothing.</returns>
    /// <example><code>25 |> Ring.at "let a = hat |> Hits.evenly 5&lt;hit&gt; 16&lt;step&gt;"</code></example>
    let at text character =
        rule.Matches(string text)
        |> Seq.tryFind (fun found -> found.Index <= character && character <= found.Index + found.Length && not (Fader.asleep text found.Index))
        |> Option.bind (fun found ->
            let part = (string text).Substring(0, found.Index) |> Fader.under |> Option.defaultValue ""
            let hits, steps = int found.Groups["hits"].Value, int found.Groups["steps"].Value

            match steps >= 1 && steps <= most && hits <= steps with
            | false -> None
            | true ->
                Some
                    { From = found.Index
                      Written = found.Value
                      First = found.Value
                      Hits = hits
                      Count = steps
                      Turn =
                        match found.Groups["turn"].Success with
                        | true -> int found.Groups["turn"].Value
                        | false -> 0
                      Joint = found.Groups["joint"].Value
                      Title =
                        match part with
                        | "" -> "even spread"
                        | part -> $"{part} · even spread"
                      Part = part })

    /// <summary>
    /// Which steps are struck, as Fandango itself spreads and turns them.
    /// </summary>
    /// <param name="ring">The ring.</param>
    /// <returns>For each step whether it is struck.</returns>
    /// <example><code>ring |> Ring.struck</code></example>
    let struck ring =
        let text = $"let a = b |> Hits.evenly {ring.Hits}<hit> {ring.Count}<step> |> Part.turn {ring.Turn}<step>"

        let beats =
            Groove.at text 10
            |> Option.map _.Strokes
            |> Option.defaultValue []
            |> List.map (fun stroke -> int (round (stroke.Beat * float ring.Count / 4.0)))
            |> Set.ofList

        [ for step in 0 .. ring.Count - 1 -> Set.contains step beats ]

    /// <summary>
    /// A ring under a hand.
    /// </summary>
    /// <param name="spin">What the hand does.</param>
    /// <param name="ring">The ring.</param>
    /// <returns>The ring, with never more hits than steps, and turned by less than a whole round.</returns>
    /// <example><code>ring |> Ring.spun (Spin.Turn 1)</code></example>
    let spun spin ring =
        match spin with
        | Spin.Hits count -> { ring with Hits = ring.Hits + count |> max 0 |> min ring.Count }
        | Spin.Steps count ->
            let steps = ring.Count + count |> max 1 |> min most
            { ring with Count = steps; Hits = min ring.Hits steps; Turn = ring.Turn % steps }
        | Spin.Turn count -> { ring with Turn = (ring.Turn + count) % ring.Count }

    /// <summary>
    /// Whether a hand can do something to a ring.
    /// </summary>
    /// <param name="spin">What it would do.</param>
    /// <param name="ring">The ring.</param>
    /// <returns>True when it changes something.</returns>
    /// <example><code>ring |> Ring.takes (Spin.Hits 1)</code></example>
    let takes spin ring = spun spin ring <> ring

    /// <summary>
    /// The ring as the script says it.
    /// </summary>
    /// <param name="ring">The ring.</param>
    /// <returns>The words. A turn that was never written stays unwritten while it is nought.</returns>
    let private said ring =
        let first = rule.Match ring.First
        let number group = first.Groups[string group]
        let from = first.Index
        let words = ring.First
        let hits, steps = number "hits", number "steps"
        let tail = words.Substring(steps.Index + steps.Length - from, "<step>".Length)
        let head = words.Substring(0, hits.Index) + string ring.Hits + words.Substring(hits.Index + hits.Length, steps.Index - hits.Index - hits.Length) + string ring.Count + tail

        match ring.Joint, ring.Turn with
        | "", 0 -> head
        | "", turn -> $"{head} |> Part.turn {turn}<step>"
        | joint, turn -> $"{head}{joint}{turn}<step>"

    /// <summary>
    /// A ring back as it was when it was opened.
    /// </summary>
    /// <param name="ring">The ring.</param>
    /// <returns>The ring.</returns>
    /// <example><code>ring |> Ring.putBack</code></example>
    let putBack ring =
        match at ring.First 0 with
        | Some first -> { ring with Hits = first.Hits; Count = first.Count; Turn = first.Turn }
        | None -> ring

    /// <summary>
    /// What is to be written when the hand lets go.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="ring">The ring.</param>
    /// <returns>The replacement, and the ring once it is made. Nothing, when the script says so already, or says something else there now.</returns>
    /// <example><code>ring |> Ring.spun (Spin.Turn 1) |> Ring.kept text</code></example>
    let kept text ring =
        let there = String.length text >= ring.From + ring.Written.Length && (string text).Substring(ring.From, ring.Written.Length) = ring.Written
        let next = said ring

        match there with
        | true -> Verse.replaced ring.From ring.Written next |> Option.map (fun put -> put, { ring with Written = next })
        | false -> None

    /// <summary>
    /// The ring in words.
    /// </summary>
    /// <param name="ring">The ring.</param>
    /// <returns>How many hits on how many steps.</returns>
    /// <example><code>ring |> Ring.shown</code></example>
    let shown ring = $"{ring.Hits} on {ring.Count}"
