namespace Fandango.Scene

open System
open System.Text.RegularExpressions
open Fandango
open Fandango.Kernel
open Fonia
open Fonia.Music

/// <summary>
/// One word of a written way, which takes as many of its places as it needs.
/// </summary>
type Leg =
    | Lined of bars: int
    | Rounded of bars: int
    | Onward of bars: int
    | Again
    | Backwards
    | Eased of Feel
    | Flown of beats: float
    | InTurn of glide: float

/// <summary>
/// A place a way goes through.
/// </summary>
type Stop =
    {
        /// The character it is written at.
        Written: int
        /// Where it is.
        Spot: Spot
    }

/// <summary>
/// A way that a script writes out: a path, a flight, or places in turn.
/// </summary>
type Route =
    {
        /// Its words, in order.
        Legs: Leg list
        /// Its places, in order.
        Stops: Stop list
    }

module Route =

    let private place = @"(?:\([^()]*\)|Place\.(?!raised\b)\w+)"

    let private figure = @"(?<figure>\d+(?:\.\d+)?)"

    let private begins =
        Regex
            $@"Path\.(?<verb>line)\s+{place}\s+{place}\s+{figure}<bar>|Path\.(?<verb>round)\s+{place}\s+{figure}<bar>|Part\.(?<verb>launch)\s+{place}\s+{place}\s+{figure}<beat>|Part\.(?<verb>placeEach)\s*\[[^\]]*\](?:\s*\|>\s*Part\.glide\s+{figure}<beat>)?"

    let private goesOn =
        Regex $@"\G\s*\|>\s*Path\.(?:(?<verb>thenTo)\s+{place}\s+{figure}<bar>|(?<verb>again|backwards|smoothly|speedingUp|slowingDown|bouncing)\b)"

    /// <summary>
    /// The word a match of the script is.
    /// </summary>
    /// <param name="found">The match.</param>
    /// <returns>The word.</returns>
    let private leg found =
        let found = found :> Match

        let count =
            match found.Groups["figure"] with
            | taken when taken.Success -> Double.Parse(taken.Value, Globalization.CultureInfo.InvariantCulture)
            | _ -> 0.0

        match found.Groups["verb"].Value with
        | "line" -> Lined(int count)
        | "round" -> Rounded(int count)
        | "thenTo" -> Onward(int count)
        | "again" -> Again
        | "backwards" -> Backwards
        | "smoothly" -> Eased Smooth
        | "speedingUp" -> Eased SpeedingUp
        | "slowingDown" -> Eased SlowingDown
        | "bouncing" -> Eased Bouncing
        | "launch" -> Flown count
        | _ -> InTurn count

    /// <summary>
    /// The way that is written round a character of a script.
    /// </summary>
    /// <param name="stops">The places of the script, in order.</param>
    /// <param name="text">The script.</param>
    /// <param name="character">The character.</param>
    /// <returns>The way, or nothing when the character is in none, or in one with a place that is not in plain figures.</returns>
    /// <example><code>25 |> Route.at stops "Part.path (Path.line Place.far Place.near 16&lt;bar&gt;)"</code></example>
    let at stops text character =
        let text = string text

        begins.Matches text
        |> Seq.filter (fun first -> first.Index <= character)
        |> Seq.tryLast
        |> Option.bind (fun first ->
            let rest =
                (first.Index + first.Length)
                |> List.unfold (fun from ->
                    match goesOn.Match(text, int from) with
                    | next when next.Success && first.Groups["verb"].Value <> "launch" && first.Groups["verb"].Value <> "placeEach" -> Some(next, next.Index + next.Length)
                    | _ -> None)

            let whole = first :: rest
            let until = whole |> List.last |> fun last -> last.Index + last.Length
            let own = stops |> List.filter (fun stop -> stop.Written >= first.Index && stop.Written < until)
            let written = [ for part in whole do for one in Regex.Matches(part.Value, place) -> part.Index + one.Index ]

            match character < until && List.map _.Written own = written && not own.IsEmpty with
            | true -> Some { Legs = List.map leg whole; Stops = own }
            | false -> None)

    /// <summary>
    /// The voyage of a way, as Fandango itself makes it.
    /// </summary>
    /// <param name="route">The way.</param>
    /// <returns>The voyage, or nothing when Fandango refuses the way.</returns>
    /// <example><code>route |> Route.voyage</code></example>
    let voyage route =
        let exact beats = beats * 1.0<beat> |> Units.beatsOf |> Units.exactBeats |> Option.defaultValue (Time.ofInt 1)
        let along path rest = path |> Path.voyage |> Result.toOption |> Option.map (fun voyage -> voyage, rest)

        let next travelled leg =
            travelled
            |> Option.bind (fun (path, stops) ->
                match leg, path, stops with
                | Lined bars, _, first :: last :: rest -> Some(Path.line first.Spot last.Spot (bars * 1<bar>), rest)
                | Rounded bars, _, first :: rest -> Some(Path.round first.Spot (bars * 1<bar>), rest)
                | Onward bars, path, next :: rest -> Some(path |> Path.thenTo next.Spot (bars * 1<bar>), rest)
                | Again, path, rest -> Some(Path.again path, rest)
                | Backwards, path, rest -> Some(Path.backwards path, rest)
                | Eased Smooth, path, rest -> Some(Path.smoothly path, rest)
                | Eased SpeedingUp, path, rest -> Some(Path.speedingUp path, rest)
                | Eased SlowingDown, path, rest -> Some(Path.slowingDown path, rest)
                | Eased Bouncing, path, rest -> Some(Path.bouncing path, rest)
                | (Lined _ | Rounded _ | Onward _ | Flown _ | InTurn _), _, _ -> None)

        match route.Legs, route.Stops with
        | [ Flown beats ], [ first; last ] -> Some(Crossing(first.Spot, last.Spot, exact beats))
        | [ InTurn glide ], first :: _ ->
            let moving = glide |> max 0.05 |> min 1.0
            let spots = route.Stops |> List.map _.Spot

            let hop from until =
                match moving < 1.0 with
                | true -> Following(Crossing(from, until, exact moving), Crossing(until, until, exact (1.0 - moving)))
                | false -> Crossing(from, until, exact 1.0)

            List.zip spots (List.tail spots @ [ first.Spot ])
            |> List.map (fun (from, until) -> hop from until)
            |> List.reduce (fun before after -> Following(before, after))
            |> Repeating
            |> Some
        | legs, stops ->
            legs
            |> List.fold next (Some(Path.line Place.near Place.near 1<bar>, stops))
            |> Option.bind (fun (path, rest) -> along path rest)
            |> Option.filter (snd >> List.isEmpty)
            |> Option.map fst

    /// <summary>
    /// A way with one of its places somewhere else.
    /// </summary>
    /// <param name="written">The character the place is written at.</param>
    /// <param name="spot">Where it is now.</param>
    /// <param name="route">The way.</param>
    /// <returns>The way.</returns>
    /// <example><code>route |> Route.led 32 Place.left</code></example>
    let led written spot route =
        { route with
            Stops =
                route.Stops
                |> List.map (fun stop ->
                    match stop.Written = written with
                    | true -> { stop with Spot = spot }
                    | false -> stop) }

    /// <summary>
    /// A way whose places after a character stand further on in the script.
    /// </summary>
    /// <param name="character">The character.</param>
    /// <param name="further">How many characters further.</param>
    /// <param name="route">The way.</param>
    /// <returns>The way.</returns>
    /// <example><code>route |> Route.shifted 32 -4</code></example>
    let shifted character further route =
        { route with
            Stops =
                route.Stops
                |> List.map (fun stop ->
                    match stop.Written > character with
                    | true -> { stop with Written = stop.Written + further }
                    | false -> stop) }

    /// <summary>
    /// Where a sound on a voyage is while it is shown again and again, no slower than in eight seconds.
    /// </summary>
    /// <param name="seconds">The seconds it has been shown.</param>
    /// <param name="voyage">The voyage.</param>
    /// <returns>The beat of the voyage: as at 120 beats a minute, or faster when it is a long one, with a short rest at the end.</returns>
    /// <example><code>voyage |> Route.showing 2.0</code></example>
    let showing seconds voyage =
        let beats = Voyage.lasting voyage
        let takes = beats / 2.0 |> max 0.6 |> min 8.0

        let pause =
            match voyage with
            | Repeating _ -> 0.0
            | Staying _
            | Crossing _
            | Turning _
            | Following _
            | Voyage.Felt _
            | Reversed _ -> 0.6

        beats * (seconds % (takes + pause) / takes |> min 1.0)

    /// <summary>
    /// The line of a voyage through a room, with its places numbered in order.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <param name="voyage">The voyage.</param>
    /// <returns>What is drawn: the way itself, and its shadow on the floor where it leaves the floor.</returns>
    /// <example><code>voyage |> Route.drawn room</code></example>
    let drawn room voyage =
        let beats = Voyage.lasting voyage
        let last = 0.999999 * beats
        let spots = [ for step in 0..72 -> voyage |> Voyage.at (last * float step / 72.0) ]
        let line thick strength points = points |> List.pairwise |> List.map (fun (from, until) -> Figure.Line(from, until, thick, Parted 0, strength))

        let shadow =
            match spots |> List.exists (fun spot -> abs spot.Above > 0.02) with
            | true -> spots |> List.map (Board.shadow >> Dome.point room) |> line 1.0 0.28
            | false -> []

        shadow @ (spots |> List.map (Board.drawn >> Dome.point room) |> line 2.0 0.7)
