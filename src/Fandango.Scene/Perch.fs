namespace Fandango.Scene

open System
open System.Text.RegularExpressions
open Fandango
open Fandango.Kernel
open Fonia

/// <summary>
/// The side a room is looked at from.
/// </summary>
type View =
    | FromBehind
    | FromAbove

/// <summary>
/// A place written in a script, while the sound that stands there is held in the hand.
/// </summary>
type Perch =
    {
        /// The character it starts at, from nought.
        From: int
        /// The place as the script says it now, with the brackets about it.
        Written: string
        /// The place as the script said it when it was opened.
        First: string
        /// Where the hand holds it.
        Stands: Spot
        /// The side it is looked at from.
        View: View
        /// The name it is written under, and what it is.
        Title: string
        /// That name alone, or an empty text.
        Part: string
        /// The way it is a place of, or nothing for a place that stands by itself.
        Route: Route option
    }

module Perch =

    let names =
        [ "left", Place.left
          "right", Place.right
          "near", Place.near
          "far", Place.far
          "behind", Place.behind
          "behindAbove", Place.behindAbove ]

    let private furthest = 10.0

    let private number = @"-?\d+(?:\.\d+)?"

    let private place =
        let called = names |> List.map fst |> List.sortByDescending String.length |> String.concat "|"
        $@"Place\.(?:(?<name>{called})\b|at\s+(?<turn>{number})<degree>\s+(?<metres>{number})<metre>)(?:\s*\|>\s*Place\.raised\s+(?<height>{number})<metre>)?"

    let private places = Regex $@"(?<![\w.])(?:\(\s*{place}\s*\)|{place})(?![\w.])(?!\s*\)?\s*\|>\s*Place\.raised)"

    let private argued = Regex @"(?:[\w)\]""]|<\w+>)[ \t]*$"

    /// <summary>
    /// The spot that a match says.
    /// </summary>
    /// <param name="found">The match.</param>
    /// <returns>The spot, as Fandango itself reads it.</returns>
    let private spotted found =
        let found = found :> Match

        let figure group =
            match found.Groups[string group] with
            | taken when taken.Success -> float taken.Value
            | _ -> 0.0

        match names |> List.tryFind (fst >> (=) found.Groups["name"].Value) with
        | Some(_, spot) -> spot
        | None -> Place.at (figure "turn" * 1.0<degree>) (figure "metres" * 1.0<metre>)
        |> Place.raised (figure "height" * 1.0<metre>)

    /// <summary>
    /// The place that stands at a character of a script.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The place, or nothing when none is written there, or one that is not in plain figures.</returns>
    /// <example><code>22 |> Perch.at "let bass = sound |> Part.at Place.left"</code></example>
    let at text character =
        let all = places.Matches(string text)

        all
        |> Seq.tryFind (fun found -> found.Index <= character && character <= found.Index + found.Length)
        |> Option.filter (fun found -> not (Fader.asleep text found.Index))
        |> Option.map (fun found ->
            let part = (string text).Substring(0, found.Index) |> Fader.under |> Option.defaultValue ""

            { From = found.Index
              Written = found.Value
              First = found.Value
              Stands = spotted found
              View = FromBehind
              Title =
                match part with
                | "" -> "place"
                | name -> name + " · place"
              Part = part
              Route = found.Index |> Route.at [ for other in all -> { Stop.Written = other.Index; Spot = spotted other } ] text })

    /// <summary>
    /// The way a place belongs to, with the place where the hand holds it.
    /// </summary>
    /// <param name="perch">The place.</param>
    /// <returns>The way, or nothing for a place that stands by itself.</returns>
    /// <example><code>perch |> Perch.route</code></example>
    let route perch =
        perch.Route |> Option.map (Route.led perch.From perch.Stands)

    /// <summary>
    /// The places of its way, with the numbers they have in it.
    /// </summary>
    /// <param name="perch">The place.</param>
    /// <returns>The numbers from one, the places, and whether each is the one that is held.</returns>
    /// <example><code>perch |> Perch.stops</code></example>
    let stops perch =
        perch
        |> route
        |> Option.map _.Stops
        |> Option.defaultValue []
        |> List.mapi (fun index stop -> index + 1, stop.Spot, stop.Written = perch.From)

    /// <summary>
    /// Another place of the same way, taken into the hand.
    /// </summary>
    /// <param name="number">Its number in the way, from one.</param>
    /// <param name="text">The script.</param>
    /// <param name="perch">The place that is held.</param>
    /// <returns>The other place, looked at from the same side, or the same one when there is none.</returns>
    /// <example><code>perch |> Perch.hopped 2 text</code></example>
    let hopped number text perch =
        perch.Route
        |> Option.bind (fun route -> route.Stops |> List.tryItem (number - 1))
        |> Option.bind (fun stop -> stop.Written |> at text)
        |> Option.map (fun other -> { other with View = perch.View })
        |> Option.defaultValue perch

    /// <summary>
    /// How many characters the place takes in the script.
    /// </summary>
    /// <param name="perch">The place.</param>
    /// <returns>The number.</returns>
    /// <example><code>perch |> Perch.length</code></example>
    let length perch = String.length perch.Written

    /// <summary>
    /// The direction and the distance of a spot over the floor.
    /// </summary>
    /// <param name="spot">The spot.</param>
    /// <returns>The degrees, clockwise from the front, and the metres.</returns>
    let private bearing spot =
        let turn = atan2 spot.Right spot.Front * 180.0 / Math.PI
        (turn + 360.0) % 360.0, sqrt (spot.Right * spot.Right + spot.Front * spot.Front)

    /// <summary>
    /// A spot brought to figures a person would write.
    /// </summary>
    /// <param name="turnStep">The step its direction keeps to, in degrees.</param>
    /// <param name="step">The step its distance and its height keep to, in metres.</param>
    /// <param name="spot">The spot.</param>
    /// <returns>The spot, which is written and read again as it is.</returns>
    let private settled turnStep step spot =
        let kept decimals step value =
            Math.Round(step * round (float value / step), int decimals)

        let turn, metres = bearing spot

        let turn, metres =
            match kept 2 step metres with
            | 0.0 -> 0.0, 0.0
            | metres -> kept 1 turnStep turn % 360.0, metres

        Place.at (turn * 1.0<degree>) (metres * 1.0<metre>)
        |> Place.raised (kept 2 step spot.Above * 1.0<metre>)

    /// <summary>
    /// How far two spots are from each other.
    /// </summary>
    /// <param name="one">The one.</param>
    /// <param name="other">The other.</param>
    /// <returns>The metres.</returns>
    let private between one other =
        Board.away
            { Right = one.Right - other.Right
              Front = one.Front - other.Front
              Above = one.Above - other.Above }

    /// <summary>
    /// A spot a hand has led near one that has a name, brought to it.
    /// </summary>
    /// <param name="spot">The spot.</param>
    /// <returns>The spot with the name, over the floor at least, or the same one.</returns>
    let private drawnIn spot =
        let whole = names |> List.map snd
        let over = whole |> List.filter (fun named -> named.Above = 0.0) |> List.map (fun named -> { named with Above = spot.Above })

        whole @ over
        |> List.tryFind (fun named -> between named spot < 0.09 * max 1.0 (Board.away named) && Board.away named <= furthest)
        |> Option.defaultValue spot

    /// <summary>
    /// The furthest the hand can lead a place, which one that is written further away does not have to come nearer for.
    /// </summary>
    /// <param name="perch">The place.</param>
    /// <returns>The metres.</returns>
    let private reach perch = Board.away perch.Stands |> max furthest

    /// <summary>
    /// The direction the room is seen from.
    /// </summary>
    /// <param name="perch">The place.</param>
    /// <returns>The direction.</returns>
    /// <example><code>perch |> Perch.look</code></example>
    let look perch =
        match perch.View with
        | FromBehind -> Board.behind
        | FromAbove -> Board.overhead

    /// <summary>
    /// A place looked at from the other side.
    /// </summary>
    /// <param name="perch">The place.</param>
    /// <returns>The place.</returns>
    /// <example><code>perch |> Perch.turned</code></example>
    let turned perch =
        match perch.View with
        | FromBehind -> { perch with View = FromAbove }
        | FromAbove -> { perch with View = FromBehind }

    /// <summary>
    /// A place led over the floor by its shadow, at the height it has.
    /// </summary>
    /// <param name="across">How far to the right of the listener the hand is on the page.</param>
    /// <param name="up">How far above the listener.</param>
    /// <param name="perch">The place.</param>
    /// <returns>The place, by whole degrees and twentieths of a metre, or one with a name when it is near.</returns>
    /// <example><code>perch |> Perch.led (0.4, 0.1)</code></example>
    let led (across, up) perch =
        let look, most = look perch, reach perch
        { perch with Stands = (across, up) |> Board.pointed look most perch.Stands.Above |> drawnIn |> settled 1.0 0.05 }

    /// <summary>
    /// A place lifted, or lowered, to the height of the hand.
    /// </summary>
    /// <param name="up">How far above the listener the hand is on the page, seen from behind.</param>
    /// <param name="perch">The place.</param>
    /// <returns>The place, by twentieths of a metre.</returns>
    /// <example><code>perch |> Perch.lifted 0.9</code></example>
    let lifted up perch =
        let raised = perch.Stands |> Board.lifted Board.behind (reach perch) up |> drawnIn
        { perch with Stands = { perch.Stands with Above = (settled 1.0 0.05 raised).Above } }

    /// <summary>
    /// A place moved by steps.
    /// </summary>
    /// <param name="finely">Whether by two hundredths of a metre in place of a tenth.</param>
    /// <param name="across">How many steps to the right.</param>
    /// <param name="ahead">How many steps to the front.</param>
    /// <param name="up">How many steps up.</param>
    /// <param name="perch">The place.</param>
    /// <returns>The place.</returns>
    /// <example><code>perch |> Perch.stepped false 1 0 0</code></example>
    let stepped finely across ahead up perch =
        let most = reach perch

        let step, turnStep, lengthStep =
            match finely with
            | true -> 0.02, 0.1, 0.01
            | false -> 0.1, 1.0, 0.05

        let { Right = right; Front = front; Above = above } = perch.Stands

        let next =
            match across, ahead with
            | 0, 0 -> { perch.Stands with Above = Math.Round(above + step * float up, 2) }
            | _, _ ->
                let moved = { Right = right + step * float across; Front = front + step * float ahead; Above = 0.0 } |> settled turnStep lengthStep
                { moved with Above = above }

        match Board.away next <= most + 1e-6 with
        | true -> { perch with Stands = next }
        | false -> perch

    /// <summary>
    /// A place back where it was when it was opened.
    /// </summary>
    /// <param name="perch">The place.</param>
    /// <returns>The place.</returns>
    /// <example><code>perch |> Perch.putBack</code></example>
    let putBack perch =
        let first = perch.First |> places.Match |> spotted
        { perch with Stands = first }

    /// <summary>
    /// Where the script says the place is, wherever the hand holds it.
    /// </summary>
    /// <param name="perch">The place.</param>
    /// <returns>The spot.</returns>
    /// <example><code>perch |> Perch.written</code></example>
    let written perch =
        perch.Written |> places.Match |> spotted

    /// <summary>
    /// Whether two spots are written alike.
    /// </summary>
    /// <param name="one">The one.</param>
    /// <param name="other">The other.</param>
    /// <returns>True when they are the same but for the last figures of a computer.</returns>
    let private same one other = between one other < 1e-6

    /// <summary>
    /// The name of the place a sound stands at or over.
    /// </summary>
    /// <param name="spot">The spot.</param>
    /// <returns>The name and the height above it, or nothing.</returns>
    let private named spot =
        names
        |> List.tryFind (snd >> same spot)
        |> Option.map (fun (name, _) -> name, 0.0)
        |> Option.orElseWith (fun () -> names |> List.tryFind (snd >> same { spot with Above = 0.0 }) |> Option.map (fun (name, _) -> name, spot.Above))

    /// <summary>
    /// A number of metres as a person would write it.
    /// </summary>
    /// <param name="metres">The number.</param>
    /// <returns>One decimal, or two where they are needed.</returns>
    let private metred metres =
        (Math.Round(decimal metres, 2) + 0.0m).ToString("0.0#", Globalization.CultureInfo.InvariantCulture)

    /// <summary>
    /// A direction in degrees, with the decimals it needs.
    /// </summary>
    /// <param name="decimals">How many it has at least, and may have.</param>
    /// <param name="turn">The degrees.</param>
    /// <returns>The number.</returns>
    let private degreed decimals turn =
        (Math.Round(decimal turn, 1) % 360.0m).ToString(string decimals, Globalization.CultureInfo.InvariantCulture)

    /// <summary>
    /// A spot as a line of a script says it.
    /// </summary>
    /// <param name="spot">The spot.</param>
    /// <returns>The words, without brackets.</returns>
    let private said spot =
        let words, height =
            match named spot with
            | Some(name, height) -> "Place." + name, height
            | None ->
                let turn, metres = bearing spot
                $"""Place.at {degreed "0.0" turn}<degree> {metred metres}<metre>""", spot.Above

        match metred height with
        | "0.0" -> words
        | raised -> $"{words} |> Place.raised {raised}<metre>"

    /// <summary>
    /// What the script says when the hand lets go. A place put back where it was is written as it was.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="perch">The place.</param>
    /// <returns>The words, in brackets where the script needs them.</returns>
    let private worded text perch =
        let stands words = words |> places.Match |> spotted |> same perch.Stands

        match stands perch.First, stands perch.Written with
        | true, _ -> perch.First
        | false, true -> perch.Written
        | false, false ->
            let words = said perch.Stands
            let before = (string text).Substring(0, perch.From)

            match perch.First.StartsWith '(', words.Contains ' ' && argued.IsMatch before with
            | true, _
            | _, true -> $"({words})"
            | false, false -> words

    /// <summary>
    /// Whether the script still says the place where it was opened.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="perch">The place.</param>
    /// <returns>True when it does.</returns>
    let private there text perch =
        (string text).AsSpan().Slice(min perch.From (String.length text)).StartsWith(perch.Written.AsSpan(), StringComparison.Ordinal)

    /// <summary>
    /// What is to be written when the hand lets go.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="perch">The place.</param>
    /// <returns>The replacement, and the place once it is made. Nothing, when the script says so already, or says something else there now.</returns>
    /// <example><code>perch |> Perch.led (0.4, 0.1) |> Perch.kept "let bass = sound |> Part.at Place.left"</code></example>
    let kept text perch =
        match there text perch with
        | false -> None
        | true ->
            match worded text perch with
            | same when same = perch.Written -> None
            | put ->
                Some(
                    { Start = perch.From
                      Gone = String.length perch.Written
                      Put = put },
                    { perch with
                        Written = put
                        Route =
                            perch.Route
                            |> Option.map (Route.led perch.From perch.Stands >> Route.shifted perch.From (String.length put - String.length perch.Written)) }
                )

    /// <summary>
    /// The script with another place in place of the one held, by which the notes that stand there are found.
    /// </summary>
    /// <param name="turn">The direction of the other place, in degrees.</param>
    /// <param name="metres">Its distance.</param>
    /// <param name="text">The script.</param>
    /// <param name="perch">The place.</param>
    /// <returns>The script.</returns>
    /// <example><code>perch |> Perch.asking 211.0390625 7.3203125 "let bass = sound |> Part.at Place.left"</code></example>
    let asking turn metres text perch =
        (string text).Remove(perch.From, String.length perch.Written).Insert(perch.From, $"(Place.at {string (turn + 0.0)}<degree> {string (metres + 0.0)}<metre>)")

    /// <summary>
    /// Whether the place is another one than the script says.
    /// </summary>
    /// <param name="perch">The place.</param>
    /// <returns>True when the hand has moved it since it was written.</returns>
    /// <example><code>perch |> Perch.moved</code></example>
    let moved perch =
        perch.Written |> places.Match |> spotted |> same perch.Stands |> not

    /// <summary>
    /// The place as it is shown.
    /// </summary>
    /// <param name="perch">The place.</param>
    /// <returns>Its name, or its direction and its distance, and how high it is.</returns>
    /// <example><code>perch |> Perch.shown</code></example>
    let shown perch =
        let words, height =
            match named perch.Stands with
            | Some(name, height) -> name, height
            | None ->
                let turn, metres = bearing perch.Stands
                $"""{degreed "0.#" turn}° · {metred metres} m""", perch.Stands.Above

        match metred (abs height), height > 0.0 with
        | "0.0", _ -> words
        | metres, true -> $"{words} · {metres} m up"
        | metres, false -> $"{words} · {metres} m down"

    /// <summary>
    /// How far the room is turned to the view a place is looked at from.
    /// </summary>
    /// <param name="perch">The place.</param>
    /// <returns>Nought from behind, and one from above.</returns>
    /// <example><code>perch |> Perch.tilted</code></example>
    let tilted perch =
        match perch.View with
        | FromBehind -> 0.0
        | FromAbove -> 1.0

    /// <summary>
    /// How high a height is drawn on a scale beside the room, which is as wide as the picture near the ears and closer far from them.
    /// </summary>
    /// <param name="above">The height, in metres above the ears.</param>
    /// <returns>The place on the scale: one for one metre, and less than one and six tenths for the highest.</returns>
    /// <example><code>2.0 |> Perch.tall</code></example>
    let tall above =
        let _, _, height = Board.drawn { Right = 0.0; Front = 0.0; Above = above }
        height

    /// <summary>
    /// A place put at a height of the scale beside the room.
    /// </summary>
    /// <param name="height">The place on the scale: the way back of <c>Perch.tall</c>.</param>
    /// <param name="perch">The place.</param>
    /// <returns>The place, by twentieths of a metre, as high as it can be over its place of the floor.</returns>
    /// <example><code>perch |> Perch.slid 0.5</code></example>
    let slid height perch =
        let most, spot = reach perch, perch.Stands
        let highest = most * most - spot.Right * spot.Right - spot.Front * spot.Front |> max 0.0 |> sqrt

        let metres =
            match abs height <= 1.0 with
            | true -> abs height
            | false -> 0.6 / (1.6 - abs height |> max 0.01)

        let raised = { spot with Above = float (sign height) * min highest metres }
        { perch with Stands = { spot with Above = (settled 1.0 0.05 raised).Above } }

    /// <summary>
    /// How large the room can be drawn so that it fills its page: as large as the dome itself lets it, and smaller only when a place that is written lies far outside.
    /// </summary>
    /// <param name="least">The least radius of the circle of the ears.</param>
    /// <param name="most">The greatest.</param>
    /// <param name="aside">How far a place may lie to either side of the middle.</param>
    /// <param name="up">How far it may lie over the middle.</param>
    /// <param name="down">How far it may lie under it.</param>
    /// <param name="perch">The place, of which what is written counts and not where the hand is, so that the room keeps still under it.</param>
    /// <returns>The radius.</returns>
    /// <example><code>perch |> Perch.fitting 60.0 128.0 152.0 (132.0, 66.0)</code></example>
    let fitting least most aside (up, down) perch =
        let look = look perch

        written perch :: (stops perch |> List.filter (fun (_, _, own) -> not own) |> List.map (fun (_, spot, _) -> spot))
        |> List.map (Board.drawn >> Board.seenFrom look)
        |> List.collect (fun sight ->
            let high =
                match sight.Up > 0.0 with
                | true -> up
                | false -> down

            [ aside / max 0.01 (abs sight.Across); high / max 0.01 (abs sight.Up) ])
        |> List.fold min most
        |> max least
