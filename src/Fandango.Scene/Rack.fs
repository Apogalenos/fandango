namespace Fandango.Scene

open System
open System.Text.RegularExpressions

/// <summary>
/// All the numbers of one sound or part, side by side under the hand.
/// </summary>
type Rack =
    {
        /// The character its name starts at, from nought.
        From: int
        /// Its name.
        Part: string
        /// Its numbers, each with what it is called.
        Dials: (string * Fader) list
        /// Which of them is held.
        Held: int
    }

module Rack =

    let private names = Regex(@"^let\s+(?:inline\s+|private\s+|rec\s+)*(?<name>\w+)", RegexOptions.Multiline)

    let private next = Regex(@"\n(?=[^\s)\]}|])")

    let private verb = Regex(@"(?<verb>\w+)\s*(=\s*)?$")

    let private humps = Regex "(?<=[a-z])(?=[A-Z])"

    /// <summary>
    /// What a number is called: what it is given to, or what its unit counts.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="fader">The number.</param>
    /// <returns>The words.</returns>
    let private called text fader =
        let { Fader.From = from; Gauge = gauge } = fader
        let given = verb.Match((string text).Substring(0, from))

        match gauge.Unit, given.Groups["verb"].Value with
        | "bpm", _ -> "tempo"
        | "bar", _ -> "length"
        | "degree", _ -> "direction"
        | "metre", _ -> "distance"
        | "row/beat", _ -> "rows a beat"
        | "Hz", "lowPassAt" -> "cutoff"
        | "Hz", "" -> "to"
        | "step", "" -> "over"
        | "dB", "" -> "volume"
        | "ms", "" -> "milliseconds"
        | "s", "" -> "seconds"
        | "pct", "" -> "percent"
        | "semi", "" -> "semitones"
        | unit, "" -> unit + "s"
        | "", "Q" -> "Q"
        | _, verb -> humps.Replace(verb, " ").ToLowerInvariant()

    /// <summary>
    /// Names of which no two are the same.
    /// </summary>
    /// <param name="names">The names.</param>
    /// <returns>The names, the second of a kind with a two after it, and so on.</returns>
    let private apart names =
        names
        |> List.mapi (fun index name ->
            match names |> List.truncate index |> List.filter ((=) name) |> List.length with
            | 0 -> name
            | before -> $"{name} {before + 1}")

    /// <summary>
    /// The numbers of the sound or part whose name stands at a character of a script, where it is given its name.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The numbers, the first of them held. Nothing where no name is given, or to something without a number.</returns>
    /// <example><code>5 |> Rack.at "let bass = sound |> Part.swing 58&lt;pct&gt; |> Part.volume -7.0&lt;dB&gt;"</code></example>
    let at text character =
        let text = string text

        names.Matches text
        |> Seq.tryFind (fun found ->
            let name = found.Groups["name"]
            name.Index <= character && character <= name.Index + name.Length && not (Fader.asleep text name.Index))
        |> Option.bind (fun found ->
            let name = found.Groups["name"]

            let until =
                match next.Match(text, found.Index) with
                | line when line.Success -> line.Index
                | _ -> text.Length

            match Fader.among text name.Index until with
            | [] -> None
            | faders ->
                Some
                    { From = name.Index
                      Part = name.Value
                      Dials = List.zip (faders |> List.map (called text) |> apart) faders
                      Held = 0 })

    /// <summary>
    /// The number that is held.
    /// </summary>
    /// <param name="rack">The numbers.</param>
    /// <returns>What it is called, and its fader.</returns>
    /// <example><code>rack |> Rack.held</code></example>
    let held rack = rack.Dials |> List.item rack.Held

    /// <summary>
    /// Another number taken into the hand.
    /// </summary>
    /// <param name="index">Which, from nought. Past the last comes the first.</param>
    /// <param name="rack">The numbers.</param>
    /// <returns>The numbers.</returns>
    /// <example><code>rack |> Rack.holding 2</code></example>
    let holding index rack =
        let count = List.length rack.Dials
        { rack with Held = (index % count + count) % count }

    /// <summary>
    /// The numbers with the held one moved.
    /// </summary>
    /// <param name="change">What becomes of its fader.</param>
    /// <param name="rack">The numbers.</param>
    /// <returns>The numbers.</returns>
    /// <example><code>rack |> Rack.moved (Fader.stepped Fader.coarse 1)</code></example>
    let moved change rack =
        { rack with
            Dials =
                rack.Dials
                |> List.mapi (fun index (name, fader) ->
                    match index = rack.Held with
                    | true -> name, change fader
                    | false -> name, fader) }

    /// <summary>
    /// The numbers as they were when they were opened.
    /// </summary>
    /// <param name="rack">The numbers.</param>
    /// <returns>The numbers.</returns>
    /// <example><code>rack |> Rack.putBack</code></example>
    let putBack rack =
        { rack with Dials = rack.Dials |> List.map (fun (name, fader) -> name, Fader.putBack fader) }

    /// <summary>
    /// What is to be written when the hand lets go.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="rack">The numbers.</param>
    /// <returns>The replacement, and the numbers once it is made. Nothing, when the script says so already, or says something else there now.</returns>
    /// <example><code>rack |> Rack.moved (Fader.stepped Fader.coarse 1) |> Rack.kept text</code></example>
    let kept text rack =
        let names, faders = List.unzip rack.Dials
        let first, last = List.head faders, List.last faders

        faders
        |> Fader.rewritten text first.From (last.From + String.length last.Written - first.From)
        |> Option.map (fun (put, faders) -> put, { rack with Dials = List.zip names faders })

    /// <summary>
    /// The held number in words.
    /// </summary>
    /// <param name="rack">The numbers.</param>
    /// <returns>What it is called, and what it says now.</returns>
    /// <example><code>rack |> Rack.shown</code></example>
    let shown rack =
        let name, fader = held rack
        $"{name} {Fader.shown fader}"

    let private between = " · "

    /// <summary>
    /// The number of a script that has a name, which is that of its sound or part and what it is called there.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="name">The name.</param>
    /// <returns>Its fader, or nothing when the script has no such number now.</returns>
    /// <example><code>"bass · volume" |> Rack.sought "let bass = sound |> Part.volume -7.0&lt;dB&gt;"</code></example>
    let sought text name =
        match (string name).Split(between, 2) with
        | [| part; dial |] ->
            names.Matches(string text)
            |> Seq.tryFind (fun found -> found.Groups["name"].Value = part && not (Fader.asleep text found.Index))
            |> Option.bind (fun found -> found.Groups["name"].Index |> at text)
            |> Option.bind (fun rack -> rack.Dials |> List.tryFind (fst >> (=) dial))
            |> Option.map (fun (_, fader) -> { fader with Title = string name })
        | _ -> None

    /// <summary>
    /// The name by which a number of a script is found again.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="fader">The number.</param>
    /// <returns>The name, or nothing for a number that no name leads back to.</returns>
    /// <example><code>25 |> Fader.at text |> Option.bind (Rack.named text)</code></example>
    let named text fader =
        let { Fader.From = from } = fader

        /// <summary>
        /// Whether a number stands where the one looked for stands.
        /// </summary>
        /// <param name="fader">The number.</param>
        /// <returns>True for the same one.</returns>
        let there { Fader.From = other } = other = from

        names.Matches(string text)
        |> Seq.takeWhile (fun found -> found.Index <= from)
        |> Seq.tryLast
        |> Option.bind (fun found -> found.Groups["name"].Index |> at text)
        |> Option.bind (fun rack -> rack.Dials |> List.tryFind (snd >> there) |> Option.map (fun (dial, _) -> rack.Part + between + dial))
        |> Option.filter (fun name -> name |> sought text |> Option.exists there)
