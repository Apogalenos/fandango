namespace Fandango.Scene

open System
open System.Text.RegularExpressions

/// <summary>
/// What the blocks of a list are.
/// </summary>
[<RequireQualifiedAccess>]
type Blocks =
    | Sections
    | Parts
    | Bars

/// <summary>
/// One thing of a list.
/// </summary>
type Brick =
    {
        /// How the script says it.
        Says: string
        /// How many bars it lasts, if the script tells.
        Bars: int option
        /// A number of its own, by which it is known while it moves.
        Own: int
    }

/// <summary>
/// The sections of a song, the parts of a section or the bars of a part, while they are held in the hand.
/// </summary>
type Suite =
    {
        /// The character it starts at, from nought.
        From: int
        /// What the script says now.
        Written: string
        /// What it said when it was opened.
        First: string
        /// What its blocks are.
        Of: Blocks
        /// The blocks, in order.
        Things: Brick list
        /// Which of them is held.
        Held: int
        /// What else could be put in, with the bars it lasts.
        Offers: (string * int option) list
        /// What it is, and the name it is written under.
        Title: string
        /// The name of the part whose bars they are, or an empty text.
        Part: string
    }

/// <summary>
/// What a hand does to the blocks.
/// </summary>
[<RequireQualifiedAccess>]
type Shove =
    | Hold of index: int
    | To of index: int
    | Twice
    | Away
    | Add of says: string
    | Turn of count: int

module Suite =

    let private token = Regex "\"[^\"\\n]*\"|//[^\\n]*|[\\[\\]();]"

    let private together = Regex @"\G\s*\|>\s*Bars\.together\s+(?<bars>\d+)<bar>"

    let private inOrder = Regex @"\G\s*\|>\s*(?:List\.map\s+(?<by>\w+)\s*\|>\s*)?Song\.inOrder\b"

    let private ordering = Regex @"Part\.order\s*$"

    let private plain = Regex @"^\w+$"

    let private bar = Regex @"^(?<number>\d+)<bar>$"

    let private made = Regex @"^(?:for|if|match|yield)\b|\.\.|->|\n|//"

    let private bound = Regex(@"^[ \t]*let\s+(?:rec\s+)?(?<name>\w+)", RegexOptions.Multiline)

    let private case = Regex @"\|\s*(?<name>\w+)\s*->"

    let private lasting = Regex @"Bars\.together\s+(?<bars>\d+)<bar>"

    /// <summary>
    /// All lists of a script, with the things in them.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <returns>For each where it starts, where it ends, and its things as they are written.</returns>
    let private lists text =
        let text = string text

        let read (open', found) (sign, at) =
            match sign, open' with
            | ("[" | "("), _ -> (sign, at, []) :: open', found
            | ";", (outer, from, cuts) :: rest -> (outer, from, at :: cuts) :: rest, found
            | "]", ("[", from, cuts) :: rest ->
                let edges = from :: List.rev cuts @ [ at ]
                rest, (from, at + 1, edges |> List.pairwise |> List.map (fun (one, other) -> text.Substring(one + 1, other - one - 1).Trim())) :: found
            | ")", ("(", _, _) :: rest -> rest, found
            | _, _ -> open', found

        token.Matches text |> Seq.map (fun piece -> piece.Value, piece.Index) |> Seq.fold read ([], []) |> snd

    /// <summary>
    /// The things a script binds, each with the words it is bound to.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <returns>The names and their words.</returns>
    let private bindings text =
        let text = string text
        let found = [ for one in bound.Matches text -> one.Groups["name"].Value, one.Index ]
        let ends = (found |> List.map snd |> List.skip (min 1 (List.length found))) @ [ text.Length ]
        List.zip (List.truncate (List.length ends) found) (List.truncate (List.length found) ends) |> List.map (fun ((name, from), until) -> name, text.Substring(from, until - from))

    /// <summary>
    /// The bars that some words say a section lasts.
    /// </summary>
    /// <param name="words">The words.</param>
    /// <returns>The bars, if they say so.</returns>
    let private barsOf words =
        let found = lasting.Match(string words)

        match found.Success with
        | true -> Some(int found.Groups["bars"].Value)
        | false -> None

    /// <summary>
    /// The sections that a list can hold: the cases of the function it is mapped by, or whatever the script binds to parts together.
    /// </summary>
    /// <param name="by">The name of the function, or an empty text.</param>
    /// <param name="text">The script.</param>
    /// <returns>The names and their bars.</returns>
    let private sections by text =
        match by, bindings text with
        | "", all -> all |> List.choose (fun (name, words) -> barsOf words |> Option.filter (fun _ -> not (words.Contains "Song.inOrder")) |> Option.map (fun bars -> name, Some bars))
        | by, all ->
            all
            |> List.filter (fst >> (=) by)
            |> List.collect (fun (_, words) ->
                let cases = [ for one in case.Matches words -> one.Groups["name"].Value, one.Index ]
                let ends = (cases |> List.skip (min 1 (List.length cases)) |> List.map snd) @ [ words.Length ]
                List.zip cases (List.truncate (List.length cases) ends) |> List.map (fun ((name, from), until) -> name, barsOf (words.Substring(from, until - from))))

    /// <summary>
    /// The list that is written at a character of a script.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The blocks, held at the one that stands there, or nothing. A list that is worked out, that runs over several lines, or that is no order and no section is left alone.</returns>
    /// <example><code>14 |> Suite.at "let song = [ Verse; Chorus ] |> List.map play |> Song.inOrder 120.0&lt;bpm&gt;"</code></example>
    let at text character =
        let text = string text
        let all = lists text

        let read (from, until, things) =
            let before = text.Substring(0, from)
            let under = Fader.under before |> Option.defaultValue ""
            let order, parts = inOrder.Match(text, until), together.Match(text, until)

            let laid kind known offers title part =
                let written = text.Substring(from, until - from)
                let inside = character - from

                let counted (deep, count) sign =
                    match sign, deep with
                    | ('(' | '['), _ -> deep + 1, count
                    | (')' | ']'), _ -> deep - 1, count
                    | ';', 1 -> deep, count + 1
                    | _, _ -> deep, count

                let held = written |> Seq.truncate inside |> Seq.fold counted (0, 0) |> snd

                Some
                    { From = from
                      Written = written
                      First = written
                      Of = kind
                      Things = things |> List.mapi (fun index says -> { Says = says; Bars = known says; Own = index })
                      Held = min held (List.length things - 1)
                      Offers = offers
                      Title = title
                      Part = part }

            match things |> List.exists (fun says -> says = "" || made.IsMatch says) || Fader.asleep text from with
            | true -> None
            | false ->
                match order.Success, parts.Success, (ordering.Match before).Success with
                | true, _, _ when things |> List.forall plain.IsMatch ->
                    let known = sections order.Groups["by"].Value text
                    let bars says = known |> List.tryFind (fst >> (=) says) |> Option.bind snd

                    match things |> List.forall (fun says -> known |> List.exists (fst >> (=) says)) with
                    | true -> laid Blocks.Sections bars known "order of the sections" ""
                    | false -> None
                | _, true, _ ->
                    let bars = Some(int parts.Groups["bars"].Value)

                    let offers =
                        all
                        |> List.filter (fun (_, until, _) -> (together.Match(text, until)).Success)
                        |> List.rev
                        |> List.collect (fun (_, _, things) -> things)
                        |> List.distinct
                        |> List.filter (fun says -> says <> "" && says.Length <= 28 && not (made.IsMatch says))
                        |> List.map (fun says -> says, bars)

                    let section =
                        case.Matches(before.Substring(max 0 (before.LastIndexOf "let ")))
                        |> Seq.tryLast
                        |> Option.map _.Groups["name"].Value
                        |> Option.defaultValue under

                    laid Blocks.Parts (fun _ -> bars) offers $"{section} · parts together" ""
                | _, _, true when things |> List.forall bar.IsMatch ->
                    let numbers = things |> List.map (fun says -> int (bar.Match says).Groups["number"].Value)
                    let offers = [ for number in 1 .. max 8 (List.max numbers) -> $"{number}<bar>", Some 1 ]
                    laid Blocks.Bars (fun _ -> Some 1) offers $"{under} · order of its bars" under
                | _, _, _ -> None

        all
        |> List.filter (fun (from, until, _) -> from <= character && character <= until)
        |> List.sortBy (fun (from, until, _) -> until - from)
        |> List.tryPick read

    /// <summary>
    /// What a hand has done.
    /// </summary>
    /// <param name="shove">What the hand does.</param>
    /// <param name="suite">The blocks.</param>
    /// <returns>The blocks. The last one cannot be taken away, and the order of parts that play together means nothing.</returns>
    /// <example><code>suite |> Suite.shoved Shove.Twice</code></example>
    let shoved shove suite =
        let count = List.length suite.Things
        let own = 1 + (suite.Things |> List.map _.Own |> List.max)
        let held = suite.Things |> List.item suite.Held

        match shove, suite.Of with
        | Shove.Hold index, _ -> { suite with Held = index |> max 0 |> min (count - 1) }
        | (Shove.To _ | Shove.Twice), Blocks.Parts -> suite
        | Shove.To index, (Blocks.Sections | Blocks.Bars) ->
            let index = index |> max 0 |> min (count - 1)
            { suite with Things = suite.Things |> List.removeAt suite.Held |> List.insertAt index held; Held = index }
        | Shove.Twice, (Blocks.Sections | Blocks.Bars) -> { suite with Things = suite.Things |> List.insertAt (suite.Held + 1) { held with Own = own }; Held = suite.Held + 1 }
        | Shove.Away, _ when count = 1 -> suite
        | Shove.Away, _ -> { suite with Things = suite.Things |> List.removeAt suite.Held; Held = min suite.Held (count - 2) }
        | Shove.Add says, kind ->
            let there = suite.Things |> List.exists (fun block -> block.Says = says)

            match suite.Offers |> List.tryFind (fst >> (=) says), kind = Blocks.Parts && there with
            | Some(_, bars), false -> { suite with Things = suite.Things |> List.insertAt (suite.Held + 1) { Says = says; Bars = bars; Own = own }; Held = suite.Held + 1 }
            | Some _, true
            | None, _ -> suite
        | Shove.Turn count, _ ->
            let free =
                suite.Offers
                |> List.filter (fun (says, _) -> suite.Of <> Blocks.Parts || says = held.Says || not (suite.Things |> List.exists (fun block -> block.Says = says)))

            match free |> List.tryFindIndex (fst >> (=) held.Says) with
            | Some index ->
                let says, bars = free[(index + count + List.length free) % List.length free]
                { suite with Things = suite.Things |> List.updateAt suite.Held { held with Says = says; Bars = bars } }
            | None -> suite

    /// <summary>
    /// Whether a hand can do something to the blocks.
    /// </summary>
    /// <param name="shove">What it would do.</param>
    /// <param name="suite">The blocks.</param>
    /// <returns>True when it changes something.</returns>
    /// <example><code>suite |> Suite.takes Shove.Away</code></example>
    let takes shove suite = shoved shove suite <> suite

    /// <summary>
    /// The parts of the whole width that the blocks take when they lie one after another, each as long as its bars. A short one keeps room for a finger.
    /// </summary>
    /// <param name="suite">The blocks.</param>
    /// <returns>For each where it starts and how wide it is, the whole being one.</returns>
    /// <example><code>suite |> Suite.spans</code></example>
    let spans suite =
        let known = suite.Things |> List.choose _.Bars

        let usual =
            match known with
            | [] -> 1.0
            | known -> known |> List.averageBy float

        let wide = suite.Things |> List.map (fun block -> block.Bars |> Option.map float |> Option.defaultValue usual)
        let least = 0.5 * List.sum wide / float (List.length wide)
        let wide = wide |> List.map (max least)
        let whole = List.sum wide
        let from = wide |> List.scan (+) 0.0 |> List.truncate (List.length wide)
        List.zip from wide |> List.map (fun (from, wide) -> from / whole, wide / whole)

    /// <summary>
    /// The place in the row that a held block belongs to while it is carried.
    /// </summary>
    /// <param name="middle">Where its middle is now, the whole row being one.</param>
    /// <param name="suite">The blocks.</param>
    /// <returns>Which place, from nought.</returns>
    /// <example><code>suite |> Suite.nearest 0.7</code></example>
    let nearest middle suite =
        [ 0 .. List.length suite.Things - 1 ]
        |> List.minBy (fun index ->
            let from, wide = suite |> shoved (Shove.To index) |> spans |> List.item index
            abs (from + wide / 2.0 - middle))

    /// <summary>
    /// The blocks as the script says them.
    /// </summary>
    /// <param name="suite">The blocks.</param>
    /// <returns>The words.</returns>
    let private said suite =
        let room =
            match suite.First.StartsWith "[ " with
            | true -> " "
            | false -> ""

        let things = suite.Things |> List.map _.Says |> String.concat "; "
        $"[{room}{things}{room}]"

    /// <summary>
    /// The blocks back as they were when they were opened.
    /// </summary>
    /// <param name="suite">The blocks.</param>
    /// <returns>The blocks.</returns>
    /// <example><code>suite |> Suite.putBack</code></example>
    let putBack suite =
        let first =
            lists suite.First
            |> List.tryFind (fun (from, _, _) -> from = 0)
            |> Option.map (fun (_, _, things) -> things)
            |> Option.defaultValue []

        let lasting says =
            match suite.Of with
            | Blocks.Sections -> suite.Offers |> List.tryFind (fst >> (=) says) |> Option.bind snd
            | Blocks.Parts
            | Blocks.Bars -> (List.head suite.Things).Bars

        match suite.Things |> List.map _.Says = first with
        | true -> suite
        | false ->
            { suite with
                Things = first |> List.mapi (fun index says -> { Says = says; Bars = lasting says; Own = index })
                Held = min suite.Held (List.length first - 1) }

    /// <summary>
    /// What is to be written when the hand lets go.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="suite">The blocks.</param>
    /// <returns>The replacement, and the blocks once it is made. Nothing, when the script says so already, or says something else there now.</returns>
    /// <example><code>suite |> Suite.shoved Shove.Twice |> Suite.kept text</code></example>
    let kept text suite =
        let text = string text
        let there = text.Length >= suite.From + suite.Written.Length && text.Substring(suite.From, suite.Written.Length) = suite.Written
        let next = said suite

        match there, suite.Written |> lists |> List.exists (fun (from, _, things) -> from = 0 && things = List.map _.Says suite.Things) with
        | true, false -> Verse.replaced suite.From suite.Written next |> Option.map (fun put -> put, { suite with Written = next })
        | true, true
        | false, _ -> None

    /// <summary>
    /// The held block in words.
    /// </summary>
    /// <param name="suite">The blocks.</param>
    /// <returns>What it is, and the bars it takes.</returns>
    /// <example><code>suite |> Suite.shown</code></example>
    let shown suite =
        let block = suite.Things |> List.item suite.Held
        let before = suite.Things |> List.truncate suite.Held |> List.map _.Bars

        match suite.Of, block.Bars with
        | Blocks.Sections, Some bars when before |> List.forall _.IsSome ->
            let from = 1 + List.sumBy (Option.defaultValue 0) before

            match bars with
            | 1 -> $"{block.Says} · bar {from}"
            | bars -> $"{block.Says} · bars {from} to {from + bars - 1}"
        | Blocks.Bars, _ ->
            let number = (bar.Match block.Says).Groups["number"].Value
            $"Bar {suite.Held + 1} plays bar {number}"
        | (Blocks.Sections | Blocks.Parts), _ -> block.Says

    /// <summary>
    /// All of them in words.
    /// </summary>
    /// <param name="suite">The blocks.</param>
    /// <returns>How many there are, and how many bars they last.</returns>
    /// <example><code>suite |> Suite.told</code></example>
    let told suite =
        let count = List.length suite.Things
        let bars = suite.Things |> List.map _.Bars

        match suite.Of with
        | Blocks.Sections when bars |> List.forall _.IsSome -> $"{count} sections · {bars |> List.sumBy (Option.defaultValue 0)} bars"
        | Blocks.Sections -> $"{count} sections"
        | Blocks.Parts -> $"{count} parts for {bars |> List.head |> Option.defaultValue 1} bars"
        | Blocks.Bars -> $"{count} bars"
