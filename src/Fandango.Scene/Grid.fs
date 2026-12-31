namespace Fandango.Scene

open System
open System.Text.RegularExpressions
open Fandango.Reading

/// <summary>
/// What the steps of a quoted text say.
/// </summary>
type Sort =
    | Hits
    | Strengths
    | Pedal
    | Notes

/// <summary>
/// One step of a bar as it is played.
/// </summary>
type Step =
    {
        /// The character of the text its word starts at, from nought.
        At: int
        /// Its word.
        Word: string
        /// How many times the text plays this one word.
        Times: int
    }

/// <summary>
/// A quoted text of notes, hits, strengths or pedal, while all its steps are open under the hand.
/// </summary>
type Grid =
    {
        /// The character the text starts at, from nought, after its quotation mark.
        From: int
        /// The text as the script says it now.
        Written: string
        /// The text as the script said it when it was opened.
        First: string
        /// The text as the hand has it.
        Stands: string
        /// What its steps say.
        Sort: Sort
        /// The open bar, from nought.
        Bar: int
        /// The step the hand is at, from nought.
        Step: int
        /// The key the hand is at, in a text of notes.
        Pitch: int
        /// The lowest octave that is seen, in a text of notes.
        Lowest: int
        /// Whether a word that is played several times is changed in this one place only.
        Alone: bool
        /// How many hits a touch writes in a step.
        Brush: int
        /// What it is called.
        Title: string
        /// The part, or an empty text.
        Part: string
    }

/// <summary>
/// What a hand does to the steps of a text.
/// </summary>
type Dab =
    | Bar of int
    | Step of int
    | Paint of step: int * value: int
    | Key of step: int * number: int
    | Hold of steps: int
    | Finer
    | Coarser
    | Alone of bool
    | Brush of int
    | Octave of int

module Grid =

    let octaves = 1

    let rolls = 4

    let private most = 64

    let private verb = Regex(@"(?<verb>\w+)\s*\(?\s*$")

    let private struck = Regex(@"^""\s*\|>\s*Hits\.on\b")

    let private piped = Regex(@"^""\s*\|>")

    /// <summary>
    /// Where each step of each bar is written, as the readers of the four notations find it.
    /// </summary>
    /// <param name="sort">What the steps say.</param>
    /// <param name="text">The text.</param>
    /// <returns>The bars as they are played, or what is wrong with the text.</returns>
    let private read sort text =
        let plain bars = bars |> List.map (fun bar -> bar.Steps |> List.map (fun step -> step.Place.Character - 1, step.Token))

        match sort with
        | Hits -> HitsReader.read text |> Result.map plain
        | Strengths -> StrengthsReader.read text |> Result.map plain
        | Pedal -> PedalReader.read text |> Result.map plain
        | Notes -> NotesReader.read text |> Result.map plain

    /// <summary>
    /// The text, when it can be read. A pedal that is kept down where nothing has pressed it is pressed there.
    /// </summary>
    /// <param name="sort">What the steps say.</param>
    /// <param name="text">The text.</param>
    /// <returns>The text, or nothing.</returns>
    let rec private sound sort text =
        match read sort text with
        | Ok _ -> Some text
        | Error(({ Kind = NothingToKeep } as fault) :: _) -> text.Remove(fault.Place.Character - 1, 1).Insert(fault.Place.Character - 1, "x") |> sound sort
        | Error _ -> None

    /// <summary>
    /// The bars of the text as they are played, repeats and all.
    /// </summary>
    /// <param name="grid">The text.</param>
    /// <returns>The steps of each bar.</returns>
    /// <example><code>grid |> Grid.bars</code></example>
    let bars grid =
        let bars = read grid.Sort grid.Stands |> Result.defaultValue []
        let times = bars |> List.concat |> List.countBy fst |> Map.ofList
        bars |> List.map (List.map (fun (at, word) -> { At = at; Word = word; Times = times[at] }))

    /// <summary>
    /// The steps of the open bar.
    /// </summary>
    /// <param name="grid">The text.</param>
    /// <returns>The steps.</returns>
    /// <example><code>grid |> Grid.steps</code></example>
    let steps grid = grid |> bars |> List.item grid.Bar

    /// <summary>
    /// What a step says, as a number: how many hits, how strong, or whether the pedal is up, pressed or kept down. For notes it is how many keys are down.
    /// </summary>
    /// <param name="step">The step.</param>
    /// <param name="grid">The text.</param>
    /// <returns>The number, nought being none.</returns>
    /// <example><code>grid |> Grid.value step</code></example>
    let value step grid =
        match grid.Sort, step.Word with
        | _, "." -> 0
        | Hits, word -> String.length word
        | Strengths, word -> int word
        | Pedal, "~" -> 2
        | Pedal, _ -> 1
        | Notes, word -> Key.downs word |> List.length

    /// <summary>
    /// The word that says a number.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <param name="grid">The text.</param>
    /// <returns>The word.</returns>
    let private worded value grid =
        match grid.Sort, value with
        | _, 0 -> "."
        | Hits, some -> String.replicate (min some rolls) "x"
        | Strengths, some -> string (some |> max 1 |> min 100)
        | Pedal, 2 -> "~"
        | Pedal, _ -> "x"
        | Notes, _ -> "."

    /// <summary>
    /// The grid with another text, the hand staying where it is as far as it can. A text that cannot be read changes nothing.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <param name="grid">The grid.</param>
    /// <returns>The grid.</returns>
    let private saying text grid =
        match sound grid.Sort text with
        | None -> grid
        | Some text ->
            let next = { grid with Stands = text }
            let all = bars next
            let bar = grid.Bar |> min (List.length all - 1)
            { next with Bar = bar; Step = grid.Step |> min (List.length all[bar] - 1) }

    /// <summary>
    /// The grid with another word at a step: everywhere it is played, or in this one place.
    /// </summary>
    /// <param name="step">The step, from nought.</param>
    /// <param name="word">The word.</param>
    /// <param name="grid">The grid.</param>
    /// <returns>The grid, its hand at the step.</returns>
    let private putting step word grid =
        match grid |> steps |> List.tryItem step with
        | None -> grid
        | Some there ->
            let text =
                match there.Word = word, grid.Alone && there.Times > 1 with
                | true, _ -> grid.Stands
                | false, true -> grid.Stands |> Verse.alone grid.Bar step word
                | false, false -> grid.Stands.Remove(there.At, String.length there.Word).Insert(there.At, word)

            { grid with Step = step } |> saying text

    /// <summary>
    /// The keys of the step the hand is at.
    /// </summary>
    /// <param name="grid">The grid.</param>
    /// <returns>The keys.</returns>
    /// <example><code>grid |> Grid.downs</code></example>
    let downs grid =
        grid |> steps |> List.item grid.Step |> _.Word |> Key.downs

    /// <summary>
    /// The lowest octave seen, so that a key is in sight.
    /// </summary>
    /// <param name="number">The number of the key.</param>
    /// <param name="lowest">The lowest octave seen now.</param>
    /// <returns>The octave.</returns>
    let private sighted number lowest =
        let octave = number / 12 - 1
        lowest |> max (octave - octaves + 1) |> min octave |> max 0 |> min 8

    /// <summary>
    /// The keys of a step as a word.
    /// </summary>
    /// <param name="keys">The keys.</param>
    /// <param name="grid">The grid.</param>
    /// <returns>The word.</returns>
    let private spelled keys grid =
        match keys with
        | [] -> "."
        | keys -> keys |> List.sortBy (fun { Pressed.Number = number } -> number) |> List.map (Key.spelt grid.Stands) |> String.concat "+"

    /// <summary>
    /// The words of a bar with every step in two, the second of which adds nothing.
    /// </summary>
    /// <param name="sort">What the steps say.</param>
    /// <param name="words">The words.</param>
    /// <returns>The words.</returns>
    let private doubled sort words =
        words
        |> List.collect (fun word ->
            match sort, word with
            | _, "." -> [ "."; "." ]
            | Hits, _ -> [ word; "." ]
            | Strengths, _ -> [ word; word ]
            | Pedal, _ -> [ word; "~" ]
            | Notes, _ -> [ word.Split '+' |> Array.map (fun sign -> sign + String.replicate (1 + (sign |> String.filter ((=) '~') |> String.length)) "~") |> String.concat "+"; "." ])

    /// <summary>
    /// The words of a bar with every two steps in one, when nothing is lost by it.
    /// </summary>
    /// <param name="sort">What the steps say.</param>
    /// <param name="words">The words.</param>
    /// <returns>The words, or nothing.</returns>
    let private halved sort words =
        let one pair =
            match sort, pair with
            | Pedal, [ word; "~" ] when word <> "." -> Some word
            | Strengths, [ word; other ] when word = other -> Some word
            | (Hits | Pedal), [ word; "." ] when sort = Hits || word = "." -> Some word
            | Notes, [ word; "." ] ->
                let signs = word.Split '+' |> List.ofArray
                let held = signs |> List.map (String.filter ((=) '~') >> String.length)

                match word, held |> List.forall (fun held -> held % 2 = 1) with
                | ".", _ -> Some word
                | _, true -> List.zip signs held |> List.map (fun (sign, held) -> sign.TrimEnd '~' + String.replicate (held / 2) "~") |> String.concat "+" |> Some
                | _, false -> None
            | _, _ -> None

        let pairs = words |> List.chunkBySize 2 |> List.map one

        match List.length words > 1 && pairs |> List.forall Option.isSome with
        | true -> Some(pairs |> List.choose id)
        | false -> None

    /// <summary>
    /// The grid with the steps of its open bar cut in two, or joined two by two.
    /// </summary>
    /// <param name="change">What becomes of the words of the bar.</param>
    /// <param name="grid">The grid.</param>
    /// <returns>The grid.</returns>
    let private cut change grid =
        grid |> saying (grid.Stands |> Verse.barred grid.Alone grid.Bar change)

    /// <summary>
    /// The grid once something is done to it.
    /// </summary>
    /// <param name="dab">What is done.</param>
    /// <param name="grid">The grid.</param>
    /// <returns>The grid. What makes no sense in its text changes nothing.</returns>
    /// <example><code>grid |> Grid.dabbed (Paint(4, 1))</code></example>
    let dabbed dab grid =
        let count = grid |> steps |> List.length

        match dab with
        | Dab.Bar bar ->
            let all = bars grid
            let bar = bar |> max 0 |> min (List.length all - 1)
            { grid with Bar = bar; Step = grid.Step |> min (List.length all[bar] - 1) }
        | Dab.Step step -> { grid with Step = step |> max 0 |> min (count - 1) }
        | Paint(step, value) ->
            match grid.Sort with
            | Notes -> { grid with Step = step |> max 0 |> min (count - 1) }
            | Hits
            | Strengths
            | Pedal -> grid |> putting step (grid |> worded value)
        | Key(step, number) when grid.Sort = Notes && step >= 0 && step < count && number >= 12 && number <= 127 ->
            let there = { grid with Step = step; Pitch = number }
            let keys = downs there

            let next =
                match keys |> List.exists (fun key -> key.Number = number) with
                | true -> keys |> List.filter (fun key -> key.Number <> number)
                | false -> { Pressed.Number = number; Accented = false; Held = keys |> List.tryHead |> Option.map _.Held |> Option.defaultValue 0 } :: keys

            there |> putting step (there |> spelled next)
        | Key _ -> grid
        | Hold steps when grid.Sort = Notes ->
            let keys = downs grid |> List.map (fun key -> { key with Held = steps |> max 0 |> min (most - 1) })
            grid |> putting grid.Step (grid |> spelled keys)
        | Hold _ -> grid
        | Finer when 2 * count <= most -> { grid with Step = 2 * grid.Step } |> cut (doubled grid.Sort)
        | Finer -> grid
        | Coarser ->
            match grid.Stands |> Verse.words grid.Bar |> halved grid.Sort with
            | Some words -> { grid with Step = grid.Step / 2 } |> cut (fun _ -> words)
            | None -> grid
        | Dab.Alone only -> { grid with Alone = only }
        | Dab.Brush count -> { grid with Brush = count |> max 1 |> min rolls }
        | Dab.Octave count -> { grid with Lowest = grid.Lowest + count |> max 0 |> min 8 }

    /// <summary>
    /// Whether something would change what is open.
    /// </summary>
    /// <param name="dab">What is done.</param>
    /// <param name="grid">The grid.</param>
    /// <returns>True when it would.</returns>
    /// <example><code>grid |> Grid.takes Coarser</code></example>
    let takes dab grid = grid |> dabbed dab <> grid

    /// <summary>
    /// What a touch of a step writes there: the hits of the brush or none, or the next state of the pedal.
    /// </summary>
    /// <param name="step">The step, from nought.</param>
    /// <param name="grid">The grid.</param>
    /// <returns>The number.</returns>
    /// <example><code>grid |> Grid.touched 3</code></example>
    let touched step grid =
        let there = grid |> steps |> List.item step
        let now = grid |> value there

        match grid.Sort, now with
        | Hits, now when now = grid.Brush -> 0
        | Hits, _ -> grid.Brush
        | Pedal, 1 ->
            match (grid |> dabbed (Paint(step, 2)) |> steps |> List.item step).Word with
            | "~" -> 2
            | _ -> 0
        | Pedal, 0 -> 1
        | Pedal, _ -> 0
        | (Strengths | Notes), now -> now

    /// <summary>
    /// The grid once the step the hand is at is touched with a key.
    /// </summary>
    /// <param name="grid">The grid.</param>
    /// <returns>The grid.</returns>
    /// <example><code>grid |> Grid.tapped</code></example>
    let tapped grid =
        match grid.Sort with
        | Hits
        | Pedal -> grid |> dabbed (Paint(grid.Step, grid |> touched grid.Step))
        | Strengths -> grid
        | Notes -> grid |> dabbed (Key(grid.Step, grid.Pitch))

    /// <summary>
    /// The grid with nothing at the step the hand is at.
    /// </summary>
    /// <param name="grid">The grid.</param>
    /// <returns>The grid.</returns>
    /// <example><code>grid |> Grid.emptied</code></example>
    let emptied grid = grid |> putting grid.Step "."

    /// <summary>
    /// The grid moved by keys: over the steps and from bar to bar, and up and down through what a step can say.
    /// </summary>
    /// <param name="finely">Whether a strength goes by one and not by five, and a held note by one step longer or shorter.</param>
    /// <param name="across">How many steps to the right, or to the left when it is below nought.</param>
    /// <param name="up">How many steps up, or down when it is below nought.</param>
    /// <param name="grid">The grid.</param>
    /// <returns>The grid.</returns>
    /// <example><code>grid |> Grid.stepped false 1 0</code></example>
    let stepped finely across up grid =
        let all = bars grid
        let count = List.length all[grid.Bar]
        let there = grid.Step + across

        match grid.Sort, across, finely with
        | Notes, some, true when some <> 0 ->
            let held = downs grid |> List.map _.Held |> List.fold max 0
            grid |> dabbed (Hold(held + some))
        | _, 0, _ ->
            let now = grid |> value (grid |> steps |> List.item grid.Step)

            match grid.Sort with
            | Notes ->
                let pitch = grid.Pitch + up |> max 12 |> min 127
                { grid with Pitch = pitch; Lowest = grid.Lowest |> sighted pitch }
            | Strengths ->
                let each =
                    match finely with
                    | true -> 1
                    | false -> 5

                grid |> dabbed (Paint(grid.Step, now + each * up |> max 1 |> min 100))
            | Hits -> grid |> dabbed (Paint(grid.Step, now + up |> max 0 |> min rolls))
            | Pedal -> grid |> dabbed (Paint(grid.Step, now + up |> max 0 |> min 2))
        | _, _, _ when there < 0 && grid.Bar > 0 -> { grid with Bar = grid.Bar - 1; Step = List.length all[grid.Bar - 1] - 1 }
        | _, _, _ when there >= count && grid.Bar + 1 < List.length all -> { grid with Bar = grid.Bar + 1; Step = 0 }
        | _, _, _ -> { grid with Step = there |> max 0 |> min (count - 1) }

    /// <summary>
    /// The grid as it was when it was opened.
    /// </summary>
    /// <param name="grid">The grid.</param>
    /// <returns>The grid.</returns>
    /// <example><code>grid |> Grid.putBack</code></example>
    let putBack grid = grid |> saying grid.First

    /// <summary>
    /// What the steps of a text say, by what the text is given to.
    /// </summary>
    /// <param name="before">The script before the text, without its quotation mark.</param>
    /// <param name="after">The script after the text, from its quotation mark.</param>
    /// <param name="said">The text.</param>
    /// <returns>What they say, and what it is called. Nothing for a text of something else.</returns>
    let private sorted before after said =
        let after = String.map id after

        let plays sort name =
            match read sort said with
            | Ok bars when bars |> List.concat |> List.exists (fun (_, word) -> word <> ".") -> Some(sort, name)
            | Ok _
            | Error _ -> None

        match (verb.Match before).Groups["verb"].Value with
        | "strength" -> read Strengths said |> Result.toOption |> Option.map (fun _ -> Strengths, "strengths")
        | "pedal" -> read Pedal said |> Result.toOption |> Option.map (fun _ -> Pedal, "pedal")
        | "rhythm" -> read Hits said |> Result.toOption |> Option.map (fun _ -> Hits, "rhythm")
        | _ ->
            match struck.IsMatch after, piped.IsMatch after with
            | true, _ -> read Hits said |> Result.toOption |> Option.map (fun _ -> Hits, "hits")
            | false, true -> plays Hits "hits" |> Option.orElseWith (fun () -> plays Notes "notes")
            | false, false -> plays Notes "notes"

    /// <summary>
    /// The steps of the quoted text a character of a script stands in.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The grid, open at the bar and the step of the character. Nothing where no text of notes, hits, strengths or pedal is written, or one that cannot be read.</returns>
    /// <example><code>30 |> Grid.at "let hats = \"x . x x\" |> Hits.on Synths.hat"</code></example>
    let at text character =
        Verse.at text character
        |> Option.bind (fun (from, said) ->
            let text = string text
            let before, after = text.Substring(0, from - 1), text.Substring(from + String.length said)

            sorted before after said
            |> Option.map (fun (sort, name) ->
                let part = before |> Fader.under |> Option.defaultValue ""

                let grid =
                    { From = from
                      Written = said
                      First = said
                      Stands = said
                      Sort = sort
                      Bar = 0
                      Step = 0
                      Pitch = 60
                      Lowest = 3
                      Alone = false
                      Brush = 1
                      Title =
                        match part with
                        | "" -> name
                        | part -> $"{part} · {name}"
                      Part = part }

                let all = bars grid
                let bar = said |> Seq.truncate (character - from) |> Seq.filter ((=) '|') |> Seq.length |> min (List.length all - 1)
                let own = all |> List.item bar
                let begins = said |> Seq.indexed |> Seq.filter (fun (_, sign) -> sign = '|') |> Seq.map fst |> Seq.append [ -1 ] |> Seq.item bar
                let reached = own |> List.map _.At |> List.filter (fun at -> at > begins && from + at <= character) |> List.fold max -1
                let step = own |> List.tryFindIndex (fun step -> step.At = reached) |> Option.defaultValue 0

                let numbers steps =
                    match sort with
                    | Notes -> steps |> List.collect (fun step -> Key.downs step.Word |> List.map (fun { Pressed.Number = number } -> number))
                    | Hits
                    | Strengths
                    | Pedal -> []

                let pitch = numbers (List.skip step own) @ numbers own @ numbers (List.concat all) |> List.tryHead |> Option.defaultValue 60
                let lowest = pitch :: numbers own |> List.min
                { grid with Bar = bar; Step = step; Pitch = pitch; Lowest = lowest / 12 - 1 |> sighted pitch }))

    /// <summary>
    /// What is to be written for the text.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="grid">The grid.</param>
    /// <returns>The replacement, and the grid once it is made. Nothing, when the script says so already, or says something else there now.</returns>
    /// <example><code>grid |> Grid.kept "let hats = \"x . x x\" |> Hits.on Synths.hat"</code></example>
    let kept text grid =
        let there = (string text).AsSpan().Slice(min grid.From (String.length text))

        match there.StartsWith((grid.Written + "\"").AsSpan(), StringComparison.Ordinal) with
        | true -> Verse.replaced grid.From grid.Written grid.Stands |> Option.map (fun put -> put, { grid with Written = grid.Stands })
        | false -> None

    /// <summary>
    /// What is shown of the open bar.
    /// </summary>
    /// <param name="grid">The grid.</param>
    /// <returns>The words.</returns>
    /// <example><code>grid |> Grid.shown</code></example>
    let shown grid = $"bar {grid.Bar + 1} of {grid |> bars |> List.length}"

    /// <summary>
    /// What the step under the hand says, in a word or two.
    /// </summary>
    /// <param name="grid">The grid.</param>
    /// <returns>The words.</returns>
    /// <example><code>grid |> Grid.told</code></example>
    let told grid =
        let step = grid |> steps |> List.item grid.Step

        match grid.Sort, grid |> value step with
        | Pedal, 0 -> "up"
        | Pedal, 1 -> "pressed"
        | Pedal, _ -> "kept down"
        | _, 0 -> "rest"
        | Hits, 1 -> "1 hit"
        | Hits, some -> $"{some} hits"
        | Strengths, some -> $"{some} %%"
        | Notes, _ -> step.Word

    /// <summary>
    /// How many times the word under the hand is played by the text.
    /// </summary>
    /// <param name="grid">The grid.</param>
    /// <returns>The number.</returns>
    /// <example><code>grid |> Grid.times</code></example>
    let times grid = (grid |> steps |> List.item grid.Step).Times

    /// <summary>
    /// Whether anything in the open bar is played more than once, so that it is asked where a change goes.
    /// </summary>
    /// <param name="grid">The grid.</param>
    /// <returns>True when something is.</returns>
    /// <example><code>grid |> Grid.shared</code></example>
    let shared grid =
        grid |> steps |> List.exists (fun step -> step.Times > 1)
