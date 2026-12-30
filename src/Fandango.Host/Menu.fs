namespace Fandango.Host

open System
open Fandango.Scene

/// <summary>
/// What a menu offers.
/// </summary>
type Offering =
    | Songs
    | Files
    | Answers
    | Notations
    | Steps

/// <summary>
/// The menu that is open.
/// </summary>
type Menu =
    {
        /// What it offers.
        Offering: Offering
        /// The rows, in order.
        Rows: Row list
        /// The place of the chosen row, from nought.
        Chosen: int
        /// Whether the arrow keys choose in it. They move the caret otherwise.
        Keyed: bool
        /// Whether Enter takes the chosen row. It begins a new line otherwise.
        Sure: bool
    }

/// <summary>
/// The text of an editor and its caret, at one moment.
/// </summary>
type Moment =
    {
        /// The text.
        Text: string
        /// The caret, in characters.
        Caret: int
    }

/// <summary>
/// The names a server gave for a word, and where that word begins.
/// </summary>
type Found =
    {
        /// Where the word begins, in characters.
        Start: int
        /// The names.
        Names: string list
    }

/// <summary>
/// What to show at a caret, and what to ask for.
/// </summary>
type Prompt =
    {
        /// The menu, or nothing when there is nothing to offer.
        Menu: Menu option
        /// Where the word begins whose names are still to be asked for.
        Asking: int option
    }

/// <summary>
/// What happened to an editor between two moments.
/// </summary>
type Change =
    | Same
    | Wrote of letter: char
    | Erased
    | Moved

module Menu =

    /// <summary>
    /// A menu whose rows show their notes by the names of a system. What a row writes stays in English.
    /// </summary>
    /// <param name="notation">The system.</param>
    /// <param name="menu">The menu.</param>
    /// <returns>The menu.</returns>
    /// <example><code>menu |> Menu.told Notation.Solfège</code></example>
    let told notation menu =
        { menu with Rows = menu.Rows |> List.map (fun row -> { row with Shown = Notation.told notation row.Shown }) }

    /// <summary>
    /// A menu over rows, its first row chosen. The keys choose in it at once, but for the steps of a script.
    /// </summary>
    /// <param name="offering">What it offers.</param>
    /// <param name="rows">The rows.</param>
    /// <returns>The menu, or nothing when there are no rows.</returns>
    /// <example><code>[] |> Menu.over Songs</code></example>
    let over offering rows =
        match rows with
        | [] -> None
        | _ ->
            Some
                { Offering = offering
                  Rows = rows
                  Chosen = 0
                  Keyed = offering <> Steps
                  Sure = offering <> Steps }

    /// <summary>
    /// The menu with another row chosen, going round at either end. Enter then takes that row.
    /// </summary>
    /// <param name="steps">How many rows down, or up when it is negative.</param>
    /// <param name="menu">The menu.</param>
    /// <returns>The menu.</returns>
    /// <example><code>menu |> Menu.step 1</code></example>
    let step steps menu =
        let count = List.length menu.Rows

        { menu with
            Chosen = ((menu.Chosen + steps) % count + count) % count
            Sure = true }

    /// <summary>
    /// The rows a menu shows when it may take only so many lines, the chosen one among them.
    /// </summary>
    /// <param name="lines">How many lines there are.</param>
    /// <param name="menu">The menu.</param>
    /// <returns>Each row, and whether it is the chosen one.</returns>
    /// <example><code>menu |> Menu.seen 8</code></example>
    let seen lines menu =
        let first = menu.Chosen - lines + 1 |> max 0

        menu.Rows
        |> List.mapi (fun index row -> row, index = menu.Chosen)
        |> List.skip (min first (List.length menu.Rows))
        |> List.truncate lines

    /// <summary>
    /// What happened to an editor between two moments.
    /// </summary>
    /// <param name="before">The moment before.</param>
    /// <param name="now">The moment after.</param>
    /// <returns>What happened. More than one letter at a time, as a paste is, counts as a move.</returns>
    /// <example><code>Menu.change { Text = ""; Caret = 0 } { Text = "N"; Caret = 1 }</code></example>
    let change before now =
        match String.length now.Text - String.length before.Text, now.Caret - before.Caret with
        | 0, 0 when now.Text = before.Text -> Same
        | 1, 1 -> now.Text |> Seq.tryItem before.Caret |> Option.map Wrote |> Option.defaultValue Moved
        | -1, -1 -> Erased
        | _ -> Moved

    /// <summary>
    /// What the caret is offered: the guesses, and the names or the signs of the word begun.
    /// </summary>
    /// <param name="learnt">What the guesses are made from.</param>
    /// <param name="wished">Whether the person asked for it with a key.</param>
    /// <param name="found">The names a server gave last.</param>
    /// <param name="moment">The text and the caret.</param>
    /// <returns>The menu, and the word whose names are to be asked for.</returns>
    /// <remarks>
    /// Before a letter of a word is typed only the guesses show, and the arrow keys still move the caret. A name being bound
    /// is the person's own, so no names are asked for it. Nor are they in a cell of a tracker page, which has its own words.
    /// </remarks>
    /// <example><code>{ Text = ""; Caret = 0 } |> Menu.prompted learnt false None</code></example>
    let prompted learnt wished found moment =
        let { Moment.Text = text; Caret = caret } = moment

        let cells = Cells.at text caret

        let guesses =
            cells
            |> Option.defaultWith (fun () -> Foresight.at learnt text caret)
            |> List.map (fun guess ->
                { Shown = guess.Label
                  Written = guess.Adds
                  Dropped = guess.Drops
                  Past = guess.Past
                  Holes = [] })

        let begun = Completion.typed text caret
        let before = text.Substring(0, max 0 (caret - begun))
        let naming = before.TrimEnd().EndsWith "let" && before.EndsWith ' '
        let writing = begun > 0 || before.EndsWith '.'

        let others, asking =
            match Names.wanted text caret, (wished || writing) && not naming && Option.isNone cells, found with
            | Ready signs, true, _ -> signs, None
            | Asking start, true, Some { Found.Start = known; Names = names } when known = start ->
                Names.rows start names text caret, None
            | Asking start, true, _ -> [], Some start
            | Ready _, false, _
            | Asking _, false, _
            | Nothing, _, _ -> [], None

        let keyed = wished || writing

        { Menu =
            guesses @ others
            |> List.distinctBy (fun row -> row.Written, row.Dropped)
            |> over Steps
            |> Option.map (fun menu -> { menu with Keyed = keyed })
          Asking = asking }

    /// <summary>
    /// What the chosen row would add after the caret, shown faintly in the text itself.
    /// </summary>
    /// <param name="moment">The text and the caret.</param>
    /// <param name="menu">The menu.</param>
    /// <returns>The first line of it. Nothing written, when the line goes on after the caret or the row changes what is typed.</returns>
    /// <example><code>menu |> Menu.ghost { Text = ""; Caret = 0 }</code></example>
    let ghost moment menu =
        let { Moment.Text = text; Caret = caret } = moment
        let row = menu.Rows[menu.Chosen]
        let word = text.Substring(max 0 (caret - row.Dropped), min caret row.Dropped)
        let clear = text.Substring caret |> Seq.takeWhile ((<>) '\n') |> Seq.forall Char.IsWhiteSpace

        match menu.Offering, clear && row.Written.StartsWith(word, StringComparison.OrdinalIgnoreCase) with
        | Steps, true ->
            let added = row.Written.Substring word.Length
            let trimmed = added.TrimStart '\n'

            let first =
                match trimmed.Split '\n' with
                | [| line |] -> line
                | lines -> lines[0] + " …"

            match added.Length = trimmed.Length with
            | true -> first
            | false -> " ↵ " + first.TrimStart()
        | Steps, false
        | Songs, _
        | Files, _
        | Answers, _
        | Notations, _ -> ""

    /// <summary>
    /// The text and the caret once a row is taken.
    /// </summary>
    /// <param name="moment">The text and the caret.</param>
    /// <param name="row">The row.</param>
    /// <returns>The text and the caret after it.</returns>
    /// <example><code>row |> Menu.taken { Text = ""; Caret = 0 }</code></example>
    let taken moment row =
        let { Moment.Text = text; Caret = caret } = moment
        let start = max 0 (caret - row.Dropped)

        { Moment.Text = text.Substring(0, start) + row.Written + text.Substring(min (String.length text) (caret + row.Past))
          Caret = start + String.length row.Written }
