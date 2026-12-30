namespace Fandango.Scene

open System

/// <summary>
/// A tracker page while its rows are open under the hand.
/// </summary>
type Roll =
    {
        /// The character of the script the page starts at, from nought.
        From: int
        /// The page as the script says it now.
        Written: string
        /// The page as the script said it when it was opened.
        First: string
        /// The page as the hand has it.
        Stands: string
        /// The four words of every cell, by row and by channel.
        Cells: string list array array
        /// The part that plays each channel.
        Parts: string list
        /// The voices of the script.
        Voices: string list
        /// The row, from nought.
        Row: int
        /// The channel, from nought.
        Channel: int
        /// The column.
        Column: Slot
        /// The lowest octave of the keyboard.
        Lowest: int
        /// The cells whose note was taken away, by row and channel, as they were.
        Gone: Map<int * int, string list>
    }

/// <summary>
/// What a hand does to an open page.
/// </summary>
[<RequireQualifiedAccess>]
type Poke =
    | Go of row: int * channel: int * column: Slot
    | Press of number: int
    | Hit
    | Off
    | Voice of name: string
    | Volume of level: int
    | Effect of words: string
    | Remove of channel: int
    | Bring of channel: int
    | Wipe
    | Octave of up: int

module Roll =

    let full = 64

    let private columns = [ Slot.Pitch; Slot.Voice; Slot.Volume; Slot.Effect ]

    let private empty = [ "___"; "__"; "___"; "___" ]

    let private known = [ "___"; "arp 3<semi>"; "arp 4<semi>"; "arp 7<semi>"; "arp 12<semi>"; "vib 30.0<cent>"; "por" ]

    let private most = 8

    /// <summary>
    /// The place of a column in its cell.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <returns>The place, from nought.</returns>
    let private index column =
        match column with
        | Slot.Pitch -> 0
        | Slot.Voice -> 1
        | Slot.Volume -> 2
        | Slot.Effect -> 3

    /// <summary>
    /// Whether a word leaves its column empty.
    /// </summary>
    /// <param name="word">The word.</param>
    /// <returns>True when it does.</returns>
    /// <example><code>"___" |> Roll.blank</code></example>
    let blank word = word = "___" || word = "__"

    /// <summary>
    /// How many rows the page has.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The number.</returns>
    /// <example><code>roll |> Roll.rows</code></example>
    let rows roll = Array.length roll.Cells

    /// <summary>
    /// How many channels the page has.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The number.</returns>
    /// <example><code>roll |> Roll.channels</code></example>
    let channels roll = Array.length roll.Cells[0]

    /// <summary>
    /// What a column of a cell says.
    /// </summary>
    /// <param name="row">The row, from nought.</param>
    /// <param name="channel">The channel, from nought.</param>
    /// <param name="column">The column.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The word.</returns>
    /// <example><code>roll |> Roll.word 0 0 Slot.Pitch</code></example>
    let word row channel column roll =
        roll.Cells[row][channel] |> List.item (index column)

    /// <summary>
    /// The nearest row, from a row upwards, in which a channel says something of its own.
    /// </summary>
    /// <param name="wanted">What is looked for in a cell.</param>
    /// <param name="row">The row to begin at.</param>
    /// <param name="channel">The channel.</param>
    /// <param name="roll">The page.</param>
    /// <returns>What was found, or nothing.</returns>
    let private upwards wanted row channel roll =
        seq { row .. -1 .. 0 } |> Seq.tryPick (fun row -> roll.Cells[row][channel] |> wanted)

    /// <summary>
    /// The voice that a channel plays with in a row, whether it is written there or further up.
    /// </summary>
    /// <param name="row">The row.</param>
    /// <param name="channel">The channel.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The name, or nothing before the first one.</returns>
    /// <example><code>roll |> Roll.voice 4 0</code></example>
    let voice row channel roll =
        roll |> upwards (List.item 1 >> Some >> Option.filter (blank >> not)) row channel

    /// <summary>
    /// How loudly a channel plays in a row, whether it is written there or further up. A voice that is written begins at full volume again.
    /// </summary>
    /// <param name="row">The row.</param>
    /// <param name="channel">The channel.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The level, from nought to sixty-four.</returns>
    /// <example><code>roll |> Roll.loudness 4 0</code></example>
    let loudness row channel roll =
        let level words =
            match List.item 2 words, blank (List.item 1 words) with
            | word, _ when not (blank word) ->
                match Int32.TryParse(word.TrimStart 'v') with
                | true, level -> Some level
                | false, _ -> None
            | _, false -> Some full
            | _, true -> None

        roll |> upwards level row channel |> Option.defaultValue full

    /// <summary>
    /// The sign that a channel still follows in a row: a note, a hit, or the end of one.
    /// </summary>
    /// <param name="row">The row.</param>
    /// <param name="channel">The channel.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The sign, or nothing before the first one.</returns>
    let private followed row channel roll =
        roll |> upwards (List.head >> Some >> Option.filter (blank >> not)) row channel

    /// <summary>
    /// Whether a note sounds on in a row.
    /// </summary>
    /// <param name="row">The row. Above the page nothing sounds.</param>
    /// <param name="channel">The channel.</param>
    /// <param name="roll">The page.</param>
    /// <returns>True from the row of a note to the row before the next sign. A hit does not sound on.</returns>
    /// <example><code>roll |> Roll.rings 4 0</code></example>
    let rings row channel roll =
        roll |> followed row channel |> Option.bind Key.numbered |> Option.isSome

    /// <summary>
    /// Whether a cell has something to hold an effect: a note or a hit of its own, or one that is not ended yet.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>True when it does.</returns>
    let private bearing roll =
        match roll |> followed roll.Row roll.Channel with
        | Some "off"
        | Some "cut"
        | None -> false
        | Some _ -> true

    /// <summary>
    /// The number of the key that the open cell says.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The number, or nothing.</returns>
    let private down roll =
        roll |> word roll.Row roll.Channel Slot.Pitch |> Key.numbered

    /// <summary>
    /// Whether the open cell can be given a volume, which only a note or a hit can have.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>True when it can.</returns>
    /// <example><code>roll |> Roll.struck</code></example>
    let struck roll =
        let sign = roll |> word roll.Row roll.Channel Slot.Pitch
        sign = "hit" || Option.isSome (Key.numbered sign)

    /// <summary>
    /// Whether the open cell can be given an effect. A slide needs a note, and another that still sounds before it.
    /// </summary>
    /// <param name="effect">The effect.</param>
    /// <param name="roll">The page.</param>
    /// <returns>True when the page would take it.</returns>
    /// <example><code>roll |> Roll.bears "por"</code></example>
    let bears effect roll =
        match effect with
        | "por" -> Option.isSome (down roll) && roll |> rings (roll.Row - 1) roll.Channel
        | words when blank words -> true
        | _ -> bearing roll

    /// <summary>
    /// The effects that are offered: the usual ones, and those the page has already.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>Eight at most, the empty field first.</returns>
    /// <example><code>roll |> Roll.effects</code></example>
    let effects roll =
        let own = roll |> word roll.Row roll.Channel Slot.Effect

        let used =
            [ for row in roll.Cells do
                  for words in row -> List.item 3 words ]
            |> List.filter (blank >> not)

        let extra = own :: used |> List.distinct |> List.except known
        known @ extra |> List.truncate most |> fun offered -> offered @ List.except offered [ own ]

    /// <summary>
    /// What the note column of a channel says in every row.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The signs.</returns>
    let private signs roll =
        roll.Cells |> Array.map (fun row -> row[roll.Channel] |> List.head) |> List.ofArray

    /// <summary>
    /// The keyboard at the octave where the open channel plays.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The page.</returns>
    let private tuned roll =
        let near = down roll |> Option.orElse (roll |> signs |> List.tryPick Key.numbered)

        match near with
        | None -> roll
        | Some number when number % 12 < 6 -> { roll with Lowest = number / 12 - 2 |> max 0 }
        | Some number -> { roll with Lowest = number / 12 - 1 |> min 8 }

    /// <summary>
    /// The page that a character of a script stands in, open at the nearest cell.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The page, or nothing outside one, or where it cannot be read row by row.</returns>
    /// <example><code>4 |> Roll.at "[ (a_2, ba, ___, ___), (hit, ki, ___, ___) ]"</code></example>
    let at text character =
        Cells.pageAt text character
        |> Option.filter (fun (from, _) -> not (Fader.asleep text from))
        |> Option.bind (fun (from, page) ->
            Cells.read page
            |> Option.map (fun cells ->
                let name = (string text).Substring(0, from) |> Fader.under |> Option.defaultValue ""
                let before = page.Substring(0, character - from |> max 0 |> min (String.length page))
                let row = before |> Seq.filter ((=) '\n') |> Seq.length
                let line = before.Substring(before.LastIndexOf '\n' + 1)
                let channel = line |> Seq.filter ((=) '(') |> Seq.length |> (+) -1 |> max 0
                let inside = line.LastIndexOf '(' > line.LastIndexOf ')'
                let commas = line.Substring(line.LastIndexOf '(' + 1) |> Seq.filter ((=) ',') |> Seq.length

                let column =
                    match inside, columns |> List.tryItem commas with
                    | true, Some column -> column
                    | _, _ -> Slot.Pitch

                { From = from
                  Written = page
                  First = page
                  Stands = page
                  Cells = cells
                  Parts = cells[0] |> Array.mapi (fun channel _ -> Key.playing text name (channel + 1)) |> List.ofArray
                  Voices = Cells.voices text
                  Row = row
                  Channel = channel
                  Column = column
                  Lowest = 3
                  Gone = Map.empty }
                |> tuned))

    /// <summary>
    /// The part that plays the open channel.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The name.</returns>
    /// <example><code>roll |> Roll.part</code></example>
    let part roll = roll.Parts |> List.item roll.Channel

    /// <summary>
    /// What the open cell is called.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The part and the row.</returns>
    /// <example><code>roll |> Roll.title</code></example>
    let title roll =
        let place = $"row {roll.Row + 1} of {rows roll}"

        match part roll with
        | "" -> place
        | name -> $"{name} · {place}"

    /// <summary>
    /// What a note column says, as it is shown.
    /// </summary>
    /// <param name="sign">The sign.</param>
    /// <returns>A note without its filler, or the word.</returns>
    /// <example><code>"c_4" |> Roll.plain</code></example>
    let plain sign =
        match Key.numbered sign, blank sign with
        | Some _, _ -> (string sign).Replace("_", "")
        | None, true -> "empty"
        | None, false -> sign

    /// <summary>
    /// What the open column says, as it is shown.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The words.</returns>
    /// <example><code>roll |> Roll.shown</code></example>
    let shown roll =
        let word = roll |> word roll.Row roll.Channel roll.Column

        match roll.Column, blank word with
        | Slot.Pitch, _ -> plain word
        | Slot.Voice, true -> roll |> voice roll.Row roll.Channel |> Option.defaultValue "no voice"
        | Slot.Volume, true -> $"v%02d{loudness roll.Row roll.Channel roll}"
        | Slot.Effect, true -> "no effect"
        | (Slot.Voice | Slot.Volume | Slot.Effect), false -> word

    /// <summary>
    /// The part of the script that the open row takes.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The first character of its first cell, and how many there are to the end of its last.</returns>
    /// <example><code>roll |> Roll.span</code></example>
    let span roll =
        let lines = roll.Written.Split '\n'
        let row = roll.Row |> min (Array.length lines - 1)
        let begins = lines |> Array.truncate row |> Array.sumBy (fun line -> String.length line + 1)
        let line = lines[row]
        let starts = line.IndexOf '('
        roll.From + begins + starts, line.LastIndexOf ')' + 1 - starts

    /// <summary>
    /// The keyboard for the open cell.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The keyboard, with the note of the cell down.</returns>
    /// <example><code>roll |> Roll.key</code></example>
    let key roll =
        let sign = roll |> word roll.Row roll.Channel Slot.Pitch
        let pressed number = { Number = number; Accented = false; Held = 0 }

        { From = roll.From
          Stave = InCell ""
          Written = sign
          First = sign
          Stands = down roll |> Option.map pressed
          Near = pressed (12 * (roll.Lowest + 1))
          Flat = false
          Lowest = roll.Lowest
          Title = title roll
          Part = part roll
          Times = 1
          Joined = false
          Around = roll.From, sign
          Origin = sign
          Together = false
          Fellows = []
          Alone = false
          Spot = 0, 0
          Before = None
          Returned = false
          Silence = sign }

    /// <summary>
    /// The page with other words in the open cell.
    /// </summary>
    /// <param name="words">The words.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The page.</returns>
    let private put words roll =
        let page = roll.Stands |> Cells.rewritten roll.Row roll.Channel words

        match words = roll.Cells[roll.Row][roll.Channel] with
        | true -> roll
        | false ->
            { roll with
                Stands = page
                Cells = Cells.read page |> Option.defaultValue roll.Cells }

    /// <summary>
    /// The voice to write beside a sign that is to sound: its own, none where one is written above, or else the first the channel has below.
    /// </summary>
    /// <param name="own">What the cell says.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The word.</returns>
    let private voiced own roll =
        match roll |> voice roll.Row roll.Channel with
        | Some _ -> own
        | None ->
            roll.Cells
            |> Array.tryPick (fun row -> row[roll.Channel] |> List.item 1 |> Some |> Option.filter (blank >> not))
            |> Option.orElse (List.tryHead roll.Voices)
            |> Option.defaultValue own

    /// <summary>
    /// The page with another sign in the open cell, and beside it only what the page takes with that sign.
    /// </summary>
    /// <param name="sign">The sign.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The page.</returns>
    let private signed sign roll =
        let own = roll.Cells[roll.Row][roll.Channel]
        let voice, volume, effect = own[1], own[2], own[3]
        let sounding = roll |> rings (roll.Row - 1) roll.Channel

        let kept =
            match effect, Key.numbered sign with
            | "por", None -> "___"
            | "por", Some _ when not sounding -> "___"
            | _, _ -> effect

        match sign with
        | "off" -> roll |> put [ sign; voice; "___"; "___" ]
        | "___" when sounding -> roll |> put [ sign; voice; "___"; kept ]
        | "___" -> roll |> put [ sign; voice; "___"; "___" ]
        | _ -> roll |> put [ sign; voiced voice roll; volume; kept ]

    /// <summary>
    /// The page with the note of the open cell taken away. What the cell said is remembered, so that it can come back.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The page.</returns>
    let private removed roll =
        let own = roll.Cells[roll.Row][roll.Channel]

        match blank own[0] with
        | true -> roll
        | false -> { signed "___" roll with Gone = roll.Gone |> Map.add (roll.Row, roll.Channel) own }

    /// <summary>
    /// Whether the open row can have back the note that was taken from a channel.
    /// </summary>
    /// <param name="channel">The channel.</param>
    /// <param name="roll">The page.</param>
    /// <returns>True when it was taken since the page was opened, and nothing else was put there.</returns>
    /// <example><code>roll |> Roll.back 0</code></example>
    let back channel roll =
        blank (roll |> word roll.Row channel Slot.Pitch) && roll.Gone |> Map.containsKey (roll.Row, channel)

    /// <summary>
    /// The page open at another cell. The keyboard goes to the octave of the channel when the channel changes.
    /// </summary>
    /// <param name="row">The row.</param>
    /// <param name="channel">The channel.</param>
    /// <param name="column">The column.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The page. Beyond its ends it stays at the last cell.</returns>
    let private gone row channel column roll =
        let row, channel = row |> max 0 |> min (rows roll - 1), channel |> max 0 |> min (channels roll - 1)
        let there = { roll with Row = row; Channel = channel; Column = column }

        match channel = roll.Channel with
        | true -> there
        | false -> tuned there

    /// <summary>
    /// The page with the open column emptied. The voice stays when the channel would have none without it.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The page.</returns>
    /// <example><code>roll |> Roll.erased</code></example>
    let erased roll =
        let own = roll.Cells[roll.Row][roll.Channel]

        match roll.Column, roll |> voice (roll.Row - 1) roll.Channel with
        | Slot.Pitch, _ -> removed roll
        | Slot.Voice, None -> roll
        | Slot.Voice, Some _ -> roll |> put (own |> List.updateAt 1 "__")
        | Slot.Volume, _ -> roll |> put (own |> List.updateAt 2 "___")
        | Slot.Effect, _ -> roll |> put (own |> List.updateAt 3 "___")

    /// <summary>
    /// The page once something on it is touched. Touching what a column says already empties the column.
    /// </summary>
    /// <param name="poke">What is touched.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The page. What it would not take changes nothing.</returns>
    /// <example><code>roll |> Roll.poked (Poke.Press 60)</code></example>
    let poked poke roll =
        let own = roll.Cells[roll.Row][roll.Channel]

        match poke with
        | Poke.Go(row, channel, column) -> roll |> gone row channel column
        | Poke.Press number when down roll = Some number -> removed roll
        | Poke.Press number -> number |> Key.celled (signs roll) |> Option.map (fun sign -> signed sign roll) |> Option.defaultValue roll
        | Poke.Hit when own[0] = "hit" -> removed roll
        | Poke.Hit -> roll |> signed "hit"
        | Poke.Off when own[0] = "off" -> removed roll
        | Poke.Off -> roll |> signed "off"
        | Poke.Voice name when own[1] = name -> erased { roll with Column = Slot.Voice }
        | Poke.Voice name -> roll |> put (own |> List.updateAt 1 name)
        | Poke.Volume level ->
            let word = $"v%02d{level |> max 0 |> min full}"

            match struck roll, own[2] = word, own[3] with
            | false, _, _ -> roll
            | true, true, _ -> roll |> put (own |> List.updateAt 2 "___")
            | true, false, "por" -> roll |> put (own |> List.updateAt 2 word |> List.updateAt 3 "___")
            | true, false, _ -> roll |> put (own |> List.updateAt 2 word)
        | Poke.Effect words ->
            match roll |> bears words, own[3] = words, words with
            | false, _, _ -> roll
            | true, true, _ -> roll |> put (own |> List.updateAt 3 "___")
            | true, false, "por" -> roll |> put (own |> List.updateAt 2 "___" |> List.updateAt 3 words)
            | true, false, _ -> roll |> put (own |> List.updateAt 3 words)
        | Poke.Remove channel -> roll |> gone roll.Row channel Slot.Pitch |> removed
        | Poke.Bring channel ->
            let there = roll |> gone roll.Row channel Slot.Pitch

            match roll.Gone |> Map.tryFind (roll.Row, channel) with
            | None -> there
            | Some words -> { put words there with Gone = roll.Gone |> Map.remove (roll.Row, channel) }
        | Poke.Wipe ->
            let voice =
                match roll |> voice (roll.Row - 1) roll.Channel with
                | Some _ -> "__"
                | None -> own[1]

            { put (empty |> List.updateAt 1 voice) roll with Gone = roll.Gone |> Map.add (roll.Row, roll.Channel) own }
        | Poke.Octave up -> { roll with Lowest = roll.Lowest + up |> max 0 |> min 8 }

    /// <summary>
    /// The page open some columns further along the row, and some rows further down.
    /// </summary>
    /// <param name="across">How many columns to the right, or to the left when it is below nought.</param>
    /// <param name="below">How many rows down, or up when it is below nought.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The page.</returns>
    /// <example><code>roll |> Roll.stepped 1 0</code></example>
    let stepped across below roll =
        let field = 4 * roll.Channel + index roll.Column + across |> max 0 |> min (4 * channels roll - 1)
        roll |> gone (roll.Row + below) (field / 4) columns[field % 4]

    /// <summary>
    /// The page open at the next channel. After the last one comes the first.
    /// </summary>
    /// <param name="count">How many channels to the right, or to the left when it is below nought.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The page, in the same column.</returns>
    /// <example><code>roll |> Roll.beyond 1</code></example>
    let beyond count roll =
        let all = channels roll
        roll |> gone roll.Row (((roll.Channel + count) % all + all) % all) roll.Column

    /// <summary>
    /// The page with the next thing in the open column: a voice, an effect or a louder volume, and for a note the next octave of the keyboard.
    /// </summary>
    /// <param name="finely">Whether a volume goes by one and not by four.</param>
    /// <param name="up">One for the next, and minus one for the one before.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The page.</returns>
    /// <example><code>roll |> Roll.turned false 1</code></example>
    let turned finely up roll =
        let next offered here =
            let place = offered |> List.tryFindIndex ((=) here) |> Option.map ((+) up) |> Option.defaultValue 0
            offered |> List.tryItem place |> Option.filter ((<>) here)

        let own = roll.Cells[roll.Row][roll.Channel]

        match roll.Column, finely with
        | Slot.Pitch, _ -> roll |> poked (Poke.Octave up)
        | Slot.Voice, _ ->
            roll
            |> voice roll.Row roll.Channel
            |> Option.defaultValue ""
            |> next roll.Voices
            |> Option.map (fun name -> roll |> put (own |> List.updateAt 1 name))
            |> Option.defaultValue roll
        | Slot.Effect, _ ->
            next (roll |> effects |> List.filter (fun effect -> bears effect roll)) own[3]
            |> Option.map (fun words -> roll |> poked (Poke.Effect words))
            |> Option.defaultValue roll
        | Slot.Volume, _ ->
            let step =
                match finely with
                | true -> 1
                | false -> 4

            let now = roll |> loudness roll.Row roll.Channel
            let level = now + up * step |> max 0 |> min full

            match level = now with
            | true -> roll
            | false -> roll |> poked (Poke.Volume level)

    /// <summary>
    /// The key of the piano that a letter of the computer stands for: two rows of letters, each with the black keys in the row over it.
    /// </summary>
    /// <param name="letter">The letter, as it is on an English keyboard.</param>
    /// <returns>The key, counted from the lowest one of the keyboard, or nothing.</returns>
    /// <example><code>'z' |> Roll.lettered</code></example>
    let lettered letter =
        "zsxdcvgbhnjmq2w3er5t6y7u" |> Seq.tryFindIndex ((=) (Char.ToLowerInvariant letter))

    /// <summary>
    /// The page once a key of the computer is played as a key of the piano. The next row is open then.
    /// </summary>
    /// <param name="key">Which key, counted from the lowest one of the keyboard.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The page. Only the column of notes is played in.</returns>
    /// <example><code>roll |> Roll.played 0</code></example>
    let played key roll =
        let number = 12 * (roll.Lowest + 1) + key

        match roll.Column, number |> Key.celled (signs roll) with
        | Slot.Pitch, Some sign -> roll |> signed sign |> stepped 0 1
        | Slot.Pitch, None
        | (Slot.Voice | Slot.Volume | Slot.Effect), _ -> roll

    /// <summary>
    /// The page as it was when it was opened, at the cell that is open now.
    /// </summary>
    /// <param name="roll">The page.</param>
    /// <returns>The page.</returns>
    /// <example><code>roll |> Roll.putBack</code></example>
    let putBack roll =
        { roll with
            Stands = roll.First
            Cells = Cells.read roll.First |> Option.defaultValue roll.Cells
            Gone = Map.empty }

    /// <summary>
    /// What is to be written for the page.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The replacement, no longer than it must be, and the page once it is made. Nothing, when the script says so already, or says something else there now.</returns>
    /// <example><code>roll |> Roll.poked Poke.Off |> Roll.kept "[ (a_2, ba, ___, ___), (hit, ki, ___, ___) ]"</code></example>
    let kept text roll =
        let old, fresh = roll.Written, roll.Stands
        let there = (string text).AsSpan().Slice(min roll.From (String.length text))

        match there.StartsWith(old.AsSpan(), StringComparison.Ordinal), old = fresh with
        | true, false ->
            let shorter = min (String.length old) (String.length fresh)
            let head = seq { 0 .. shorter - 1 } |> Seq.tryFind (fun at -> old[at] <> fresh[at]) |> Option.defaultValue shorter

            let tail =
                seq { 0 .. shorter - head - 1 }
                |> Seq.tryFind (fun at -> old[old.Length - 1 - at] <> fresh[fresh.Length - 1 - at])
                |> Option.defaultValue (shorter - head)

            Some(
                { Start = roll.From + head
                  Gone = old.Length - head - tail
                  Put = fresh.Substring(head, fresh.Length - head - tail) },
                { roll with Written = fresh }
            )
        | _, _ -> None
