namespace Fandango.Scene

open System
open System.Text.RegularExpressions
open Fandango.Reading
open Fonia.Music

/// <summary>
/// A note as it is written: the key, and its marks.
/// </summary>
type Pressed =
    {
        /// The number of the key, the middle c being 60.
        Number: int
        /// Whether it is accented.
        Accented: bool
        /// How many steps longer than its own it is held.
        Held: int
    }

/// <summary>
/// Where a note is written: in a quoted text, or in a cell of a tracker page with these columns beside it.
/// </summary>
type Stave =
    | InText
    | InCell of beside: string

/// <summary>
/// A note written in a quoted text or in a tracker page, while a keyboard is open on it.
/// </summary>
type Key =
    {
        /// The character it starts at, from nought.
        From: int
        /// Where it is written.
        Stave: Stave
        /// The note as the script says it now.
        Written: string
        /// The note as the script said it when the keyboard was opened.
        First: string
        /// The key that is down, or nothing for a rest.
        Stands: Pressed option
        /// The key a rest goes back to.
        Near: Pressed
        /// Whether the black keys are written as flats.
        Flat: bool
        /// The lowest octave that is seen.
        Lowest: int
        /// The part, and which note of its bar or which row of its page this is.
        Title: string
        /// The part alone, or an empty text.
        Part: string
        /// How many times the text plays it.
        Times: int
        /// Whether it sounds together with others, and so cannot be a rest.
        Joined: bool
        /// The step it is in, as the script says it now, and the character it starts at.
        Around: int * string
        /// The same step as it was when the keyboard was opened.
        Origin: string
        /// Whether a key that is touched goes down beside those that are down.
        Together: bool
        /// The other keys that are down, once the whole step is under the hand.
        Fellows: Pressed list
        /// Whether only the place that was opened changes, when the text plays the note several times.
        Alone: bool
        /// The bar that was opened, and the step of it, from nought.
        Spot: int * int
        /// The text and the keyboard before a repeat was written out for one note alone.
        Before: (string * Key) option
        /// Whether that is to be put back.
        Returned: bool
        /// What is written where no key is down: a rest of a text, or an ended note or an empty field of a cell.
        Silence: string
    }

/// <summary>
/// What a hand does on the keyboard.
/// </summary>
type Touch =
    | Press of number: int
    | Accent
    | Longer
    | Shorter
    | Rest
    | Clear
    | Lower
    | Higher
    | Chord
    | Single

module Key =

    let octaves = 2

    let private least = 12

    let private most = 127

    let private topmost = 8

    let private longest = 63

    let private whites = [ 0; 2; 4; 5; 7; 9; 11 ]

    let private sharps = [ "c"; "cs"; "d"; "ds"; "e"; "f"; "fs"; "g"; "gs"; "a"; "as"; "b" ]

    let private flats = [ "c"; "db"; "d"; "eb"; "e"; "f"; "gb"; "g"; "ab"; "a"; "bb"; "b" ]

    let deep = 0.62

    let private slim = 0.3

    /// <summary>
    /// The octave of a key.
    /// </summary>
    /// <param name="number">The number of the key.</param>
    /// <returns>The octave, as it is written.</returns>
    let private octave number = number / 12 - 1

    /// <summary>
    /// The octave to begin at, so that a key is in sight. It stays where it is when the key is in sight already.
    /// </summary>
    /// <param name="number">The number of the key.</param>
    /// <param name="lowest">The lowest octave seen now.</param>
    /// <returns>The lowest octave.</returns>
    let private sighted number lowest =
        lowest |> max (octave number - octaves + 1) |> min (octave number) |> max 0 |> min topmost

    /// <summary>
    /// A note as the script spells it. In a cell the name takes two characters, so that the columns stay in line.
    /// </summary>
    /// <param name="stave">Where it is written.</param>
    /// <param name="flat">Whether black keys are flats.</param>
    /// <param name="pressed">The note.</param>
    /// <returns>The sign.</returns>
    let private spelled stave flat pressed =
        let names =
            match flat with
            | true -> flats
            | false -> sharps

        let accent =
            match pressed.Accented with
            | true -> "!"
            | false -> ""

        let name = names[pressed.Number % 12]

        match stave with
        | InText -> name + string (octave pressed.Number) + accent + String.replicate pressed.Held "~"
        | InCell _ -> name.PadRight(2, '_') + string (octave pressed.Number)

    /// <summary>
    /// A note that was read, as a key.
    /// </summary>
    /// <param name="sounding">The note.</param>
    /// <returns>The key.</returns>
    let private pressed sounding =
        let (Note.Number number) = sounding.Note

        { Number = number
          Accented = sounding.Accented
          Held = sounding.Held }

    /// <summary>
    /// The keys of a step, in the order they are written.
    /// </summary>
    /// <param name="step">The step.</param>
    /// <returns>The keys.</returns>
    let private keys step =
        match step with
        | Silent -> []
        | Sounds sounding -> [ pressed sounding ]
        | Stacked several -> several |> List.map pressed

    /// <summary>
    /// The signs of a step that sound together, each with where it starts in the step.
    /// </summary>
    /// <param name="token">The step as it is written.</param>
    /// <returns>The signs.</returns>
    let private joined token =
        (string token).Split '+'
        |> Array.toList
        |> List.mapFold (fun from sign -> (from, sign), from + String.length sign + 1) 0
        |> fst

    /// <summary>
    /// The key a sign stands for.
    /// </summary>
    /// <param name="stave">Where it is written.</param>
    /// <param name="sign">The sign.</param>
    /// <returns>The key, or nothing for a rest.</returns>
    let private said stave sign =
        let plain =
            match stave with
            | InText -> string sign
            | InCell _ -> (string sign).Replace("_", "")

        match NotesReader.read plain with
        | Ok bars -> bars |> List.collect _.Steps |> List.collect (fun step -> keys step.Reading) |> List.tryHead
        | Error _ -> None

    /// <summary>
    /// The lowest octave of a keyboard that opens on a key, which then lies near the middle.
    /// </summary>
    /// <param name="number">The number of the key.</param>
    /// <returns>The octave.</returns>
    let private opening number =
        match number % 12 < 6 with
        | true -> octave number - 1 |> sighted number
        | false -> octave number |> sighted number

    /// <summary>
    /// Whether black keys are written as flats, in the way the notes around them are.
    /// </summary>
    /// <param name="signs">The signs around it.</param>
    /// <param name="sign">The sign itself.</param>
    /// <returns>True for flats.</returns>
    let private flattened signs sign =
        let bent letter sign = String.length sign > 1 && sign[1] = letter
        bent 'b' sign || not (bent 's' sign) && List.exists (bent 'b') signs && not (List.exists (bent 's') signs)

    /// <summary>
    /// The keys that sound together in a step of a quoted text.
    /// </summary>
    /// <param name="word">The step as it is written.</param>
    /// <returns>The keys in the order they are written, none for a rest or for a word that is no note.</returns>
    /// <example><code>"a3+c4+e4~" |> Key.downs</code></example>
    let downs word =
        match NotesReader.read word with
        | Ok bars -> bars |> List.collect _.Steps |> List.collect (fun step -> keys step.Reading)
        | Error _ -> []

    /// <summary>
    /// A note as a quoted text spells it, its black keys as the text has them already.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <param name="key">The note.</param>
    /// <returns>The sign.</returns>
    /// <example><code>{ Number = 61; Accented = false; Held = 0 } |> Key.spelt "db4 . f4"</code></example>
    let spelt text key =
        let signs = (string text).Split([| ' '; '+'; '|' |]) |> List.ofArray
        spelled InText (flattened signs "") key

    /// <summary>
    /// The keyboard of the note that stands at a character of a quoted text.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The keyboard, or nothing where no text of notes is written, or one that cannot be read.</returns>
    /// <remarks>A rest has a keyboard too, when a note is written in the same text. In a chord it is the one note that is pointed at.</remarks>
    let private inText text character =
        Verse.at text character
        |> Option.bind (fun (begins, notes) ->
            match NotesReader.read notes with
            | Error _ -> None
            | Ok bars ->
                let steps = bars |> List.collect _.Steps
                let sounding = steps |> List.collect (fun step -> keys step.Reading |> List.map (fun key -> step.Place.Character, key))

                let there =
                    bars
                    |> List.tryPick (fun bar ->
                        let spot step = bar.Number - 1, bar.Steps |> List.findIndex (fun other -> other.Place.Character = step.Place.Character)
                        let written = bar.Steps |> List.distinctBy _.Place.Character

                        written
                        |> List.tryFindIndex (fun step ->
                            let from = begins + step.Place.Character - 1
                            from <= character && character <= from + String.length step.Token)
                        |> Option.map (fun index -> written[index], index + 1, List.length written, spot written[index]))

                match there, sounding with
                | None, _
                | Some _, [] -> None
                | Some(step, index, count, spot), first :: _ ->
                    let near =
                        sounding
                        |> List.takeWhile (fun (place, _) -> place <= step.Place.Character)
                        |> List.tryLast
                        |> Option.defaultValue first
                        |> snd

                    let start = begins + step.Place.Character - 1
                    let several = joined step.Token
                    let which = several |> List.findIndexBack (fun (from, _) -> from = 0 || start + from <= character)
                    let from, sign = several[which]
                    let down = keys step.Reading |> List.tryItem which
                    let at = down |> Option.defaultValue near
                    let part = (string text).Substring(0, begins) |> Fader.under |> Option.defaultValue ""
                    let signs = steps |> List.collect (fun step -> joined step.Token |> List.map snd)

                    Some
                        { From = start + from
                          Stave = InText
                          Written = sign
                          First = sign
                          Stands = down
                          Near = { at with Accented = false; Held = 0 }
                          Flat = flattened signs sign
                          Lowest = opening at.Number
                          Title =
                            match part with
                            | "" -> $"note {index} of {count}"
                            | name -> $"{name} · note {index} of {count}"
                          Part = part
                          Times = steps |> List.filter (fun other -> other.Place.Character = step.Place.Character) |> List.length
                          Joined = List.length several > 1
                          Around = start, step.Token
                          Origin = step.Token
                          Together = false
                          Fellows = []
                          Alone = false
                          Spot = spot
                          Before = None
                          Returned = false
                          Silence = "." })

    /// <summary>
    /// What a cell says where no key is down.
    /// </summary>
    /// <param name="sign">What it says now.</param>
    /// <param name="down">The key that is down.</param>
    /// <returns>What it says now when that is no note, or else the sign that ends one.</returns>
    let private silent sign down =
        match down with
        | None -> sign
        | Some _ -> "off"

    /// <summary>
    /// The part that plays a channel of a page.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="page">The name of the page.</param>
    /// <param name="channel">The channel, counted from one.</param>
    /// <returns>The first name that is given to the channel, or the page's own.</returns>
    /// <example><code>1 |> Key.playing "let lead = page |> Tracker.channel 1&lt;ch>" "page"</code></example>
    let playing text page channel =
        let given = Regex.Match(text, $@"(?m)^let\s+(\w+)[^=\n]*=\s*{page}\s*\|>\s*Tracker\.channel\s+{channel}<ch>")

        match given.Success with
        | true -> given.Groups[1].Value
        | false -> page

    /// <summary>
    /// The keyboard of the note that stands at a character of a tracker page.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The keyboard, or nothing beside the note columns, and in a channel that has no note at all.</returns>
    let private inCell text character =
        Cells.pitchAt text character
        |> Option.filter (fun cell -> not (Fader.asleep text cell.From))
        |> Option.bind (fun cell ->
            let stave = InCell cell.Beside
            let down = said stave cell.Sign

            cell.Sign :: cell.Above @ cell.Below
            |> List.tryPick (said stave)
            |> Option.map (fun near ->
                let page = (string text).Substring(0, cell.From) |> Fader.under |> Option.defaultValue ""
                let part = playing text page cell.Channel
                let row = List.length cell.Above + 1
                let place = $"row {row} of {row + List.length cell.Below}"

                { From = cell.From
                  Stave = stave
                  Written = cell.Sign
                  First = cell.Sign
                  Stands = down
                  Near = near
                  Flat = flattened (cell.Above @ cell.Below) cell.Sign
                  Lowest = opening near.Number
                  Title =
                    match part with
                    | "" -> place
                    | name -> $"{name} · {place}"
                  Part = part
                  Times = 1
                  Joined = false
                  Around = cell.From, cell.Sign
                  Origin = cell.Sign
                  Together = false
                  Fellows = []
                  Alone = false
                  Spot = 0, 0
                  Before = None
                  Returned = false
                  Silence = silent cell.Sign down }))

    /// <summary>
    /// The number of the key that a cell of a tracker page says.
    /// </summary>
    /// <param name="sign">What its note column says.</param>
    /// <returns>The number, or nothing for a hit, an ended note or an empty field.</returns>
    /// <example><code>"fs4" |> Key.numbered</code></example>
    let numbered sign =
        sign |> said (InCell "") |> Option.map _.Number

    /// <summary>
    /// A key as a cell of a tracker page says it.
    /// </summary>
    /// <param name="signs">What the same channel says elsewhere, from which it is seen whether black keys are flats.</param>
    /// <param name="number">The number of the key.</param>
    /// <returns>The sign, or nothing for a key that has no name in a script.</returns>
    /// <example><code>66 |> Key.celled []</code></example>
    let celled signs number =
        match number >= least && number <= most with
        | true -> Some(spelled (InCell "") (flattened signs "") { Number = number; Accented = false; Held = 0 })
        | false -> None

    /// <summary>
    /// The keyboard of the note that stands at a character of a script, in a quoted text or in a tracker page.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The keyboard, or nothing where no note can be written.</returns>
    /// <remarks>An empty note column has a keyboard too, when its channel has a note somewhere.</remarks>
    /// <example><code>12 |> Key.at "let bass = \"a1 . c2 e2\" |> Notes.on Synths.tightBass"</code></example>
    let at text character =
        character |> inText text |> Option.orElseWith (fun () -> character |> inCell text)

    /// <summary>
    /// Whether something can be done to a note where it is written. A cell has no sign for an accent or for a longer note.
    /// </summary>
    /// <param name="touch">What is touched.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>True when it can.</returns>
    /// <example><code>key |> Key.takes Accent</code></example>
    let takes touch key =
        match key.Stave, touch with
        | InCell _, (Accent | Longer | Shorter | Chord | Single)
        | InText, Clear -> false
        | InText, Single -> key.Times > 1
        | InCell _, (Press _ | Rest | Clear | Lower | Higher)
        | InText, (Press _ | Accent | Longer | Shorter | Rest | Lower | Higher | Chord) -> true

    /// <summary>
    /// Whether the whole step is under the hand, and not one note of it.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>True when it is.</returns>
    let private gathered key =
        key.Stave = InText && (key.Together || not (List.isEmpty key.Fellows))

    /// <summary>
    /// Every key that is down under the hand, from the lowest.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>The keys.</returns>
    let private all key =
        Option.toList key.Stands @ key.Fellows |> List.sortBy _.Number

    /// <summary>
    /// The keys that sound with the one that is held.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>Their numbers.</returns>
    /// <example><code>key |> Key.beneath</code></example>
    let beneath key =
        match gathered key, key.Stave with
        | true, _ -> key.Fellows |> List.map _.Number
        | false, InCell _ -> []
        | false, InText ->
            let start, token = key.Around

            joined token
            |> List.filter (fun (from, _) -> start + from <> key.From)
            |> List.collect (snd >> downs)
            |> List.map _.Number

    /// <summary>
    /// What the script is to say for the key that is down. A key put back where it was is written as it was.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>The sign.</returns>
    /// <example><code>key |> Key.sign</code></example>
    let sign key =
        let same word = all key = (downs word |> List.sortBy _.Number)

        match gathered key, same key.First, same key.Written with
        | true, true, _ -> key.First
        | true, false, true -> key.Written
        | true, false, false ->
            match all key with
            | [] -> key.Silence
            | keys -> keys |> List.map (spelled InText key.Flat) |> String.concat "+"
        | false, _, _ ->

        match key.Stands = said key.Stave key.First && (key.Stands.IsSome || key.Stave = InText || key.Silence = key.First), key.Stands = said key.Stave key.Written with
        | true, _ -> key.First
        | false, true when key.Stands.IsSome || key.Stave = InText -> key.Written
        | false, _ -> key.Stands |> Option.map (spelled key.Stave key.Flat) |> Option.defaultValue key.Silence

    /// <summary>
    /// What stands beside a sign in its cell. A note that is ended loses its volume and its effect, which mean nothing without it.
    /// </summary>
    /// <param name="sign">The sign.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>The other columns as wide as they were, or an empty text for a note of a quoted text.</returns>
    let private beside sign key =
        match key.Stave, said key.Stave sign with
        | InText, _ -> ""
        | InCell columns, Some _ -> columns
        | InCell columns, None when sign = key.First -> columns
        | InCell columns, None ->
            columns.Split ','
            |> Array.mapi (fun index column ->
                let word = column.TrimStart()

                match index < 2 with
                | true -> column
                | false -> column.Substring(0, String.length column - String.length word) + "___".PadRight(String.length word))
            |> String.concat ","

    /// <summary>
    /// The note as it is shown.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>The sign, or a word for a rest.</returns>
    /// <example><code>key |> Key.shown</code></example>
    let shown key =
        match key.Stands with
        | Some _ -> sign key
        | None ->
            match key.Silence with
            | "." -> "rest"
            | "___"
            | "__" -> "empty"
            | silence -> silence

    /// <summary>
    /// How many characters the note takes in the script.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>The number.</returns>
    /// <example><code>key |> Key.length</code></example>
    let length key = String.length key.Written

    /// <summary>
    /// The keyboard with another key down. The marks of the note stay.
    /// </summary>
    /// <param name="number">The number of the key. One that has no name in a script changes nothing.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>The keyboard.</returns>
    let private pressing number key =
        let others = key.Fellows |> List.filter (fun other -> other.Number <> number)

        let down stands fellows =
            { key with
                Stands = Some stands
                Fellows = fellows
                Joined =
                    match gathered key with
                    | true -> not (List.isEmpty fellows)
                    | false -> key.Joined
                Near = { key.Near with Number = stands.Number }
                Lowest = key.Lowest |> sighted stands.Number }

        match number >= least && number <= most, key.Together, key.Stands with
        | false, _, _ -> key
        | true, true, Some held when held.Number = number ->
            match key.Fellows with
            | [] -> key
            | fellows ->
                let nearest = fellows |> List.minBy (fun other -> abs (other.Number - number))
                down nearest (fellows |> List.filter (fun other -> other.Number <> nearest.Number))
        | true, true, Some held when List.length others < List.length key.Fellows -> down held others
        | true, true, Some held -> down { held with Number = number; Accented = false } (held :: key.Fellows)
        | true, _, _ -> down { (key.Stands |> Option.defaultValue key.Near) with Number = number } others

    /// <summary>
    /// The keyboard with the whole step under the hand, so that keys can go down beside those that are down.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>The keyboard.</returns>
    let private gathering key =
        let start, token = key.Around

        let others =
            joined token |> List.filter (fun (from, _) -> start + from <> key.From) |> List.collect (snd >> downs)

        match gathered key with
        | true -> { key with Together = true }
        | false -> { key with Together = true; From = start; Written = token; First = key.Origin; Fellows = others; Joined = not (List.isEmpty others) }

    /// <summary>
    /// The keyboard once something on it is touched.
    /// </summary>
    /// <param name="touch">What is touched.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>The keyboard.</returns>
    /// <example><code>key |> Key.touched (Press 45)</code></example>
    let touched touch key =
        match touch, key.Stands with
        | (Accent | Longer | Shorter | Clear | Chord | Single), _ when not (key |> takes touch) -> key
        | Single, _ -> { key with Alone = not key.Alone }
        | Chord, _ when key.Together -> { key with Together = false }
        | Chord, _ -> gathering key
        | Press number, _ -> key |> pressing number
        | Accent, Some down -> { key with Stands = Some { down with Accented = not down.Accented } }
        | Longer, Some down ->
            let longer other = { other with Pressed.Held = min longest (other.Held + 1) }
            { key with Stands = Some(longer down); Fellows = key.Fellows |> List.map longer }
        | Shorter, Some down ->
            let shorter other = { other with Pressed.Held = max 0 (other.Held - 1) }
            { key with Stands = Some(shorter down); Fellows = key.Fellows |> List.map shorter }
        | Rest, Some _ when not key.Joined ->
            match key.Stave with
            | InText -> { key with Stands = None }
            | InCell _ -> { key with Stands = None; Silence = "off" }
        | Rest, None when key.Silence = "___" || key.Silence = "__" -> { key with Silence = "off" }
        | Clear, None when key.Silence = "off" || key.Silence = "cut" -> { key with Silence = "___" }
        | Clear, Some _ -> { key with Stands = None; Silence = "___" }
        | Rest, None
        | Clear, None -> { key with Stands = Some key.Near }
        | Lower, _ -> { key with Lowest = max 0 (key.Lowest - 1) }
        | Higher, _ -> { key with Lowest = min topmost (key.Lowest + 1) }
        | Accent, None
        | Longer, None
        | Shorter, None
        | Rest, Some _ -> key

    /// <summary>
    /// The keyboard once a finger comes down on one of its keys. In a cell the key that is down already comes up, and the note is gone.
    /// </summary>
    /// <param name="number">The number of the key.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>The keyboard.</returns>
    /// <example><code>key |> Key.tapped 45</code></example>
    let tapped number key =
        match key.Stave, key.Stands with
        | InCell _, Some down when down.Number = number -> key |> touched Clear
        | InCell _, _
        | InText, _ -> key |> touched (Press number)

    /// <summary>
    /// The keyboard moved by keys, black and white. From a rest the first step goes back to the note that was there.
    /// </summary>
    /// <param name="count">How many keys up, or down when it is below nought.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>The keyboard.</returns>
    /// <example><code>key |> Key.stepped 12</code></example>
    let stepped count key =
        match key.Stands with
        | None -> { key with Stands = Some key.Near; Lowest = key.Lowest |> sighted key.Near.Number }
        | Some down -> { ({ key with Together = false } |> pressing (down.Number + count)) with Together = key.Together }

    /// <summary>
    /// The keyboard as it was when it was opened.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>The keyboard.</returns>
    /// <example><code>key |> Key.putBack</code></example>
    let putBack key =
        let down = said key.Stave key.First
        let lowest = key.Lowest |> sighted (down |> Option.defaultValue key.Near).Number

        let fellows =
            match gathered key with
            | true -> downs key.First |> List.truncate 64 |> List.skip (min 1 (List.length (downs key.First)))
            | false -> []

        { key with Returned = key.Before.IsSome; Fellows = fellows; Stands = down; Lowest = lowest; Silence = (match key.Stave with InText -> "." | InCell _ -> silent key.First down) }

    /// <summary>
    /// What is to be written for the key that is down.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>The replacement, and the keyboard once it is made. Nothing, when the script says so already, or says something else there now.</returns>
    /// <example><code>key |> Key.touched (Press 45) |> Key.kept "let bass = \"a1 . c2 e2\""</code></example>
    let kept text key =
        match key.Returned, key.Before with
        | true, Some(before, opened) ->
            Verse.at text key.From
            |> Option.bind (fun (from, said) -> Verse.replaced from said before)
            |> Option.map (fun put -> put, opened)
        | true, None
        | false, _ ->

        let put = sign key
        let there = (string text).AsSpan().Slice(min key.From (String.length text))

        let now, next = key |> beside key.Written, key |> beside put

        let gone, comes =
            match now = next with
            | true -> key.Written, put
            | false -> key.Written + now, put + next

        let start, token = key.Around
        let around = token.Remove(key.From - start |> min (String.length token), String.length key.Written |> min (String.length token - (key.From - start))).Insert(key.From - start, put)

        match there.StartsWith((key.Written + now).AsSpan(), StringComparison.Ordinal), put = key.Written with
        | true, false when key.Alone && key.Times > 1 ->
            Verse.at text key.From
            |> Option.bind (fun (from, said) ->
                let bar, step = key.Spot
                let after = said |> Verse.alone bar step around
                let first = said.Remove(start - from, String.length token).Insert(start - from, key.Origin)
                let opened = { putBack key with Written = key.First; Around = start, key.Origin }

                let at =
                    NotesReader.read after
                    |> Result.toOption
                    |> Option.bind (List.tryItem bar)
                    |> Option.bind (fun bar -> List.tryItem step bar.Steps)
                    |> Option.map (fun step -> from + step.Place.Character - 1)

                match Verse.replaced from said after, at with
                | Some edit, Some at -> Some(edit, { key with From = at + key.From - start; Written = put; Around = at, around; Times = 1; Alone = false; Before = Some(first, opened) })
                | _, _ -> None)
        | true, false ->
            Some(
                { Start = key.From
                  Gone = String.length gone
                  Put = comes },
                { key with Written = put; Around = start, around }
            )
        | true, true
        | false, _ -> None

    /// <summary>
    /// The keys in sight, from the lowest.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>For each key its number, whether it is black, and its middle, counted in white keys from the left.</returns>
    /// <example><code>key |> Key.sight</code></example>
    let sight key =
        [ for turn in 0 .. octaves - 1 do
              for step in 0..11 do
                  let below = whites |> List.filter (fun white -> white < step) |> List.length
                  let black = not (List.contains step whites)

                  let middle =
                      match black with
                      | true -> float (7 * turn + below)
                      | false -> float (7 * turn + below) + 0.5

                  12 * (key.Lowest + turn + 1) + step, black, middle ]
        |> List.filter (fun (number, _, _) -> number <= most)

    /// <summary>
    /// Where the key that is down lies on the whole keyboard.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>Its middle, counted in white keys from the lowest octave there is. For a rest it is the key it goes back to.</returns>
    /// <example><code>key |> Key.lamp</code></example>
    let lamp key =
        let number = (key.Stands |> Option.defaultValue key.Near).Number
        let lowest = octave number

        { key with Lowest = lowest }
        |> sight
        |> List.tryPick (fun (other, _, middle) ->
            match other = number with
            | true -> Some(float (7 * lowest) + middle)
            | false -> None)
        |> Option.defaultValue 0.0

    /// <summary>
    /// The key at a place of the keyboard. The black keys lie over the white ones.
    /// </summary>
    /// <param name="across">How far from the left, counted in white keys.</param>
    /// <param name="down">How far down, from nought to one.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>The number of the key, or nothing beside the keyboard.</returns>
    /// <example><code>key |> Key.under 0.5 0.9</code></example>
    let under across down key =
        let keys = key |> sight
        let black = keys |> List.tryFind (fun (_, black, middle) -> black && down < deep && abs (across - middle) < slim)
        let white = keys |> List.tryFind (fun (_, black, middle) -> not black && floor across = middle - 0.5)

        match down >= 0.0 && down <= 1.0 with
        | true -> black |> Option.orElse white |> Option.map (fun (number, _, _) -> number)
        | false -> None

    /// <summary>
    /// What is said of the note beside its name.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>The words, or an empty text.</returns>
    /// <example><code>key |> Key.told</code></example>
    let told key =
        match key.Times with
        | 1 -> ""
        | times when key.Alone -> $"One of {times}: the others stay as they are"
        | times -> $"Played {times} times in this text"
