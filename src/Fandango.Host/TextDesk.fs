namespace Fandango.Host

open System
open System.IO
open System.Collections.Concurrent
open System.Text
open XenoAtom.Terminal
open XenoAtom.Terminal.UI
open XenoAtom.Terminal.UI.Commands
open XenoAtom.Terminal.UI.Controls
open XenoAtom.Terminal.UI.Input
open XenoAtom.Terminal.UI.Styling
open XenoAtom.Terminal.UI.Text
open Fandango.Scene

/// <summary>
/// How a piece of text is painted.
/// </summary>
type Paint =
    | Plain
    | Quiet
    | Strong
    | Reversed
    | Inked of int
    | Faint of int
    | Struck of int
    | Ringing of int
    | Unseen

/// <summary>
/// A piece of text at a place, counted in characters.
/// </summary>
type Stroke =
    {
        /// The column, from nought.
        Across: int
        /// The line, from nought.
        Down: int
        /// The text.
        Text: string
        /// How it is painted.
        Paint: Paint
    }

/// <summary>
/// The text version, ready to be run.
/// </summary>
type TextFace =
    {
        /// What the terminal shows.
        Root: Visual
        /// The editor of the script.
        Script: CodeEditor
        /// Takes in what happened since the last call. It is called once for each frame.
        Follow: unit -> unit
        /// Whether the person has asked to leave, and nothing they changed is waiting to be saved.
        Done: unit -> bool
        /// Stops the sound and lets the names go.
        Leave: unit -> unit
    }

/// <summary>
/// What the text version keeps between two frames.
/// </summary>
type private Kept =
    {
        /// The song and what was told about it.
        Studio: Studio
        /// The open menu.
        Menu: Menu option
        /// The editor when it was last looked at.
        Moment: Moment
        /// Where the example that the next letter replaces begins, and where it ends.
        Example: (int * int) option
        /// The names a server gave last.
        Found: Found option
        /// The song as a file.
        Paper: Paper
        /// What the guesses are made from.
        Pupil: Pupil
        /// When the caret came to rest, in seconds, while the guesses for it are still to come.
        Resting: float option
    }

module TextDesk =

    let private colours = [ 6; 3; 5; 2; 1; 4 ]

    let private names = 11

    let unused = KeyGesture(key = TerminalKey.F12, modifiers = (TerminalModifiers.Ctrl ||| TerminalModifiers.Alt))

    let private powered = "Powered by Fonia"

    let private keys = "F5 play  F6 stop  F2 songs  Ctrl+O open  Ctrl+S save  Tab accept  Ctrl+Q leave"

    /// <summary>
    /// A paint in the terminal's own colours, which follow its light or dark theme.
    /// </summary>
    /// <param name="paint">The paint.</param>
    /// <returns>The style.</returns>
    let private style paint =
        let ink index = Style.None.WithForeground(Color.Basic16 index)

        match paint with
        | Plain -> Style.None
        | Quiet -> Style.None.AddTextStyle TextStyle.Dim
        | Strong -> Style.None.AddTextStyle TextStyle.Bold
        | Reversed -> Style.None.AddTextStyle TextStyle.Invert
        | Inked index -> (ink index).AddTextStyle TextStyle.Bold
        | Faint index -> (ink index).AddTextStyle TextStyle.Dim
        | Struck index -> ((ink index).AddTextStyle TextStyle.Bold).AddTextStyle TextStyle.Invert
        | Ringing index -> ((ink index).AddTextStyle TextStyle.Bold).AddTextStyle TextStyle.Underline
        | Unseen -> Style.None.AddTextStyle TextStyle.Hidden

    /// <summary>
    /// A stroke.
    /// </summary>
    /// <param name="across">The column.</param>
    /// <param name="down">The line.</param>
    /// <param name="paint">How it is painted.</param>
    /// <param name="text">The text.</param>
    /// <returns>The stroke.</returns>
    let private stroke across down paint text =
        { Across = across; Down = down; Text = text; Paint = paint }

    /// <summary>
    /// A text cut to a width, with dots where it does not fit.
    /// </summary>
    /// <param name="wide">The width.</param>
    /// <param name="text">The text.</param>
    /// <returns>The text.</returns>
    let private cut wide text =
        match String.length text <= max 1 wide with
        | true -> text
        | false -> text.Substring(0, max 0 (wide - 1)) + "…"

    /// <summary>
    /// How many lines one lane takes.
    /// </summary>
    /// <param name="lines">The lines there are for all the lanes.</param>
    /// <param name="count">How many lanes there are.</param>
    /// <returns>The lines of a lane, and the empty lines after it.</returns>
    /// <example><code>TextDesk.fitted 20 5</code></example>
    let fitted lines count =
        match lines / max 1 count with
        | few when few <= 1 -> 1, 0
        | each -> min 4 (each - 1), 1

    /// <summary>
    /// The characters of one lane: for each bar of colour its line, its first and last column, and the half of the line it fills.
    /// </summary>
    /// <param name="high">The lines of the lane.</param>
    /// <param name="wide">The columns of the lane.</param>
    /// <returns>The line from the top, the first column, how many columns, and the character.</returns>
    /// <example><code>block |> TextDesk.placed 3 40</code></example>
    let placed high wide { Height = height; Block.From = first; Until = last } =
        let level = round (height * float (2 * high - 1)) |> int
        let from = min (wide - 1) (int (round (first * float wide)))
        let until = min wide (int (round (last * float wide)))

        let half =
            match level % 2 with
            | 0 -> "▄"
            | _ -> "▀"

        high - 1 - level / 2, from, max 1 (until - from - 1), half

    /// <summary>
    /// One part: its name, its bars of colour, the middle of the bars shown and the playhead.
    /// </summary>
    /// <param name="columns">The columns of a lane.</param>
    /// <param name="lines">The lines of a lane.</param>
    /// <param name="gap">The empty lines after it.</param>
    /// <param name="head">The playhead, as a share of the lane.</param>
    /// <param name="index">The place of the lane, from nought.</param>
    /// <returns>The strokes, in the order they are drawn.</returns>
    let private lane columns lines gap head index { Lane.Name = name; Blocks = blocks; Entered = entered } =
        let top = 1 + index * (lines + gap)
        let colour = colours[index % List.length colours]
        let upright at paint text = [ for line in top .. top + lines - 1 -> stroke (names + at) line paint text ]

        let known = name.Substring(0, int (round (entered * float name.Length)))

        stroke 1 (top + (lines - 1) / 2) Plain (cut (names - 2) known) :: upright (columns / 2) Quiet "┊"
        @ (blocks
           |> List.map (fun block ->
               let line, from, long, half = placed lines columns block

               let paint, mark =
                   match block.Glow with
                   | glow when glow > 0.8 -> Inked colour, "█"
                   | glow when glow > 0.0 -> Inked colour, half
                   | _ -> Faint colour, half

               stroke (names + from) (top + line) paint (String.replicate (int (round (float long * block.Seen))) mark)))
        @ upright (min (columns - 1) (int (head * float columns))) Strong "│"

    let private dialWide = 14

    /// <summary>
    /// The columns the dial of the voices takes at the right of the room.
    /// </summary>
    /// <param name="wide">The columns.</param>
    /// <param name="high">The lines of the page.</param>
    /// <returns>The columns. None, where there is no room for it: its figures are then all there is.</returns>
    let private beside wide high =
        match wide >= 50 && high >= 30 with
        | true -> dialWide
        | false -> 0

    /// <summary>
    /// The voices on a dial of three lines: an arc, red at its end, and a needle, drawn in the dots of Braille signs, with the unit on the line under them.
    /// </summary>
    /// <param name="left">The first column.</param>
    /// <param name="top">The first line.</param>
    /// <param name="voices">The voices.</param>
    /// <returns>The strokes.</returns>
    let private dial left top voices =
        let at share far =
            let angle = (share - 0.5) * Math.PI / 1.7
            int (round (12.5 + far * sin angle)), int (round (13.0 - far * cos angle))

        let dots spots = spots |> List.filter (fun (across, down) -> across >= 0 && across < 26 && down >= 0 && down < 12) |> List.distinct
        let arc = [ 0..60 ] |> List.map (fun step -> at (float step / 60.0) 12.5) |> dots
        let needle = [ 0..20 ] |> List.map (fun step -> at voices.Swing (float step / 2.0)) |> dots
        let edge = at Board.strained 12.5 |> fst
        let weights = [ 1; 8; 2; 16; 4; 32; 64; 128 ]
        let bit (across, down) = weights[2 * (down % 4) + across % 2]
        let cell (across, down) = across / 2, down / 4
        let pointed = needle |> List.map cell |> Set.ofList

        arc @ needle
        |> List.distinct
        |> List.groupBy cell
        |> List.map (fun ((across, down) as place, within) ->
            let sign = 0x2800 + List.sumBy bit within |> char |> string

            let paint =
                match Set.contains place pointed, 2 * across + 1 >= edge with
                | true, _ -> Strong
                | false, true -> Inked 1
                | false, false -> Quiet

            stroke (left + across) (top + down) paint sign)
        |> List.append [ stroke (left + 3) (top + 3) Quiet Board.voicesUnit ]

    /// <summary>
    /// The columns one channel takes at the least beside the drawing of the room: a dot, its name and its peak. What is left over is for its bar.
    /// </summary>
    /// <param name="board">What is shown.</param>
    /// <returns>The columns of the longest name, and of the whole.</returns>
    let private broad board =
        let name =
            board.Output
            |> Option.map (_.Channels >> List.map (Board.channel >> String.length))
            |> Option.defaultValue []
            |> List.fold max 1

        name, name + 10

    /// <summary>
    /// How the channels stand beside the drawing of the room, and the lines the room then takes, the rule above it included. Two thirds of the page are for the parts: where the channels would take more, their bars give way first, then their names.
    /// </summary>
    /// <param name="wide">The columns.</param>
    /// <param name="high">The lines of the page.</param>
    /// <param name="board">What is shown.</param>
    /// <returns>How many named channels stand side by side, or nothing when there are too many to name, and the lines.</returns>
    let private abreast wide high board =
        let aside = beside wide high
        let wide = wide - aside
        let count = board.Output |> Option.map (_.Channels >> List.length) |> Option.defaultValue 0
        let _, least = broad board

        let scant =
            match high >= 30, aside with
            | true, 0 -> 6
            | true, _ -> 7
            | false, _ -> 4

        let stood each =
            let columns = (wide - 18) / each |> max 1
            Some columns, max scant (3 + (count + columns - 1) / columns)

        [ stood (least + 9); stood least ]
        |> List.tryFind (fun (_, lines) -> least <= wide - 18 && lines <= max 5 (high / 3))
        |> Option.defaultValue (None, max 5 scant)

    /// <summary>
    /// The room under its title, turned to the left and seen a little from above: the listener, who looks to the far left, in the middle of the lower three lines, and every channel of the output about them. With six lines or more, what is overhead stands on a dome in the two lines above, and a sound there has a line down to the ears; with fewer, it is drawn at the ears. A channel is drawn as strongly as
    /// it sounds, and each strike sends a round out from the loudspeakers that are heard, while there are at most two and no part moves. A part
    /// with a place of its own is a ring in the colour of its lane, or a triangle that points up when it is above the ears and down when it is below; when none has one, a ring stands where the sound is among
    /// the loudspeakers. Beside the room each channel has the bar of its level, or a sign
    /// of its height where there are too many to name.
    /// </summary>
    /// <param name="wide">The columns there are.</param>
    /// <param name="standing">How many named channels stand side by side, or nothing when there are too many to name.</param>
    /// <param name="top">The line it begins on.</param>
    /// <param name="below">The lines there are, the rule above it included.</param>
    /// <param name="aside">The columns at its right that the dial of the voices takes.</param>
    /// <param name="board">What is shown.</param>
    /// <returns>The strokes.</returns>
    let private room wide standing top below aside board =
        let across = wide
        let wide = wide - aside

        let roof =
            match below >= 6 with
            | true -> 2
            | false -> 0

        let ears = top + 2 + roof

        let seen reach (right, front, above) =
            let aside, away = Board.turned (right, front)

            let lift =
                match roof, above > 0.3 with
                | 0, _
                | _, false -> 0.0
                | _, true -> 2.5

            8 + int (round (aside * reach)), ears - int (round (away * 1.2 + lift)) |> max (top + 1) |> min (ears + 1)

        let share mark =
            mark |> Board.loudness board |> Option.map _.Share |> Option.defaultValue 0.0

        let paint mark =
            match share mark > 0.0 with
            | true -> Inked 6
            | false -> Faint 6

        let rounds =
            match board.Movers, board.Output with
            | [], Some { Channels = [ _ ] | [ _; _ ] } -> board.Rounds
            | _, _ -> []

        let speaker mark =
            match mark.Where with
            | At(right, front, above) ->
                let across, line = seen 6.0 (right, front, above)
                let paint = paint mark

                match rounds, share mark > 0.4 with
                | gone :: _, true when gone < 0.25 -> [ stroke (across - 1) line paint "(■)" ]
                | gone :: _, true when gone < 0.5 -> [ stroke (across - 2) line paint "("; stroke across line paint "■"; stroke (across + 2) line paint ")" ]
                | _, _ -> [ stroke across line paint "■" ]
            | Low
            | Unstated -> []

        let dome =
            match roof with
            | 0 -> []
            | _ ->
                [ stroke 5 (ears - 3) Quiet "╭─────╮"
                  stroke 3 (ears - 2) Quiet "╱"
                  stroke 13 (ears - 2) Quiet "╲"
                  stroke 2 (ears - 1) Quiet "│"
                  stroke 14 (ears - 1) Quiet "│" ]

        let columns = standing |> Option.defaultValue 1
        let name, least = broad board
        let span = (wide - 18) / columns |> max least
        let cells = span - least - 1

        let shade level =
            match level >= Board.hot, level >= Board.warm with
            | true, _ -> 1
            | false, true -> 3
            | false, false -> 6

        let meter left line loud =
            let reached, held = loud |> Option.map (Board.metered cells) |> Option.defaultValue (0, None)

            [ for cell in 0 .. cells - 1 do
                  let shade = shade ((float cell + 0.5) / float cells)

                  match cell < reached || held = Some cell with
                  | true -> stroke (left + cell) line (Inked shade) "▌"
                  | false -> stroke (left + cell) line (Faint shade) "·" ]

        let mover { Mover.Lane = lane; Rightwards = right; Forwards = front; Upwards = height; Shine = shine; Trail = trail } =
            let colour = colours[lane % List.length colours]
            let across, line = seen 5.0 (right, front, height)
            let _, foot = seen 5.0 (right, front, 0.0)

            let was =
                trail
                |> List.map (seen 5.0)
                |> List.distinct
                |> List.truncate 3
                |> List.map (fun (across, line) -> stroke across line (Faint colour) "∙")

            let sign =
                match height > 0.3, height < -0.3, shine > 0.6 with
                | true, _, true -> "▲"
                | true, _, false -> "△"
                | false, true, true -> "▼"
                | false, true, false -> "▽"
                | false, false, true -> "◉"
                | false, false, false -> "○"

            was, ([ line + 1 .. foot ] |> List.map (fun line -> stroke across line (Faint colour) "┆")) @ [ stroke across line (Inked colour) sign ]

        let under, over =
            match board.Movers, Board.gathered board with
            | _ :: _ as moving, _ ->
                let trails, signs = moving |> List.map mover |> List.unzip
                List.concat trails, List.concat signs
            | [], None -> [], []
            | [], Some(spot, _) ->
                let across, line = seen 6.0 spot
                [ stroke across line (Inked 3) "○" ], []

        let label index mark =
            let left, line = 18 + index % columns * span, top + 3 + index / columns
            let dot = "·•●"[int (2.99 * share mark)]
            let loud = mark |> Board.loudness board
            let told = loud |> Option.map Board.peak |> Option.defaultValue ""

            [ stroke left line (paint mark) (string dot)
              stroke (left + 2) line Plain (cut (wide - left - 2) (Board.channel mark))
              stroke (left + span - 7) line Quiet (cut (wide - left - span + 7) told) ]
            @ meter (left + 3 + name) line loud

        let crowded () =
            let each, signs = board |> Board.crowded (wide - 18 - (wide - 18) / 9)

            stroke 18 (top + 3) Plain (cut (wide - 18) (Board.crowd each board))
            :: (signs
                |> List.mapi (fun index loud ->
                    let share = loud |> Option.map _.Share |> Option.defaultValue 0.0

                    let paint =
                        match share > 0.0 with
                        | true -> Inked(shade share)
                        | false -> Faint 6

                    let sign = "▁▂▃▄▅▆▇█"[int (7.99 * share)]
                    stroke (18 + index + index / 8) (top + 4) paint $"{sign}"))

        let channels =
            match board.Output with
            | None -> []
            | Some { Channels = [] } -> [ stroke 18 (top + 2) Quiet (cut (wide - 18) Board.noOutput) ]
            | Some output ->
                stroke 18 (top + 1) Quiet (cut (across - 18) (Board.device output))
                :: stroke 18 (top + 2) Quiet (cut (across - 18) (Board.format output))
                :: (output.Channels |> List.collect speaker)
                @ (match standing with
                   | Some _ -> output.Channels |> List.mapi label |> List.concat
                   | None -> crowded ())

        let title = Board.roomTitle + " "
        let count = $" {Board.polyphonyTitle} {Board.voices board.Voices}"
        let rule = across - String.length title - String.length count |> max 0

        [ stroke 0 top Plain title
          stroke (String.length title) top Quiet (String.replicate rule "─")
          stroke (String.length title + rule) top Plain (cut (across - String.length title - rule) count)
          stroke 8 ears Quiet "◤" ]
        @ dome
        @ under
        @ channels
        @ over
        @ (match aside with
           | 0 -> []
           | _ -> dial (across - 13) (top + 3) board.Voices)

    /// <summary>
    /// The parts and the room, in the columns and the lines there are.
    /// </summary>
    /// <param name="wide">The columns.</param>
    /// <param name="high">The lines.</param>
    /// <param name="board">What is shown.</param>
    /// <returns>The strokes.</returns>
    /// <remarks>Parts that do not fit are counted in words, never left out in silence.</remarks>
    /// <example><code>Studio.opened |> Studio.board 0.0 |> TextDesk.page 60 30</code></example>
    let page wide high (board & { Board.Lanes = lanes; Head = head }) =
        let standing, below = abreast wide high board
        let free = high - below - 1
        let columns = wide - names - 1
        let count = List.length lanes
        let tall, gap = fitted free count

        let parts =
            match count with
            | 0 -> [ stroke 1 1 Quiet (cut (wide - 2) Board.nothingPlayed) ]
            | many when many * (tall + gap) <= free ->
                lanes |> List.mapi (lane columns tall gap head) |> List.concat
            | many ->
                let kept = max 0 (free - 1)

                (lanes |> List.truncate kept |> List.mapi (lane columns tall gap head) |> List.concat)
                @ [ stroke 1 (1 + kept) Quiet (cut (wide - 2) $"and {many - kept} more, in a taller terminal") ]

        parts @ room wide standing (max 0 (high - below)) below (beside wide high) board

    /// <summary>
    /// The line above: the song, whether it sounds and is saved, and where it stands.
    /// </summary>
    /// <param name="wide">The columns.</param>
    /// <param name="saved">Whether the song is saved as it stands.</param>
    /// <param name="board">What is shown.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>Studio.opened |> Studio.board 0.0 |> TextDesk.above 100 true</code></example>
    let above wide saved board =
        let song =
            match board.Song with
            | "" -> "No song"
            | song -> song

        let position = Board.position board
        let from = wide - String.length position - 1

        let beats =
            match board.Bars with
            | 0 -> []
            | _ ->
                [ for index in 0 .. Board.beatsInBar - 1 ->
                      match index = board.Beat - 1 && board.Pulse > 0.0, board.Pulse > 0.3 with
                      | true, true -> stroke (from - 10 + 2 * index) 0 (Inked 6) "●"
                      | true, false -> stroke (from - 10 + 2 * index) 0 Plain "●"
                      | false, _ -> stroke (from - 10 + 2 * index) 0 Quiet "○" ]

        let doing =
            match board.Loading with
            | None -> Board.state board
            | Some share ->
                let full = int (round (16.0 * share))
                let sign = "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏"[int (10.0 * board.Turn) % 10]
                $"{sign} {Board.state board} " + String.replicate full "█" + String.replicate (16 - full) "░" + $" {Board.loaded board}"

        let state =
            match saved with
            | true -> doing
            | false -> doing + "   Not saved"

        [ stroke 1 0 Strong song
          stroke (String.length song + 4) 0 Plain state
          stroke from 0 Strong position ]
        @ beats

    /// <summary>
    /// A menu in a frame, inside the terminal.
    /// </summary>
    /// <param name="wide">The columns of the terminal.</param>
    /// <param name="high">The lines of the terminal.</param>
    /// <param name="across">The column of what it belongs to.</param>
    /// <param name="down">The line of what it belongs to.</param>
    /// <param name="menu">The menu.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>menu |> TextDesk.listed 100 30 1 0</code></example>
    let listed wide high across down menu =
        let rows = menu |> Menu.seen 8
        let long = rows |> List.map (fun (row, _) -> String.length row.Shown) |> List.max |> min 40
        let left = min across (wide - long - 4) |> max 0

        let top =
            match down + List.length rows + 3 <= high with
            | true -> down + 1
            | false -> down - List.length rows - 2 |> max 0

        let line edge = String.replicate (long + 2) "─" |> fun middle -> fst edge + middle + snd edge

        [ stroke left top Plain (line ("┌", "┐"))
          yield!
              rows
              |> List.mapi (fun index (row, chosen) ->
                  let paint =
                      match chosen with
                      | true -> Reversed
                      | false -> Plain

                  [ stroke left (top + index + 1) Plain "│"
                    stroke (left + 1) (top + index + 1) paint (" " + (cut long row.Shown).PadRight long + " ")
                    stroke (left + long + 3) (top + index + 1) Plain "│" ])
              |> List.concat
          stroke left (top + List.length rows + 1) Plain (line ("└", "┘")) ]

    /// <summary>
    /// A surface that draws strokes.
    /// </summary>
    /// <param name="drawn">The strokes for a width and a height.</param>
    /// <returns>The surface.</returns>
    let private surface drawn =
        let held =
            Canvas(
                Action<CanvasContext>(fun area ->
                    for stroke in drawn area.Size.Width area.Size.Height do
                        area.WriteText(stroke.Across, stroke.Down, stroke.Text, style stroke.Paint))
            )

        held.HorizontalAlignment <- Align.Stretch
        held.VerticalAlignment <- Align.Stretch
        held

    /// <summary>
    /// The colour of a word of F#.
    /// </summary>
    /// <param name="word">What the word is.</param>
    /// <returns>The paint.</returns>
    let private worded word =
        match word with
        | Keyword -> Inked 5
        | Quoted -> Inked 2
        | Number -> Inked 3
        | Owner -> Inked 6
        | Remark -> Quiet

    /// <summary>
    /// Runs with one stretch cut out of them.
    /// </summary>
    /// <param name="runs">The runs, each its first character, its length and its paint.</param>
    /// <param name="cut">The stretch.</param>
    /// <returns>The runs, none of them inside the stretch.</returns>
    let private apart runs cut =
        let first, long, _ = cut
        let last = first + long

        runs
        |> List.collect (fun (from, count, paint) ->
            [ from, min count (first - from), paint
              max from last, from + count - max from last, paint ]
            |> List.filter (fun (_, count, _) -> count > 0)
            |> List.distinct)

    /// <summary>
    /// What colours the script: its words, over them the section that is playing, and over that the signs that sound.
    /// </summary>
    /// <param name="known">How many lines have come into view, or nothing when all have.</param>
    /// <param name="sounding">The section and the signs, each its first character in the script, its length and its paint. A later one lies over an earlier one.</param>
    /// <returns>The colouring. The editor colours again only when it is given another, so a new one is made for a change.</returns>
    let private painted known sounding =
        CodeEditorLineHighlighter(fun request runs ->
            let line, start, long = request.LineIndex, request.LineStart, request.LineLength
            let snapshot = request.Snapshot

            match known |> Option.exists (fun lines -> line >= lines) with
            | true -> runs.Add(StyledRun(0, long, style Unseen))
            | false ->
                let marked =
                    sounding
                    |> List.map (fun (from, count, paint) ->
                        let first, last = max from start, min (from + count) (start + long)
                        first - start, last - first, paint)
                    |> List.filter (fun (_, count, _) -> count > 0)

                let plain =
                    String.init long (fun index -> string snapshot[start + index])
                    |> Syntax.runs
                    |> List.map (fun (from, count, word) -> from, count, worded word)

                marked
                |> List.fold (fun runs cut -> cut :: apart runs cut) plain
                |> List.sortBy (fun (from, _, _) -> from)
                |> List.iter (fun (from, count, paint) -> runs.Add(StyledRun(from, count, style paint))))
        |> Delegator

    /// <summary>
    /// The text version of the desk: the same four regions as the window, on the same studio, player and names.
    /// </summary>
    /// <param name="names">Where the editor gets its names.</param>
    /// <param name="memory">Where the habits the guesses learn from are kept.</param>
    /// <param name="shelf">Where songs are kept.</param>
    /// <param name="folder">The folder whose songs are offered first.</param>
    /// <param name="playerFor">Makes the player, given what hears its reports.</param>
    /// <param name="clock">Tells the time in seconds, from any start.</param>
    /// <param name="weigh">Tells once how many voices this machine can sound, when that is found, and holds nothing up.</param>
    /// <param name="speakers">Tells what the sound goes to, at once and whenever that changes, and gives what stops the telling.</param>
    /// <returns>The text version, ready to be run.</returns>
    /// <remarks>What other threads tell waits in a queue until the next frame, so everything shown changes on one thread.</remarks>
    /// <example><code>Loudspeakers.ofThisSystem |> TextDesk.desk (Names.fromCompiler ()) (Memory.ofThisPerson ()) (Shelf.onDisk ()) "." Player.inChildSession Panels.ticking Machine.weighed</code></example>
    let desk names memory shelf folder playerFor clock weigh speakers =
        let arrived = ConcurrentQueue()

        let kept =
            State
                { Studio = Studio.opened
                  Menu = None
                  Moment = { Text = ""; Caret = 0 }
                  Example = None
                  Found = None
                  Paper = Paper.blank
                  Pupil = Pupil.taughtBy memory
                  Resting = Some(clock ()) }

        let script = CodeEditor("", ShowLineNumbers = true, WordWrap = false)
        script.HorizontalAlignment <- Align.Stretch
        script.VerticalAlignment <- Align.Stretch

        script.SetStyle(
            CodeEditorStyle(
                Background = Color.Default,
                MarginBackground = Color.Default,
                CurrentLineBackground = Color.Default,
                ActiveLineNumberForeground = Color.Default
            )
        )

        let shown = State(Studio.board (clock ()) Studio.opened)
        let coloured = ref None

        let gliding = ref None

        let glide () =
            match !gliding with
            | None -> ()
            | Some(from, until, since) ->
                let gone = clock () |> Motion.eased since 0.6
                script.Scroll.SetOffset(script.Scroll.OffsetX, int (round (float from + gone * float (until - from))))

                match gone >= 1.0 with
                | true -> gliding := None
                | false -> ()

        let seek () =
            let studio = kept.Value.Studio

            script.Scroll.ViewportHeight
            |> Follow.towards studio.Script (studio.Sung @ studio.Cast) script.Scroll.OffsetY
            |> Option.iter (fun target -> gliding := Some(script.Scroll.OffsetY, target, clock ()))

        let look () =
            glide ()
            let studio = kept.Value.Studio
            shown.Value <- Studio.board (clock ()) studio

            let known =
                match shown.Value.Opened >= 1.0 with
                | true -> None
                | false -> Some(int (45.0 * shown.Value.Opened))

            let text = string script.Text

            let played =
                shown.Value.Passing
                |> List.filter (fun section -> section.Gone < 1.0)
                |> Follow.passed studio.Script text
                |> List.collect (fun section ->
                    let filled = int (round (section.Gone * float section.Signs))
                    [ section.FirstSign, filled, Ringing 6; section.FirstSign + filled, section.Signs - filled, Inked 6 ])

            let signs =
                shown.Value.Lit
                |> Follow.moved studio.Script text
                |> List.map (fun sign ->
                    let colour = colours[sign.Lane % List.length colours]

                    match sign.Shine > 0.6 with
                    | true -> sign.From, sign.Count, Struck colour
                    | false -> sign.From, sign.Count, Ringing colour)

            let wrong = studio |> Studio.wrong text |> Option.map (fun (from, count) -> from, count, Struck 1) |> Option.toList
            let sounding = played @ signs @ wrong

            match !coloured = Some(known, sounding) with
            | true -> ()
            | false ->
                coloured := Some(known, sounding)
                script.Highlighter <- painted known sounding

        let board () = shown.Value
        let become change = kept.Value <- { kept.Value with Studio = change kept.Value.Studio }

        let deaf = speakers (fun output -> arrived.Enqueue(fun () -> become (Studio.through output)))
        let offer menu = kept.Value <- { kept.Value with Menu = menu }
        let now () = { Text = string script.Text; Caret = script.CaretIndex }
        let player = playerFor (fun report -> arrived.Enqueue(fun () ->
                    let changed = Studio.sounding kept.Value.Studio
                    become (Studio.told (clock ()) report)

                    match report with
                    | Report.Began _ -> if not changed then seek ()
                    | Report.Given _
                    | Report.Placed _
                    | Report.Note _
                    | Report.Hit _
                    | Report.At _
                    | Report.Levels _
                    | Report.Voices _
                    | Report.Ready _
                    | Report.Failed _
                    | Report.Misread _
                    | Report.Ended
                    | Report.Quiet -> ()))

        weigh (fun voices ->
            player.Carry voices
            arrived.Enqueue(fun () -> become (Studio.carrying (clock ()) voices)))

        let give () =
            become (Studio.sent (string script.Text))
            player.Play(kept.Value.Paper |> Paper.score (string script.Text))

        let hear () =
            match Studio.due (clock ()) kept.Value.Studio && not (String.IsNullOrWhiteSpace script.Text) with
            | true -> give ()
            | false -> ()

        let play () =
            match String.IsNullOrWhiteSpace script.Text with
            | true -> ()
            | false ->
                give ()
                let taught, fresh = kept.Value.Pupil |> Pupil.played (string script.Text)
                kept.Value <- { kept.Value with Pupil = taught }
                memory.Keep fresh

        let stop () =
            player.Stop()
            become (Studio.told (clock ()) Report.Ended)

        let write text caret =
            script.Text <- text
            script.CaretIndex <- caret
            kept.Value <- { kept.Value with Moment = now (); Menu = None; Example = None }
            become (Studio.touched (clock ()))

        let lacking = ref false
        let offered = Shelf.offered shelf
        let choices = ref []
        let finished = ref false
        let changed () = kept.Value.Paper |> Paper.changed (string script.Text)

        let put next =
            let text = next.Kept.Body
            stop ()
            write text 0

            kept.Value <-
                { kept.Value with
                    Paper = next
                    Pupil = kept.Value.Pupil |> Pupil.opened text }

            gliding := None
            script.Scroll.SetOffset(0, 0)
            become (Studio.shown (clock ()) { Title = next.Called; Text = text })

        let choose question answers =
            choices := answers
            become (Studio.says question)

            answers
            |> List.map (fun (answer, _) -> { Shown = answer; Written = answer; Dropped = 0; Past = 0; Holes = [] })
            |> Menu.over Answers
            |> offer

        let typing question suggested act =
            let box = TextBox(string suggested)
            let dialog = Dialog(TextBlock(string question), box)
            dialog.Width <- Nullable 64

            let bound name key act =
                Command(
                    Id = $"fandango.typing.{name}",
                    LabelMarkup = name,
                    Gesture = Nullable(KeyGesture(key = key)),
                    Presentation = CommandPresentation.None,
                    Execute =
                        (fun _ ->
                            let typed = string box.Text
                            dialog.Close()
                            script.App |> Option.ofObj |> Option.iter (fun app -> app.Focus script)
                            act typed)
                )
                |> box.AddCommand
                |> ignore

            bound "take" TerminalKey.Enter (fun typed ->
                match String.IsNullOrWhiteSpace typed with
                | true -> ()
                | false -> typed |> Shelf.pointed |> act)

            bound "close" TerminalKey.Escape ignore
            dialog.Show()
            script.App |> Option.ofObj |> Option.iter (fun app -> app.Focus box)
            box.CaretIndex <- String.length box.Text

        let store path next =
            let score = kept.Value.Paper |> Paper.score (string script.Text)

            match shelf.Store path score with
            | Error fault -> become (Studio.says (Shelf.said path fault))
            | Ok() ->
                let paper = Paper.filed path score
                kept.Value <- { kept.Value with Paper = paper }
                become (fun studio -> { studio with Song = paper.Called; Said = $"Saved in {path}" })
                next ()

        let save elsewhere next =
            match kept.Value.Paper.Place, elsewhere with
            | Some path, false -> store path next
            | Some _, true
            | None, _ ->
                typing "Save the song as" (Path.Combine(folder, Paper.called kept.Value.Paper + SongFile.ending)) (fun path ->
                    match shelf.Load path with
                    | Error ShelfFault.Missing -> store path next
                    | Ok _
                    | Error _ ->
                        choose $"Replace {Path.GetFileName path}, which is there already?" [ "Cancel", ignore; "Replace", (fun () -> store path next) ])

        let freely next =
            match changed () with
            | false -> next ()
            | true ->
                choose
                    $"Save “{Paper.called kept.Value.Paper}”? What you changed is lost if you don't."
                    [ "Save", (fun () -> save false next)
                      "Don't save", next
                      "Cancel", ignore ]

        let load path =
            match shelf.Load path with
            | Ok score -> put (Paper.filed path score)
            | Error fault -> become (Studio.says (Shelf.said path fault))

        let elsewhere = "Another file…"

        let fetch () =
            freely (fun () ->
                (shelf.Songs folder |> List.map (fun path -> { Shown = string (Path.GetFileNameWithoutExtension path); Written = path; Dropped = 0; Past = 0; Holes = [] }))
                @ [ { Shown = elsewhere; Written = ""; Dropped = 0; Past = 0; Holes = [] } ]
                |> Menu.over Files
                |> offer)

        let offerSongs () =
            offered
            |> List.map (fun (title, _) -> { Shown = title; Written = title; Dropped = 0; Past = 0; Holes = [] })
            |> Menu.over Songs
            |> offer

        let rec suggest wished =
            let next = now () |> Menu.prompted kept.Value.Pupil.Learnt wished kept.Value.Found
            kept.Value <- { kept.Value with Menu = next.Menu; Resting = None }

            match next.Asking with
            | None -> ()
            | Some start ->
                let { Moment.Text = text; Caret = caret } = now ()
                let opens = kept.Value.Paper.Kept.Opens

                async {
                    let! answer = names.Ask { Opens = opens; Text = text; Offset = caret }

                    arrived.Enqueue(fun () ->
                        match answer with
                        | Overtaken -> ()
                        | Unavailable reason ->
                            lacking := true
                            become (Studio.says reason)
                        | Offered given ->
                            let { Moment.Text = text; Caret = caret } = now ()
                            if !lacking then become (Studio.says "")
                            lacking := false
                            kept.Value <- { kept.Value with Found = Some { Start = start; Names = given } }

                            match caret - Completion.typed text caret = start, kept.Value.Menu with
                            | true, Some { Sure = true }
                            | false, _ -> ()
                            | true, _ -> suggest wished)
                }
                |> Async.Start

        let take menu =
            let row = menu.Rows[menu.Chosen]

            match menu.Offering with
            | Songs ->
                offer None

                offered
                |> List.tryFind (fun (title, _) -> title = row.Shown)
                |> Option.iter (fun (title, score) -> freely (fun () -> put (score |> Paper.unfiled title)))
            | Files ->
                offer None

                match row.Written with
                | "" -> typing "Open the song in" (Path.Combine(folder, "")) load
                | path -> load path
            | Answers ->
                offer None
                become (Studio.says "")
                !choices |> List.tryItem menu.Chosen |> Option.iter (fun (_, act) -> act ())
            | Steps ->
                let next = row |> Menu.taken (now ())
                let start = next.Caret - String.length row.Written
                write next.Text next.Caret

                match row.Holes with
                | [] -> suggest false
                | hole :: _ ->
                    let from = start + hole.At
                    let until = from + String.length hole.Text
                    script.CaretIndex <- until
                    kept.Value <- { kept.Value with Moment = now (); Example = Some(from, until) }

        let follow () =
            arrived.ToArray() |> Array.iter (fun _ ->
                match arrived.TryDequeue() with
                | true, act -> act ()
                | false, _ -> ())

            let before = kept.Value.Moment
            let after = now ()
            if before.Text <> after.Text then become (Studio.touched (clock ()))

            match Menu.change before after, kept.Value.Example with
            | Same, _ -> ()
            | Wrote letter, Some(from, until) when before.Caret = until ->
                write (after.Text.Remove(from, until - from)) (from + 1)

                match Names.opens letter with
                | true -> suggest false
                | false -> ()
            | change, _ ->
                kept.Value <- { kept.Value with Moment = after; Example = None; Menu = None; Resting = Some(clock ()) }

                match Completion.typed after.Text after.Caret with
                | 0 -> kept.Value <- { kept.Value with Found = None }
                | _ -> ()

                match change with
                | Wrote _ -> suggest false
                | Erased
                | Moved
                | Same -> ()

            match kept.Value.Resting with
            | Some since when clock () - since >= 0.25 -> suggest false
            | Some _
            | None -> ()

        let bound name gesture act =
            Command(
                Id = $"fandango.{name}",
                LabelMarkup = name,
                Gesture = Nullable gesture,
                Presentation = CommandPresentation.None,
                Execute = (fun _ -> act ())
            )
            |> script.AddCommand
            |> ignore

        let inMenu name key fits act =
            Command(
                Id = $"fandango.menu.{name}",
                LabelMarkup = name,
                Gesture = Nullable(KeyGesture(key = key)),
                Presentation = CommandPresentation.None,
                CanExecute = (fun _ -> kept.Value.Menu |> Option.exists fits),
                ConsumesGestureWhenUnavailable = false,
                Execute = (fun _ -> kept.Value.Menu |> Option.iter act)
            )
            |> script.AddCommand
            |> ignore

        bound "songs" (KeyGesture(key = TerminalKey.F2)) offerSongs
        bound "play" (KeyGesture(key = TerminalKey.F5)) play
        bound "stop" (KeyGesture(key = TerminalKey.F6)) stop
        bound "complete" (KeyGesture(key = TerminalKey.F4)) (fun () -> suggest true)
        bound "completeBySpace" (KeyGesture(key = TerminalKey.Space, modifiers = TerminalModifiers.Ctrl)) (fun () -> suggest true)
        bound "completeByCharacter" (KeyGesture(ch = ' ', modifiers = TerminalModifiers.Ctrl)) (fun () -> suggest true)
        bound "open" (KeyGesture(ch = TerminalChar.CtrlO, modifiers = TerminalModifiers.Ctrl)) fetch
        bound "save" (KeyGesture(ch = TerminalChar.CtrlS, modifiers = TerminalModifiers.Ctrl)) (fun () -> save false ignore)
        bound "saveElsewhere" (KeyGesture(key = TerminalKey.F7)) (fun () -> save true ignore)
        bound "new" (KeyGesture(ch = TerminalChar.CtrlN, modifiers = TerminalModifiers.Ctrl)) (fun () -> freely (fun () -> put Paper.blank))
        bound "leave" (KeyGesture(ch = TerminalChar.CtrlQ, modifiers = TerminalModifiers.Ctrl)) (fun () -> freely (fun () -> finished := true))
        inMenu "up" TerminalKey.Up _.Keyed (fun menu -> menu |> Menu.step -1 |> Some |> offer)
        inMenu "down" TerminalKey.Down _.Keyed (fun menu -> menu |> Menu.step 1 |> Some |> offer)
        inMenu "take" TerminalKey.Enter _.Sure take
        inMenu "takeByTab" TerminalKey.Tab (fun _ -> true) take

        inMenu "close" TerminalKey.Escape (fun _ -> true) (fun menu ->
            offer None

            match menu.Offering with
            | Answers -> become (Studio.says "")
            | Songs
            | Files
            | Steps -> ())

        let top = surface (fun wide _ -> board () |> above wide (not (changed ())))
        top.MinHeight <- 1
        top.MaxHeight <- 1

        let bottom =
            surface (fun wide _ ->
                let from = (wide - String.length powered) / 2

                let said = (board ()).Said

                let credit =
                    match String.length said < from - 1 with
                    | true -> [ stroke from 0 Quiet powered ]
                    | false -> []

                credit
                @ [ stroke
                        1
                        0
                        (match kept.Value.Studio.Refused with
                         | Some _ -> Inked 1
                         | None -> Plain)
                        (cut (wide - 2) said)
                    stroke 1 1 Quiet (cut (wide - 2) keys) ])

        bottom.MinHeight <- 2
        bottom.MaxHeight <- 2
        let middle = HSplitter(script, surface (fun wide high -> board () |> page wide high), Ratio = 0.53)
        middle.HorizontalAlignment <- Align.Stretch
        middle.VerticalAlignment <- Align.Stretch

        let over =
            surface (fun wide high ->
                match kept.Value.Menu with
                | None -> []
                | Some menu ->
                    match menu.Offering, script.TryGetCursorCell() with
                    | Steps, (true, column, line) ->
                        let ghost = menu |> Menu.ghost (now ())

                        stroke column line Quiet (cut (max 0 (wide - column)) ghost)
                        :: listed wide high column line menu
                    | Steps, (false, _, _) -> []
                    | Songs, _
                    | Files, _
                    | Answers, _ -> menu |> listed wide high 1 0)

        over.IsVisible <- false
        async { Studio.rehearsed () } |> Async.Start
        names.Ask { Opens = []; Text = ""; Offset = 0 } |> Async.Ignore |> Async.Start

        let root = ZStack(DockLayout(top, middle, bottom), over)
        root.SetStyle Theme.Terminal

        { Root = root
          Script = script
          Follow =
            fun () ->
                follow ()
                hear ()
                look ()
                over.IsVisible <- kept.Value.Menu.IsSome
          Done = fun () -> !finished
          Leave =
            fun () ->
                deaf ()
                player.Close()
                names.Close() }

    /// <summary>
    /// Runs the text version in this terminal until Ctrl+Q.
    /// </summary>
    /// <returns>The code the program ends with: nought, or one when there is no terminal to draw in.</returns>
    /// <remarks>Where the output or the input is not a terminal, nothing is drawn and no escape is written.</remarks>
    /// <example><code>TextDesk.run ()</code></example>
    let run () =
        match Console.IsOutputRedirected || Console.IsInputRedirected with
        | true ->
            Console.Error.WriteLine "The text version needs a terminal."
            1
        | false ->
            let face = Loudspeakers.ofThisSystem |> desk (Names.fromCompiler ()) (Memory.ofThisPerson ()) (Shelf.onDisk ()) "." Player.inChildSession Panels.ticking Machine.weighed
            let options = TerminalRunOptions(UpdateWaitDuration = TimeSpan.FromMilliseconds 16.0, ExitGesture = Nullable unused)

            try
                Terminal.Instance.Run(
                    face.Root,
                    (fun _ ->
                        face.Follow()

                        match face.Done() with
                        | true -> TerminalLoopResult.Stop
                        | false -> TerminalLoopResult.Continue),
                    options
                )
                |> ignore
            finally
                face.Leave()

            0
