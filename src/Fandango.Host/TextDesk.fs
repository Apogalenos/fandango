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

    let private keys = "F5 play  F6 stop  F2 songs  F3 edit  F8 notation  Ctrl+O open  Ctrl+S save  Tab accept  Ctrl+Q leave"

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
        match Notation.columns text <= max 1 wide with
        | true -> text
        | false ->
            let long = [ String.length text - 1 .. -1 .. 0 ] |> List.tryFind (fun long -> Notation.columns (text.Substring(0, long)) < wide) |> Option.defaultValue 0
            text.Substring(0, long) + "…"

    /// <summary>
    /// A text with room after it.
    /// </summary>
    /// <param name="wide">The columns it is to take.</param>
    /// <param name="text">The text.</param>
    /// <returns>The text. One that takes more stays as it is.</returns>
    let private filled wide text =
        text + String(' ', max 0 (wide - Notation.columns text))

    /// <summary>
    /// A text with room on both sides of it.
    /// </summary>
    /// <param name="wide">The columns it is to take.</param>
    /// <param name="text">The text.</param>
    /// <returns>The text, in the middle.</returns>
    let private middled wide text =
        String(' ', max 0 ((wide - Notation.columns text) / 2)) + text |> filled wide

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
    /// <param name="played">What the part plays.</param>
    /// <returns>The strokes, in the order they are drawn.</returns>
    let private lane columns lines gap head index played =
        let { Lane.Name = name; Blocks = blocks; Entered = entered } = played
        let top = 1 + index * (lines + gap)
        let colour = colours[index % List.length colours]
        let upright at paint text = [ for line in top .. top + lines - 1 -> stroke (names + at) line paint text ]

        let known = name.Substring(0, int (round (entered * float name.Length)))

        let sounding =
            match lines > 1, Board.sounded played with
            | false, _
            | _, "" -> []
            | true, notes -> [ stroke 1 (top + (lines - 1) / 2 + 1) (Inked colour) (cut (names - 2) notes) ]

        sounding @ stroke 1 (top + (lines - 1) / 2) Plain (cut (names - 2) known) :: upright (columns / 2) Quiet "┊"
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
        let long = rows |> List.map (fun (row, _) -> Notation.columns row.Shown) |> List.max |> min 40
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
                    stroke (left + 1) (top + index + 1) paint (" " + filled long (cut long row.Shown) + " ")
                    stroke (left + long + 3) (top + index + 1) Plain "│" ])
              |> List.concat
          stroke left (top + List.length rows + 1) Plain (line ("└", "┘")) ]

    let faderWide = 46

    /// <summary>
    /// What a fader shows inside its window: its volume, the track with the thumb on it, and the marks.
    /// </summary>
    /// <param name="wide">The columns.</param>
    /// <param name="colour">The colour of its part.</param>
    /// <param name="said">What is said beside the volume.</param>
    /// <param name="fader">The fader.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>fader |> TextDesk.fader 46 5 ""</code></example>
    let fader wide colour said fader =
        let column value = (fader |> Fader.along value) * float (wide - 1) |> round |> int
        let thumb = column fader.Stands
        let volume = Fader.shown fader

        [ stroke 0 0 Quiet said
          stroke (wide - String.length volume) 0 Strong volume
          stroke 0 1 (Inked colour) (String('━', thumb))
          stroke (thumb + 1) 1 Quiet (String('─', wide - thumb - 1))
          stroke thumb 1 (Inked colour) "●" ]
        @ (fader.Gauge.Marks
           |> List.map (fun mark ->
               let words = fader |> Fader.marked mark

               stroke (column mark - String.length words / 2 |> max 0 |> min (wide - String.length words)) 2 Quiet words))

    let keyboardWide = 43

    /// <summary>
    /// The pads under the keys, which are others in a cell of a tracker page than in a text.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>What each does, its column, and what stands on it.</returns>
    let private pads key =
        match key.Stave with
        | InText -> [ Lower, 0, "‹"; Higher, 2, "›"; Accent, 6, "accent"; Rest, 17, "rest"; Shorter, 26, "−"; Longer, 41, "+" ]
        | InCell _ -> [ Lower, 0, "‹"; Higher, 2, "›"; Clear, 7, "×"; Rest, 14, "off" ]

    /// <summary>
    /// The pads of the second line under the keys, which only a note of a text has.
    /// </summary>
    /// <param name="key">The keyboard.</param>
    /// <returns>What each does, its column, and what stands on it.</returns>
    let private choices key =
        [ Chord, 0, "chord"; Single, 9, "this one only" ] |> List.filter (fun (touch, _, _) -> key |> Key.takes touch)

    let private whole = "▤ whole row"

    let private text = "▤ whole text"

    /// <summary>
    /// Two octaves of keys, on the lines one to three.
    /// </summary>
    /// <param name="notation">The names by which notes are shown.</param>
    /// <param name="colour">The colour of its part.</param>
    /// <param name="ringing">The keys its part has just struck.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>The strokes.</returns>
    /// <remarks>The key that is down stands in brackets, so that nothing is told by colour alone.</remarks>
    let private octaves notation colour ringing key =
        let sight = Key.sight key
        let down number = key.Stands |> Option.exists (fun down -> down.Number = number) || key.Fellows |> List.exists (fun down -> down.Number = number)
        let beneath = Key.beneath key

        let paint usual number =
            match down number, List.contains number ringing || List.contains number beneath with
            | true, _ -> Inked colour
            | false, true -> Struck colour
            | false, false -> usual

        [ for wall in [ 0; 9; 21; 30; 42 ] do
              for row in 1..2 do
                  stroke wall row Quiet "┃"

          for wall in 0..14 do
              stroke (3 * wall) 3 Quiet "┃"

          for number, black, middle in sight do
              let at = int (3.0 * middle)

              match black, down number with
              | true, true ->
                  stroke (at - 1) 1 (paint Plain number) "▐█▌"
                  stroke (at - 1) 2 (paint Plain number) "[●]"
              | true, false ->
                  stroke (at - 1) 1 (paint Plain number) "▐█▌"
                  stroke (at - 1) 2 (paint Plain number) "▐█▌"
              | false, chosen ->
                  let letter = number |> Notation.key notation

                  let words =
                      match number % 12, number |> Notation.pitch notation with
                      | 0, whole when Notation.columns whole <= 2 -> whole
                      | _, _ when Notation.columns letter > 2 -> letter.Substring(0, 2)
                      | _, _ -> letter

                  match chosen with
                  | true ->
                      stroke (at - 1) 3 (paint Plain number) ("[" + filled 2 words)
                      stroke (at + 2) 3 (paint Plain number) "]"
                  | false -> stroke at 3 (paint Plain number) words ]

    /// <summary>
    /// What a keyboard shows inside its window: the note, two octaves of keys, and what else can be touched.
    /// </summary>
    /// <param name="notation">The names by which notes are shown.</param>
    /// <param name="colour">The colour of its part.</param>
    /// <param name="ringing">The keys its part has just struck.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>key |> TextDesk.keyboard Notation.English 5 []</code></example>
    let keyboard notation colour ringing key =
        let name = key |> Key.shown |> Notation.told notation

        let button chosen =
            match chosen with
            | true -> "● "
            | false -> "○ "

        [ stroke 0 0 Quiet (Key.told key)
          stroke (keyboardWide - Notation.columns name) 0 Strong name
          yield! octaves notation colour ringing key

          for touch, column, words in pads key do
              match touch with
              | Accent -> stroke column 4 Plain (button (key.Stands |> Option.exists _.Accented) + words)
              | Rest -> stroke column 4 Plain (button (key.Stands.IsNone && (key.Silence = "." || key.Silence = "off")) + words)
              | Clear -> stroke column 4 (Inked colour) words
              | Press _
              | Chord
              | Single
              | Lower
              | Higher
              | Shorter
              | Longer -> stroke column 4 Plain words

          for touch, column, words in choices key do
              stroke column 5 Plain (button (touch = Chord && key.Together || touch = Single && key.Alone) + words)

          match key |> Key.takes Longer with
          | true ->
              stroke (keyboardWide - String.length text) 5 (Inked colour) text
              stroke 30 4 Quiet ("hold " + (key.Stands |> Option.map (_.Held >> string) |> Option.defaultValue "0"))
          | false -> stroke (keyboardWide - String.length whole) 4 (Inked colour) whole ]

    /// <summary>
    /// Whether a character of the window of a keyboard opens the whole row of a tracker page, or the whole text.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <param name="row">The row.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>True there.</returns>
    /// <example><code>key |> TextDesk.edged 36 4</code></example>
    let edged column row key =
        match key |> Key.takes Clear with
        | true -> row = 4 && column >= keyboardWide - String.length whole
        | false -> row = 5 && column >= keyboardWide - String.length text

    /// <summary>
    /// What stands at a character of the window of a keyboard.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <param name="row">The row.</param>
    /// <param name="key">The keyboard.</param>
    /// <returns>What is touched there, or nothing.</returns>
    /// <example><code>key |> TextDesk.fingered 4 3</code></example>
    let fingered column row key =
        let white = key |> Key.under ((float column - 0.5) / 3.0 |> max 0.1) 0.9 |> Option.map Press

        match row with
        | 1
        | 2 ->
            Key.sight key
            |> List.tryPick (fun (number, black, middle) ->
                match black && abs (column - int (3.0 * middle)) <= 1 with
                | true -> Some(Press number)
                | false -> None)
            |> Option.orElse white
        | 3 -> white
        | 4 ->
            pads key
            |> List.tryPick (fun (touch, from, words) ->
                match touch, column - from with
                | (Accent | Rest), off when off >= 0 && off < String.length words + 2 -> Some touch
                | (Lower | Higher | Shorter | Longer | Clear), 0 -> Some touch
                | _, _ -> None)
        | 5 ->
            choices key
            |> List.tryPick (fun (touch, from, words) ->
                match column - from with
                | off when off >= 0 && off < String.length words + 2 -> Some touch
                | _ -> None)
        | _ -> None

    /// <summary>
    /// The shape of an effect, in four characters.
    /// </summary>
    /// <param name="words">The effect.</param>
    /// <returns>The shape.</returns>
    let private curve words =
        match (string words).Split(' ')[0] with
        | "arp" -> "▂▄▆█"
        | "vib" -> "╭╮╰╯"
        | "por" -> "▁▁▇▇"
        | _ -> " ── "

    /// <summary>
    /// What an open tracker page shows inside its window, with what each thing does when it is touched. The open row stands in the middle, one card for each channel, and under the rows is the editor of the open column.
    /// </summary>
    /// <param name="notation">The names by which notes are shown.</param>
    /// <param name="wide">The columns.</param>
    /// <param name="high">The lines.</param>
    /// <param name="lanes">The colour of each channel, and whether a note of it sounds.</param>
    /// <param name="ringing">The keys that the part of the open channel has just struck.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The strokes. What comes later lies over what comes before.</returns>
    let private laid notation wide high lanes ringing roll =
        let count = Roll.channels roll
        let shown = (wide - 4) / 9 |> max 1 |> min count
        let room = (wide - 4) / shown |> min 13
        let first = roll.Channel - (shown - 1) / 2 |> min (count - shown) |> max 0
        let strip = high - 5
        let middle = 2 + (strip - 7) / 2
        let across channel = 4 + room * (channel - first)
        let still words = None, words
        let doing poke words = Some(Does poke), words
        let own = roll |> Roll.word roll.Row roll.Channel roll.Column
        let colour = lanes |> List.item roll.Channel |> fst

        let centred words =
            words |> cut (room - 1) |> middled (room - 1)

        let flowing row channel =
            let sign = roll |> Roll.word row channel Slot.Pitch
            let colour = lanes |> List.item channel |> fst
            let loud = roll |> Roll.loudness row channel

            match sign, Key.numbered sign, roll |> Roll.rings row channel with
            | _, Some _, _ ->
                let name = sign |> Roll.plain |> Notation.told notation
                let wide = 4 + (room - 6) * loud / Roll.full |> max 4
                let padded = name |> middled wide

                match loud > Roll.full / 3 with
                | true -> Struck colour, padded
                | false -> Ringing colour, padded
            | "hit", _, _ ->
                match loud * 3 / (Roll.full + 1) with
                | 0 -> Inked colour, "·"
                | 1 -> Inked colour, "•"
                | _ -> Inked colour, "●"
            | ("off" | "cut"), _, _ -> Inked colour, "━━━"
            | _, None, true -> Faint colour, "┃"
            | _, None, false -> Quiet, " "

        let carded channel =
            let colour, lit = lanes |> List.item channel
            let word column = roll |> Roll.word roll.Row channel column
            let left = across channel
            let sign = word Slot.Pitch

            let field column down words paint =
                let paint =
                    match channel = roll.Channel && roll.Column = column with
                    | true -> Struck colour
                    | false -> paint

                doing (Poke.Go(roll.Row, channel, column)) (stroke left (middle + down) paint (centred words))

            let inked own =
                match own with
                | true -> Inked colour
                | false -> Quiet

            let name =
                match sign, Key.numbered sign, lit with
                | "hit", _, _ -> "●"
                | _, Some _, true -> "♪" + (sign |> Roll.plain |> Notation.told notation)
                | _, Some _, false -> sign |> Roll.plain |> Notation.told notation
                | ("off" | "cut"), _, _ -> "━━━"
                | _, None, _ -> "·"

            let full = (room - 3) * (roll |> Roll.loudness roll.Row channel) / Roll.full
            let sounding = sign = "hit" || Option.isSome (Key.numbered sign)

            [ field Slot.Pitch 0 name (inked true)
              field Slot.Voice 1 (roll |> Roll.voice roll.Row channel |> Option.defaultValue "–") (inked (not (Roll.blank (word Slot.Voice))))
              field Slot.Volume 2 (String('━', full) + String('─', room - 3 - full)) (inked sounding)
              field Slot.Effect 3 (curve (word Slot.Effect)) (inked (not (Roll.blank (word Slot.Effect)))) ]
            @ match Roll.blank sign, roll |> Roll.back channel with
              | false, _ -> [ doing (Poke.Remove channel) (stroke (left + room - 2) middle (inked true) "×") ]
              | true, true -> [ doing (Poke.Bring channel) (stroke (left + room - 2) middle Strong "↶") ]
              | true, false -> []

        let line row =
            match row <= roll.Row with
            | true -> middle + row - roll.Row
            | false -> middle + 3 + row - roll.Row

        let lanesShown = [ first .. first + shown - 1 ]

        let rows =
            [ 0 .. Roll.rows roll - 1 ]
            |> List.filter (fun row -> row <> roll.Row && line row >= 2 && line row < strip - 1)
            |> List.collect (fun row ->
                doing (Poke.Go(row, roll.Channel, roll.Column)) (stroke 0 (line row) Quiet ((string (row + 1)).PadLeft 3))
                :: [ for channel in lanesShown do
                         let paint, words = flowing row channel
                         doing (Poke.Go(row, channel, roll.Column)) (stroke (across channel) (line row) Plain (String(' ', room - 1)))
                         doing (Poke.Go(row, channel, roll.Column)) (stroke (across channel + (room - 1 - words.Length) / 2) (line row) paint words) ])

        let tile chosen paint =
            match chosen with
            | true -> Struck colour
            | false -> paint

        let editor =
            match roll.Column with
            | Slot.Pitch ->
                [ for mark in Roll.key roll |> octaves notation colour ringing -> still { mark with Down = strip + mark.Down - 1 } ]
                @ [ doing (Poke.Octave -1) (stroke 0 (strip + 4) Plain " ‹ ")
                    doing (Poke.Octave 1) (stroke 4 (strip + 4) Plain " › ")
                    doing Poke.Hit (stroke 12 (strip + 4) (tile (own = "hit") Plain) " ● hit ")
                    doing Poke.Off (stroke 22 (strip + 4) (tile (own = "off") Plain) " ━ off ") ]
            | Slot.Voice ->
                let each = max 1 (wide / 8)

                roll.Voices
                |> List.truncate (5 * each)
                |> List.mapi (fun index name -> doing (Poke.Voice name) (stroke (8 * (index % each)) (strip + index / each) (tile (own = name) Plain) $" {cut 5 name} "))
            | Slot.Volume ->
                let level = roll |> Roll.loudness roll.Row roll.Channel

                [ for bar in 0 .. Roll.full / 2 do
                      for step in 0..3 do
                          let filled = bar + 2 - 8 * (3 - step) |> max 0 |> min 8

                          let paint =
                              match Roll.struck roll && 2 * bar <= level with
                              | true -> Inked colour
                              | false -> Quiet

                          doing (Poke.Volume(2 * bar)) (stroke (4 + bar) (strip + step) paint (" ▁▂▃▄▅▆▇█".Substring(filled, 1))) ]
            | Slot.Effect ->
                Roll.effects roll
                |> List.mapi (fun index words ->
                    let paint =
                        match roll |> Roll.bears words with
                        | true -> Plain
                        | false -> Quiet

                    let name =
                        match Roll.blank words with
                        | true -> "none"
                        | false -> words

                    doing (Poke.Effect words) (stroke (wide / 2 * (index % 2)) (strip + index / 2) (tile (own = words) paint) $" {curve words} {name} "))

        [ still (stroke 0 0 Strong (roll |> Roll.shown |> Notation.told notation))
          Some Undoes, stroke (wide - 4) 0 Plain " ↶ "
          still (stroke 0 middle Strong ((string (roll.Row + 1)).PadLeft 3))
          for channel in lanesShown do
              still (stroke (across channel) 1 (Inked(lanes |> List.item channel |> fst)) (centred (roll.Parts |> List.item channel))) ]
        @ rows
        @ List.collect carded lanesShown
        @ editor

    /// <summary>
    /// What an open tracker page shows inside its window.
    /// </summary>
    /// <param name="notation">The names by which notes are shown.</param>
    /// <param name="wide">The columns.</param>
    /// <param name="high">The lines.</param>
    /// <param name="lanes">The colour of each channel, and whether a note of it sounds.</param>
    /// <param name="ringing">The keys that the part of the open channel has just struck.</param>
    /// <param name="roll">The page.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>roll |> TextDesk.rolled Notation.English 60 24 [ 6, false ] []</code></example>
    let rolled notation wide high lanes ringing roll =
        laid notation wide high lanes ringing roll |> List.map snd

    /// <summary>
    /// What stands at a character of the window of an open tracker page.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <param name="row">The line.</param>
    /// <param name="wide">The columns there are.</param>
    /// <param name="high">The lines there are.</param>
    /// <param name="roll">The page.</param>
    /// <returns>What is touched there, or nothing.</returns>
    /// <example><code>roll |> TextDesk.reached 12 8 60 24</code></example>
    let reached column row wide high roll =
        let lanes = List.replicate (Roll.channels roll) (0, false)

        laid Notation.English wide high lanes [] roll
        |> List.rev
        |> List.tryPick (fun (reach, mark) ->
            match mark.Down = row && column >= mark.Across && column < mark.Across + String.length mark.Text with
            | true -> reach
            | false -> None)
        |> Option.orElseWith (fun () ->
            match roll.Column, row - (high - 5) with
            | Slot.Pitch, line when line >= 0 && line < 3 ->
                match Roll.key roll |> fingered column (line + 1) with
                | Some(Press number) -> Some(Does(Poke.Press number))
                | Some _
                | None -> None
            | _, _ -> None)

    /// <summary>
    /// What the steps of a text show inside their window, with what each thing does when it is touched.
    /// </summary>
    /// <param name="notation">The names by which notes are shown.</param>
    /// <param name="wide">The columns.</param>
    /// <param name="high">The lines.</param>
    /// <param name="colour">The colour of its part.</param>
    /// <param name="ringing">The keys its part has just struck.</param>
    /// <param name="grid">The steps.</param>
    /// <returns>The strokes. What comes later lies over what comes before.</returns>
    let private stepped notation wide high colour ringing grid =
        let steps = Grid.steps grid
        let bars = Grid.bars grid
        let count = List.length steps
        let still words = None, words
        let doing dab words = Some(Dabs dab), words

        let margin =
            match grid.Sort with
            | Notes -> 4
            | Hits
            | Strengths
            | Pedal -> 0

        let each = (wide - margin) / count |> max 1 |> min 4
        let line = (wide - margin) / each
        let across step = margin + each * (step % line)

        let bottom =
            match Grid.shared grid with
            | true -> high - 3
            | false -> high - 2

        let body = bottom - 3

        let lit step usual =
            match step = grid.Step with
            | true -> Struck colour
            | false -> usual

        let shown =
            match grid.Sort with
            | Hits
            | Pedal ->
                [ for index, step in List.indexed steps do
                      let sign, paint =
                          match grid.Sort, grid |> Grid.value step with
                          | _, 0 -> "·", Quiet
                          | Pedal, 1 -> "┃" + String('━', each - 1), Inked colour
                          | Pedal, _ -> String('━', each), Inked colour
                          | (Hits | Strengths | Notes), 1 -> "■", Inked colour
                          | (Hits | Strengths | Notes), some -> string some, Inked colour

                      doing (Paint(index, grid |> Grid.touched index)) (stroke (across index) (2 + 2 * (index / line)) (lit index paint) (sign.PadRight each)) ]
            | Strengths ->
                [ for index, step in List.indexed steps do
                      let value = grid |> Grid.value step
                      let eighths = 8 * body * value / 100

                      for row in 0 .. body - 1 do
                          let sign = " ▁▂▃▄▅▆▇█"[eighths - 8 * row |> max 0 |> min 8] |> string
                          doing (Paint(index, 100 * (row + 1) / body)) (stroke (across index) (1 + body - row) (Inked colour) ((String.replicate (max 1 (each - 1)) sign).PadRight each))

                      match index = grid.Step with
                      | true -> still (stroke (across index) (1 + body) (Struck colour) ("▲".PadRight(max 1 (each - 1))))
                      | false -> () ]
            | Notes ->
                let rows = min body (24)
                let base' = 12 * (grid.Lowest + 1)
                let lowest = base' + (grid.Pitch - base' - rows / 2 |> max 0 |> min (24 - rows))

                [ for row in 0 .. rows - 1 do
                      let number = lowest + row
                      let down = 1 + rows - row
                      let black = List.contains (number % 12) [ 1; 3; 6; 8; 10 ]

                      let name =
                          match number % 12, black with
                          | 0, _ -> number |> Notation.pitch notation |> cut 3
                          | _, true -> "▐█"
                          | _, false -> ""

                      let paint =
                          match List.contains number ringing with
                          | true -> Struck colour
                          | false -> Quiet

                      still (stroke 0 down paint (filled 3 name + "│"))

                      for index in 0 .. count - 1 do
                          let sign =
                              match black, 4 * index / count % 2 with
                              | true, _ -> "┈"
                              | false, 0 -> "·"
                              | false, _ -> " "

                          let paint =
                              match index = grid.Step && number = grid.Pitch with
                              | true -> Struck colour
                              | false -> Quiet

                          doing (Dab.Key(index, number)) (stroke (across index) down paint (sign.PadRight each)) ]
                @ [ for index, step in List.indexed steps do
                        for key in Key.downs step.Word do
                            match key.Number - lowest with
                            | row when row >= 0 && row < rows ->
                                let long = each * (key.Held + 1) |> min (wide - across index)
                                let words = "■" + String('━', long - 1)
                                doing (Dab.Key(index, key.Number)) (stroke (across index) (1 + rows - row) (lit index (Inked colour)) (words.Substring(0, max 1 (long - 1)).PadRight long))
                            | row when row < 0 -> still (stroke (across index) (1 + rows) (Inked colour) "▾")
                            | _ -> still (stroke (across index) 2 (Inked colour) "▴") ]

        let room = wide / List.length bars |> max 2 |> min 5

        let strip =
            match bars with
            | [ _ ] -> []
            | several ->
                [ for index in 0 .. min (wide / room) (List.length several) - 1 do
                      let paint =
                          match index = grid.Bar with
                          | true -> Struck colour
                          | false -> Plain

                      doing (Dab.Bar index) (stroke (room * index) bottom paint ((string (index + 1)).PadLeft(room - 1))) ]

        let pad dab column row words =
            let paint =
                match dab with
                | Dab.Brush count when count = grid.Brush -> Struck colour
                | Dab.Alone only when only = grid.Alone -> Struck colour
                | dab when grid |> Grid.takes dab -> Plain
                | _ -> Quiet

            doing dab (stroke column row paint words)

        let own =
            match grid.Sort with
            | Hits -> [ for count in 1 .. Grid.rolls -> pad (Dab.Brush count) (20 + 4 * (count - 1)) (bottom + 1) $" {count} " ]
            | Notes -> [ pad (Dab.Octave -1) 20 (bottom + 1) " ‹ "; pad (Dab.Octave 1) 24 (bottom + 1) " › " ]
            | Strengths
            | Pedal -> []

        let choice =
            match Grid.shared grid with
            | true -> [ pad (Dab.Alone false) 0 (bottom + 2) " all that repeat "; pad (Dab.Alone true) 18 (bottom + 2) " this one only " ]
            | false -> []

        let told = grid |> Grid.told |> Notation.told notation

        [ still (stroke 0 0 Quiet $"{Grid.shown grid} · step {grid.Step + 1} of {count}")
          still (stroke (wide - 5 - Notation.columns told) 0 Strong told)
          Some Returns, stroke (wide - 4) 0 Plain " ↶ " ]
        @ shown
        @ strip
        @ [ pad Finer 0 (bottom + 1) " finer "; pad Coarser 8 (bottom + 1) " coarser " ]
        @ own
        @ choice

    /// <summary>
    /// What the steps of a text show inside their window.
    /// </summary>
    /// <param name="notation">The names by which notes are shown.</param>
    /// <param name="wide">The columns.</param>
    /// <param name="high">The lines.</param>
    /// <param name="colour">The colour of its part.</param>
    /// <param name="ringing">The keys its part has just struck.</param>
    /// <param name="grid">The steps.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>grid |> TextDesk.gridded Notation.English 48 12 5 []</code></example>
    let gridded notation wide high colour ringing grid =
        grid |> stepped notation wide high colour ringing |> List.map snd

    /// <summary>
    /// What stands at a character of the window of the steps of a text.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <param name="row">The line.</param>
    /// <param name="wide">The columns there are.</param>
    /// <param name="high">The lines there are.</param>
    /// <param name="grid">The steps.</param>
    /// <returns>What is touched there, or nothing.</returns>
    /// <example><code>grid |> TextDesk.grasping 4 2 48 12</code></example>
    let grasping column row wide high grid =
        grid
        |> stepped Notation.English wide high 0 []
        |> List.rev
        |> List.tryPick (fun (reach, mark) ->
            match mark.Down = row && column >= mark.Across && column < mark.Across + String.length mark.Text with
            | true -> reach
            | false -> None)

    /// <summary>
    /// How large the window of the steps of a text is.
    /// </summary>
    /// <param name="wide">The columns of the page.</param>
    /// <param name="high">Its lines.</param>
    /// <param name="grid">The steps.</param>
    /// <returns>The columns and the lines inside the window.</returns>
    /// <example><code>grid |> TextDesk.spread 120 40</code></example>
    let spread wide high grid =
        let count = grid |> Grid.steps |> List.length
        let columns = 4 + 3 * count |> max 48 |> min 68 |> min (wide - 4)

        let body =
            match grid.Sort with
            | Hits
            | Pedal -> 2 * ((3 * count + columns - 1) / columns) |> max 2
            | Strengths -> 6
            | Notes -> 14

        columns, body + 6 |> min (high - 4)

    let private curveWide = 54

    let private curveHigh = 11

    /// <summary>
    /// What a curve shows inside its window: the line in dots, and its points, of which the held one is lit.
    /// </summary>
    /// <param name="colour">The colour of its part.</param>
    /// <param name="curve">The curve.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>curve |> TextDesk.curved 5</code></example>
    let curved colour curve =
        let dots (across, up) = 1.0 + across * float (2 * curveWide - 3), 5.0 + (1.0 - up) * float (4 * curveHigh - 6)
        let shown = Curve.shown curve

        let points =
            Curve.points curve
            |> List.mapi (fun index point ->
                let across, down = dots point

                let paint =
                    match index = curve.Held with
                    | true -> Struck colour
                    | false -> Inked colour

                stroke (int across / 2) (int down / 4) paint "●")

        let line =
            Curve.line curve
            |> List.map dots
            |> List.pairwise
            |> List.map (fun (from, until) -> Figure.Line(from, until, 1.0, Parted 0, 1.0))
            |> Dome.dotted
            |> List.filter (fun (column, row, _, _) -> not (points |> List.exists (fun point -> point.Across = column && point.Down = row)))
            |> List.map (fun (column, row, dots, _) -> stroke column row (Inked colour) dots)

        let foot =
            match curve.Bend with
            | Loudness -> [ stroke 0 (curveHigh + 1) Quiet "attack, decay, sustain, release" ]
            | Passing _ -> [ for hertz, words in [ 20.0, "20"; 100.0, "100"; 1000.0, "1k"; 10000.0, "10k" ] -> stroke (int (fst (dots (log (hertz / 20.0) / log 1000.0, 0.0))) / 2) (curveHigh + 1) Quiet words ]
            | Movement _ -> [ for part in 0..3 -> stroke (part * curveWide / 4) (curveHigh + 1) Quiet $"{curve.Room * float part / 4.0}" ]

        [ stroke (curveWide - String.length shown) 0 Strong shown ] @ line @ points @ foot

    /// <summary>
    /// Where a character of the window of a curve is on its page.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <param name="row">The row.</param>
    /// <returns>How far from the left and from the foot, from nought to one.</returns>
    /// <example><code>TextDesk.along 10 4</code></example>
    let along column row =
        2.0 * float column / float (2 * curveWide - 3), 1.0 - (4.0 * float row - 3.0) / float (4 * curveHigh - 6)

    let private ringWide = 44

    let private ringHigh = 12

    /// <summary>
    /// What an even spread shows inside its window, each with what it does when it is touched.
    /// </summary>
    /// <param name="colour">The colour of its part.</param>
    /// <param name="ring">The ring.</param>
    /// <returns>The strokes with their touches.</returns>
    let private ringing colour ring =
        let struck = Ring.struck ring

        let dots =
            [ for step, hit in List.indexed struck ->
                  let angle = 2.0 * Math.PI * float step / float ring.Count
                  let column, row = 11 + int (round (10.0 * Math.Sin angle)), 6 - int (round (5.0 * Math.Cos angle))

                  match hit with
                  | true -> hit, stroke column row (Struck colour) "●"
                  | false -> hit, stroke column row Quiet "·" ]
            |> List.sortBy fst
            |> List.map (fun (_, mark) -> None, mark)

        let words = Ring.shown ring

        let pads =
            [ for name, row, number, spin in [ "hits", 3, ring.Hits, Spin.Hits; "steps", 5, ring.Count, Spin.Steps; "turn", 7, ring.Turn, Spin.Turn ] do
                  let paint count =
                      match ring |> Ring.takes (spin count) with
                      | true -> Plain
                      | false -> Quiet

                  None, stroke 26 row Quiet name
                  Some(Twist.Spins(spin -1)), stroke 32 row (paint -1) " − "
                  None, stroke (37 - String.length (string number) / 2) row Strong (string number)
                  Some(Twist.Spins(spin 1)), stroke 40 row (paint 1) " + " ]

        dots
        @ [ None, stroke (11 - String.length words / 2) 6 Strong words
            Some Twist.Resets, stroke (ringWide - 4) 0 Plain " ↶ " ]
        @ pads

    /// <summary>
    /// What an even spread shows inside its window: one bar, clockwise from the top.
    /// </summary>
    /// <param name="colour">The colour of its part.</param>
    /// <param name="ring">The ring.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>ring |> TextDesk.ringed 5</code></example>
    let ringed colour ring = ring |> ringing colour |> List.map snd

    /// <summary>
    /// What stands at a character of the window of an even spread.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <param name="row">The row.</param>
    /// <param name="ring">The ring.</param>
    /// <returns>A pad, or the rim and which step of it, or nothing.</returns>
    /// <example><code>ring |> TextDesk.twisting 41 3</code></example>
    let twisting column row ring =
        ring
        |> ringing 0
        |> List.tryPick (fun (twist, mark) ->
            match mark.Down = row && column >= mark.Across && column < mark.Across + String.length mark.Text with
            | true -> twist
            | false -> None)
        |> Option.orElseWith (fun () ->
            match column <= 23 && (column, row) <> (11, 6) with
            | true -> Some(Twist.Rim(Math.Atan2(float (column - 11) / 2.0, float (6 - row)) / (2.0 * Math.PI) * float ring.Count))
            | false -> None)

    /// <summary>
    /// A number on one line: its name, how far along its scale it stands, and what it says.
    /// </summary>
    /// <param name="row">The line.</param>
    /// <param name="lead">How many columns the name has.</param>
    /// <param name="long">How many the scale has.</param>
    /// <param name="paint">How the words are painted.</param>
    /// <param name="colour">The colour of the part.</param>
    /// <param name="name">The name.</param>
    /// <param name="fader">The number.</param>
    /// <returns>The strokes.</returns>
    let private lined row lead long paint colour name fader =
        let reach = int (round (Fader.along fader.Stands fader * float (long - 1)))

        [ stroke 0 row paint (cut (lead - 1) name)
          stroke lead row Quiet (String('─', long))
          stroke lead row (Struck colour) (String('━', reach) + "●")
          stroke (lead + long + 1) row paint (cut 16 (Fader.shown fader)) ]

    let private rackWide = 58

    let private rackLong = 26

    let private rackMost = 12

    /// <summary>
    /// Which numbers of a sound are in sight in its window: a dozen at most, with the held one among them.
    /// </summary>
    /// <param name="rack">The numbers.</param>
    /// <returns>The first, and how many.</returns>
    let private shelf rack =
        let { Rack.Held = own; Dials = dials } = rack
        let first = own / rackMost * rackMost
        first, min rackMost (List.length dials - first)

    /// <summary>
    /// What the numbers of a sound show inside their window: a line for each, with its name, how far along its scale it stands, and what it says.
    /// </summary>
    /// <param name="colour">The colour of the part.</param>
    /// <param name="rack">The numbers.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>rack |> TextDesk.racked 5</code></example>
    let racked colour rack =
        let { Rack.Held = own; Dials = dials } = rack
        let first, count = shelf rack

        (stroke (rackWide - 4) 0 Plain " ↶ ")
        :: match List.length dials > rackMost with
           | true -> [ stroke 1 0 Quiet $"{first + 1} to {first + count} of {List.length dials}" ]
           | false -> []
        @ [ for index in first .. first + count - 1 do
                let name, fader = dials |> List.item index
                let row = index - first + 1

                let sign, paint =
                    match index = own with
                    | true -> "▸", Strong
                    | false -> " ", Plain

                yield! fader |> lined row 15 rackLong paint colour $"{sign} {name}" ]

    /// <summary>
    /// What stands at a character of the window of the numbers of a sound.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <param name="row">The line.</param>
    /// <param name="rack">The numbers.</param>
    /// <returns>A number, or the button that puts all of them back, or nothing.</returns>
    /// <example><code>rack |> TextDesk.dialling 20 1</code></example>
    let dialling column row rack =
        let first, count = shelf rack

        match row with
        | 0 when column >= rackWide - 4 -> Some Turn.Resets
        | row when row >= 1 && row <= count -> Some(Turn.Dial(first + row - 1))
        | _ -> None

    /// <summary>
    /// How far along its scale a number is drawn by a finger at a column of the window.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <returns>From nought to one, or nothing beside the scale.</returns>
    /// <example><code>28 |> TextDesk.drawnTo</code></example>
    let drawnTo column =
        match column >= 14 && column <= 15 + rackLong with
        | true -> Some(float (column - 15) / float (rackLong - 1) |> max 0.0 |> min 1.0)
        | false -> None

    let private keptLead = 26

    let private keptLong = 30

    /// <summary>
    /// The sliders that are kept on show, one on each line under the script.
    /// </summary>
    /// <param name="colour">Tells the colour of a part, by its name.</param>
    /// <param name="faders">The numbers, each with its name.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>[ "bass · volume", fader ] |> TextDesk.stood (fun _ -> 5)</code></example>
    let stood colour faders =
        faders
        |> List.indexed
        |> List.collect (fun (row, (name, fader)) -> fader |> lined row keptLead keptLong Plain (colour fader.Part) (" " + name))

    /// <summary>
    /// How far along its scale a kept slider is drawn by a finger at a column.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <returns>From nought to one, and further past the ends.</returns>
    /// <example><code>30 |> TextDesk.stoodAt</code></example>
    let stoodAt column = float (column - keptLead) / float (keptLong - 1)

    /// <summary>
    /// The bar that a number of groove shapes, on two lines: the beats, and the hits where they fall. A sure hit is a full block, one left to chance a paler one, and a soft one is low.
    /// </summary>
    /// <param name="wide">The columns.</param>
    /// <param name="row">The line of the hits.</param>
    /// <param name="colour">The colour of its part.</param>
    /// <param name="shaped">The bar.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>groove |> TextDesk.barred 48 4 5</code></example>
    let barred wide row colour shaped =
        let column beat = int (float wide * beat / 4.0) |> min (wide - 1)

        [ stroke 0 row Quiet (String('·', wide)) ]
        @ [ for stroked in shaped.Strokes ->
                let sign =
                    match stroked.Ghost, stroked.Likely with
                    | true, _ -> "▂"
                    | false, sure when sure > 0.99 -> "█"
                    | false, sure when sure > 0.5 -> "▓"
                    | false, _ -> "░"

                stroke (column stroked.Beat) row (Inked colour) sign ]
        @ [ for beat in 0..3 -> stroke (column (float beat)) (row + 1) Quiet (string (beat + 1)) ]

    let private suiteWide = 62

    /// <summary>
    /// What blocks show inside their window, each with what it does when it is touched.
    /// </summary>
    /// <param name="suite">The blocks.</param>
    /// <returns>The strokes with their touches.</returns>
    let private planked suite =
        let names = suite.Offers |> List.map fst

        let colour says =
            names |> List.tryFindIndex ((=) says) |> Option.defaultValue 0 |> fun index -> colours[index % List.length colours]

        let bare says = (string says).Replace("<bar>", "")

        let fitted long words =
            let words = string words
            words.Substring(0, min long words.Length).PadRight long

        let blocks =
            match suite.Of with
            | Blocks.Parts ->
                [ for index, brick in List.indexed suite.Things ->
                      let paint =
                          match index = suite.Held with
                          | true -> Struck(colour brick.Says)
                          | false -> Inked(colour brick.Says)

                      Some(Plank.Grabs index), stroke 0 (2 + index) paint (fitted suiteWide $" {brick.Says}") ]
            | Blocks.Sections
            | Blocks.Bars ->
                [ for index, (brick, (from, wide)) in List.zip suite.Things (Suite.spans suite) |> List.indexed do
                      let left = int (round (from * float suiteWide))
                      let long = int (round ((from + wide) * float suiteWide)) - left - 1 |> max 1

                      let paint =
                          match index = suite.Held with
                          | true -> Struck(colour brick.Says)
                          | false -> Inked(colour brick.Says)

                      let bars =
                          match suite.Of, brick.Bars with
                          | Blocks.Sections, Some bars -> string bars
                          | _, _ -> ""

                      Some(Plank.Grabs index), stroke left 2 paint (fitted long (bare brick.Says))
                      Some(Plank.Grabs index), stroke left 3 paint (fitted long bars) ]

        let foot = 1 + (blocks |> List.map (fun (_, mark) -> mark.Down) |> List.max)

        let pad row (across, line) (plank, words) =
            let words = $" {words} "

            let paint =
                match plank with
                | Plank.Shoves shove when not (suite |> Suite.takes shove) -> Quiet
                | Plank.Shoves _
                | Plank.Grabs _
                | Plank.Resets -> Plain

            let across, line =
                match across > 0 && across + words.Length > suiteWide with
                | true -> 0, line + 1
                | false -> across, line

            (Some plank, stroke across (row + line) paint words), (across + words.Length + 1, line)

        let own =
            match suite.Of with
            | Blocks.Parts -> []
            | Blocks.Sections
            | Blocks.Bars -> [ Plank.Shoves(Shove.To(suite.Held - 1)), "‹"; Plank.Shoves(Shove.To(suite.Held + 1)), "›"; Plank.Shoves Shove.Twice, "twice" ]

        let own = own @ [ Plank.Shoves Shove.Away, "− take away" ] |> List.mapFold (pad (foot + 1)) (0, 0) |> fst

        let offers =
            suite.Offers
            |> List.filter (fun (says, _) -> suite.Of <> Blocks.Parts || suite |> Suite.takes (Shove.Add says))
            |> List.map (fun (says, _) -> Plank.Shoves(Shove.Add says), "+ " + bare says)
            |> List.mapFold (pad (foot + 2)) (0, 0)
            |> fst

        let shown = Suite.shown suite

        [ None, stroke 0 0 Quiet (Suite.told suite)
          None, stroke (suiteWide - 5 - shown.Length) 0 Strong shown
          Some Plank.Resets, stroke (suiteWide - 4) 0 Plain " ↶ " ]
        @ blocks
        @ own
        @ offers

    /// <summary>
    /// What blocks show inside their window.
    /// </summary>
    /// <param name="suite">The blocks.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>suite |> TextDesk.suited</code></example>
    let suited suite = suite |> planked |> List.map snd

    /// <summary>
    /// What stands at a character of the window of blocks.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <param name="row">The row.</param>
    /// <param name="suite">The blocks.</param>
    /// <returns>What is touched there, or nothing.</returns>
    /// <example><code>suite |> TextDesk.shoving 4 2</code></example>
    let shoving column row suite =
        suite
        |> planked
        |> List.tryPick (fun (plank, mark) ->
            match mark.Down = row && column >= mark.Across && column < mark.Across + String.length mark.Text with
            | true -> plank
            | false -> None)

    let domeWide = 41

    let private domeHigh = 14

    let private heights = 33

    let private rise = 3.75

    /// <summary>
    /// The room as a terminal shows it, counted in the dots of Braille, of which a character holds two across and four down.
    /// </summary>
    /// <param name="perch">The place.</param>
    /// <returns>The room.</returns>
    let private chamber perch =
        let radius, middle =
            match perch.View with
            | FromBehind -> perch |> Perch.fitting 12.0 20.0 30.0 (30.0, 14.0), 28.0
            | FromAbove -> perch |> Perch.fitting 12.0 20.0 30.0 (24.0, 24.0), 26.0

        radius |> Dome.turned (Perch.tilted perch) (31.0, middle)

    /// <summary>
    /// The character of the window of a dome that a point of the room falls on.
    /// </summary>
    /// <param name="room">The room.</param>
    /// <param name="spot">The point.</param>
    /// <returns>The column and the row.</returns>
    let private celled room spot =
        let across, down = spot |> Dome.point room
        int (floor (across / 2.0)), 1 + int (floor (down / 4.0))

    /// <summary>
    /// What a dome shows inside its window: the place, the room in dots with the names and the loudspeakers in it, and the heights beside it.
    /// </summary>
    /// <param name="colour">The colour of its part.</param>
    /// <param name="said">What is said beside the place.</param>
    /// <param name="board">What is known of the sound.</param>
    /// <param name="perch">The place.</param>
    /// <returns>The strokes.</returns>
    /// <example><code>perch |> TextDesk.dome 5 "" (Studio.opened |> Studio.board 0.0)</code></example>
    let dome colour said board perch =
        let room = chamber perch
        let name = Perch.shown perch
        let sound, shadow = Board.drawn perch.Stands, Board.shadow perch.Stands

        let paint shade =
            match shade with
            | Parted _ -> Inked colour
            | Living -> Inked 6
            | Shade.Inked
            | Quieter
            | Floor
            | Warmer -> Quiet

        let speaker mark =
            match mark.Where with
            | At(right, front, above) ->
                let column, row = celled room (right, front, above)

                match mark |> Board.loudness board |> Option.exists (fun loud -> loud.Share > 0.1) with
                | true -> [ stroke column row (Inked 6) "■" ]
                | false -> [ stroke column row Plain "□" ]
            | Low
            | Unstated -> []

        let called (name, spot) =
            let column, row = Board.drawn spot |> celled room

            match name, perch.View with
            | "left", _ -> [ stroke (column - 5) row Quiet name ]
            | "behindAbove", _
            | ("near" | "far"), FromBehind -> []
            | _, _ -> [ stroke (column + 2) row Quiet name ]

        let ground, over = celled room shadow, celled room sound
        let tall metres = 7 - int (round (Perch.tall metres * rise))
        let thumb = tall perch.Stands.Above
        let first, last = min 7 thumb, max 7 thumb

        let marked =
            (board.Output |> Option.map _.Channels |> Option.defaultValue [] |> List.collect speaker)
            @ (Perch.names |> List.collect called)
            @ [ stroke (fst (celled room (0.0, 0.0, 0.0))) 7 Strong "▲"
                for number, spot, own in Perch.stops perch do
                    match own with
                    | true -> ()
                    | false ->
                        let column, row = Board.drawn spot |> celled room
                        stroke column row (Struck colour) (string number)

                stroke (fst ground) (snd ground) (Inked colour) "○"
                stroke (fst over) (snd over) (Inked colour) "●" ]

        let bare column row =
            marked
            |> List.exists (fun mark -> mark.Down = row && mark.Across <= column && column < mark.Across + String.length mark.Text)
            |> not

        let dots =
            let way = perch |> Perch.route |> Option.bind Route.voyage |> Option.map (Route.drawn room) |> Option.defaultValue []

            Dome.ground room @ Dome.glass room @ way @ [ Figure.Line(Dome.point room shadow, Dome.point room sound, 1.0, Parted 0, 1.0) ]
            |> Dome.dotted
            |> List.filter (fun (column, row, _, _) -> bare column (row + 1))
            |> List.map (fun (column, row, dots, shade) -> stroke column (row + 1) (paint shade) dots)

        let scale =
            [ for row in 1 .. domeHigh - 1 do
                  match row = thumb, row >= first && row <= last with
                  | true, _ -> stroke heights row (Inked colour) "●"
                  | false, true -> stroke heights row (Inked colour) "┃"
                  | false, false -> stroke heights row Quiet "│"

              for metres in [ 5.0; 2.0; 1.0; 0.0; -1.0; -2.0; -5.0 ] do
                  stroke (heights + 2) (tall metres) Quiet $"{abs metres} m" ]

        [ stroke 0 0 Quiet said
          stroke (domeWide - String.length name) 0 Strong name ]
        @ dots
        @ marked
        @ scale

    /// <summary>
    /// How far a hand that takes hold of a sound is from the shadow that it leads.
    /// </summary>
    /// <param name="column">The column it presses.</param>
    /// <param name="row">The row.</param>
    /// <param name="perch">The place.</param>
    /// <returns>The columns and the rows, or nothing when it presses beside the sound, whose shadow then comes to it.</returns>
    /// <example><code>perch |> TextDesk.grasped 14 7</code></example>
    let grasped column row perch =
        let room = chamber perch
        let across, down = Board.shadow perch.Stands |> celled room

        match (column, row) = (Board.drawn perch.Stands |> celled room) || (column, row) = (across, down) with
        | true -> Some(across - column, down - row)
        | false -> None

    /// <summary>
    /// The other place of a way that stands at a character of the window of its dome.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <param name="row">The row.</param>
    /// <param name="perch">The place that is held.</param>
    /// <returns>The number of the other place, or nothing.</returns>
    /// <example><code>perch |> TextDesk.hopped 14 7</code></example>
    let hopped column row perch =
        let room = chamber perch

        Perch.stops perch
        |> List.tryPick (fun (number, spot, own) ->
            match not own && (Board.drawn spot |> celled room) = (column, row) with
            | true -> Some number
            | false -> None)

    /// <summary>
    /// A place led to a character of the window of its dome.
    /// </summary>
    /// <param name="column">The column.</param>
    /// <param name="row">The row.</param>
    /// <param name="perch">The place.</param>
    /// <returns>The place with its shadow there, or as high as the row says when the column is on the heights.</returns>
    /// <example><code>perch |> TextDesk.led 14 3</code></example>
    let led column row perch =
        match column >= heights - 1 with
        | true -> perch |> Perch.slid (float (7 - row) / rise)
        | false -> perch |> Perch.led (Dome.under (chamber perch) (2.0 * float column + 1.0, 4.0 * float (row - 1) + 2.0))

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

        let notation = ref (memory.Reads())
        let gloss = ref (Notation.glossed !notation "")

        let fit text caret =
            gloss := text |> Notation.glossed !notation

            match string script.Text = (!gloss).Display with
            | true -> ()
            | false -> script.Text <- (!gloss).Display

            script.CaretIndex <- caret |> Notation.shownAt !gloss

        let read () =
            let shown = string script.Text

            match shown = (!gloss).Display with
            | true -> (!gloss).English, script.CaretIndex |> Notation.writtenAt !gloss
            | false -> Notation.typed !gloss shown script.CaretIndex

        let text () = read () |> fst
        let caret () = read () |> snd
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
            shown.Value <- Studio.board (clock ()) studio |> Notation.scene !notation

            let known =
                match shown.Value.Opened >= 1.0 with
                | true -> None
                | false -> Some(int (45.0 * shown.Value.Opened))

            let text = text ()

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
            let sounding =
                played @ signs @ wrong
                |> List.map (fun (from, count, paint) ->
                    let first = from |> Notation.shownAt !gloss
                    first, (from + count |> Notation.shownAt !gloss) - first, paint)

            match !coloured = Some(known, sounding) with
            | true -> ()
            | false ->
                coloured := Some(known, sounding)
                script.Highlighter <- painted known sounding

        let board () = shown.Value
        let become change = kept.Value <- { kept.Value with Studio = change kept.Value.Studio }

        let grip = ref None
        let closing = ref ignore
        let keyed = ref false
        let holding = ref false
        let open' () = (!grip).IsSome

        let deaf = speakers (fun output -> arrived.Enqueue(fun () -> become (Studio.through output)))
        let offer menu = kept.Value <- { kept.Value with Menu = menu }
        let now () = { Text = text (); Caret = caret () }
        let feeling = ref ignore

        let player = playerFor (fun report -> arrived.Enqueue(fun () ->
                    let changed = Studio.sounding kept.Value.Studio
                    become (Studio.told (clock ()) report)
                    !feeling report

                    match report with
                    | Report.Began _ -> if not changed then seek ()
                    | Report.Given _
                    | Report.Placed _
                    | Report.Note _
                    | Report.Hit _
                    | Report.At _
                    | Report.Levels _
                    | Report.Voices _
                    | Report.Reached _
                    | Report.Ready _
                    | Report.Failed _
                    | Report.Misread _
                    | Report.Ended
                    | Report.Quiet -> ()))

        weigh (fun voices ->
            player.Carry voices
            arrived.Enqueue(fun () -> become (Studio.carrying (clock ()) voices)))

        let give () =
            become (Studio.sent (text ()))
            player.Play(kept.Value.Paper |> Paper.score (text ()))

        let hear () =
            match Studio.due (clock ()) kept.Value.Studio && not (String.IsNullOrWhiteSpace(text ())) with
            | true -> give ()
            | false -> ()

        let play () =
            match String.IsNullOrWhiteSpace(text ()) with
            | true -> ()
            | false ->
                give ()
                let taught, fresh = kept.Value.Pupil |> Pupil.played (text ())
                kept.Value <- { kept.Value with Pupil = taught }
                memory.Keep fresh

        let stop () =
            player.Stop()
            become (Studio.told (clock ()) Report.Ended)
            !feeling Report.Ended

        let write text caret =
            fit text caret
            kept.Value <- { kept.Value with Moment = now (); Menu = None; Example = None }
            become (Studio.touched (clock ()))

        let shift = State 0

        let ask () =
            match !grip, Studio.sounding kept.Value.Studio with
            | Some held, true ->
                held
                |> Hand.asking (text ())
                |> Option.iter (fun (asked, held) ->
                    grip := Some held
                    player.Reach(kept.Value.Paper |> Paper.score asked))
            | Some _, false
            | None, _ -> ()

        let felt report =
            !grip
            |> Option.iter (fun held ->
                let known, heard = held |> Hand.told report
                grip := Some known
                heard |> Option.iter player.Move

                match report with
                | Report.Began _ -> ask ()
                | _ -> ())

            shift.Value <- shift.Value + 1

        feeling := felt

        let keepFader () =
            let caret = caret ()

            !grip
            |> Option.bind (Hand.kept (text ()))
            |> Option.iter (fun (put, held) ->
                let text = text ()
                grip := Some held
                write (text.Remove(put.Start, put.Gone).Insert(put.Start, put.Put)) (min caret (put.Start + String.length put.Put))

                match Studio.sounding kept.Value.Studio with
                | true -> give ()
                | false -> ())

        let dropFader () =
            grip := None
            keyed := false
            holding := false
            !closing ()
            closing := ignore

        let shutFader () =
            keepFader ()
            dropFader ()

        let move change =
            match !grip with
            | None -> ()
            | Some held ->
                let moved = change held

                match moved = held with
                | true -> ()
                | false ->
                    grip := Some moved
                    moved |> Hand.heard |> Option.iter player.Move
                    shift.Value <- shift.Value + 1

        let lacking = ref false
        let offered = Shelf.offered shelf
        let choices = ref []
        let finished = ref false
        let changed () = kept.Value.Paper |> Paper.changed (text ())

        let pinned = ref []

        let named fader = fader |> Rack.named (text ())

        let hold () =
            match Paper.known kept.Value.Paper with
            | "" -> ()
            | song -> memory.Hold song !pinned

        let pin () =
            keepFader ()

            !grip
            |> Option.bind Hand.numbered
            |> Option.bind named
            |> Option.iter (fun name ->
                pinned :=
                    match List.contains name !pinned with
                    | true -> !pinned |> List.except [ name ]
                    | false -> !pinned @ [ name ]

                hold ())

            shift.Value <- shift.Value + 1

        let known' = ref (("", []), [])

        let standing () =
            let asked = text (), !pinned

            match fst !known' = asked with
            | true -> ()
            | false -> known' := asked, !pinned |> List.choose (fun name -> name |> Rack.sought (text ()) |> Option.map (fun fader -> name, fader))

            snd !known'

        let put next =
            pinned := memory.Kept(Paper.known next)
            let body = next.Kept.Body
            stop ()
            dropFader ()
            write body 0

            kept.Value <-
                { kept.Value with
                    Paper = next
                    Pupil = kept.Value.Pupil |> Pupil.opened body }

            gliding := None
            script.Scroll.SetOffset(0, 0)
            become (Studio.shown (clock ()) { Title = next.Called; Text = body })
            next |> Shelf.ahead offered (text ()) |> player.Prepare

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
            let score = kept.Value.Paper |> Paper.score (text ())

            match shelf.Store path score with
            | Error fault -> become (Studio.says (Shelf.said path fault))
            | Ok() ->
                let paper = Paper.filed path score
                kept.Value <- { kept.Value with Paper = paper }
                hold ()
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

        let offerNotations () =
            Notation.all
            |> List.map (fun system -> { Shown = Notation.title system; Written = ""; Dropped = 0; Past = 0; Holes = [] })
            |> Menu.over Notations
            |> Option.map (Menu.step (Notation.all |> List.findIndex ((=) !notation)))
            |> offer

        let rename chosen =
            let written, at = text (), caret ()
            notation := chosen
            memory.Choose chosen
            coloured := None
            fit written at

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
                            | true, _ when open' () -> ()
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
            | Notations ->
                offer None
                Notation.all |> List.tryItem menu.Chosen |> Option.iter rename
            | Steps ->
                let next = row |> Menu.taken (now ())
                let start = next.Caret - String.length row.Written
                write next.Text next.Caret

                match row.Holes with
                | [] -> suggest false
                | hole :: _ ->
                    let from = start + hole.At
                    let until = from + String.length hole.Text
                    fit (text ()) until
                    kept.Value <- { kept.Value with Moment = now (); Example = Some(from, until) }

        let follow () =
            arrived.ToArray() |> Array.iter (fun _ ->
                match arrived.TryDequeue() with
                | true, act -> act ()
                | false, _ -> ())

            match string script.Text = (!gloss).Display with
            | true -> ()
            | false -> read () ||> fit

            let before = kept.Value.Moment
            let after = now ()
            if before.Text <> after.Text then become (Studio.touched (clock ()))

            let marked change =
                match change with
                | Wrote letter when !keyed && !grip |> Option.exists (fun held -> Hand.spelt held || Hand.timed held || Hand.whole held || Hand.sets held) ->
                    match letter, !grip |> Option.exists Hand.rowed with
                    | 't', false when !grip |> Option.exists Hand.timed -> Some(Hand.fading (Fader.tapped (clock ())))
                    | _, _ when !grip |> Option.exists Hand.timed -> None
                    | ' ', false when !grip |> Option.exists Hand.sets -> Some Hand.setting
                    | _, false when !grip |> Option.exists (fun held -> Hand.whole held || Hand.sets held) -> None
                    | '.', _ -> Some(Hand.touching Rest)
                    | _, true -> Some(Hand.rolling (Roll.lettered letter |> Option.map Roll.played |> Option.defaultValue id))
                    | '!', false -> Some(Hand.touching Accent)
                    | '~', false -> Some(Hand.touching Longer)
                    | _, false -> None
                | Wrote _
                | Erased
                | Moved
                | Same -> None

            let change = Menu.change before after

            match change, kept.Value.Example with
            | Same, _ -> ()
            | Wrote 'k', _ when !keyed && !grip |> Option.exists (Hand.numbered >> Option.isSome) ->
                write before.Text before.Caret
                pin ()
            | written, _ when (marked written).IsSome ->
                write before.Text before.Caret
                marked written |> Option.iter move
                keepFader ()
            | Wrote letter, Some(from, until) when before.Caret = until ->
                write (after.Text.Remove(from, until - from)) (from + 1)

                match Names.opens letter with
                | true -> suggest false
                | false -> ()
            | change, _ ->
                dropFader ()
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
            | Some since when clock () - since >= 0.25 && not (open' ()) -> suggest false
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

        let under = surface (fun _ _ -> [])

        let leading = ref None

        let raised = ref (fun _ -> ())
        let last = ref None
        let after = ref ignore
        let painting = ref None
        let lifted = ref None
        let turning = ref None
        let carried = ref None

        let doing reach =
            match reach with
            | Undoes -> move Hand.putBack
            | Does poke -> move (Hand.rolling (Roll.poked poke))

        let pulled fresh modifiers column row wide high =
            let step =
                match modifiers &&& TerminalModifiers.Shift with
                | TerminalModifiers.Shift -> Fader.fine
                | _ -> Fader.coarse

            match !grip with
            | Some(Place grip) ->
                match fresh, grip.Subject |> grasped column row with
                | true, Some apart -> leading := Some apart
                | true, None when (grip.Subject |> hopped column row).IsSome ->
                    let number = grip.Subject |> hopped column row |> Option.defaultValue 1
                    keepFader ()
                    move (Hand.hopping number (text ()))
                    leading := grip.Subject |> Perch.hopped number (text ()) |> grasped column row
                | true, None ->
                    leading := Some(0, 0)
                    move (Hand.placing (led column row))
                | false, _ ->
                    !leading
                    |> Option.iter (fun (across, down) ->
                        match column >= heights - 1 with
                        | true -> move (Hand.placing (led column row))
                        | false -> move (Hand.placing (led (column + across) (row + down))))
            | Some(Amount _ as held) when fresh && Hand.timed held && row >= 3 -> move (Hand.fading (Fader.tapped (clock ())))
            | Some(Volume _ | Amount _) -> move (Hand.fading (Fader.pulled step (float column / float (wide - 1))))
            | Some(Note key) when fresh && key |> edged column row -> after := !raised
            | Some(Shaped curve) ->
                keyed := true
                let there = along column row
                let point = curve |> Curve.nearest (float curveWide, 2.0 * float curveHigh) there
                let x, y = Curve.points curve |> List.item point
                let near = abs (x - fst there) * float curveWide <= 1.0 && abs (y - snd there) * float curveHigh <= 1.0

                match fresh, near with
                | true, true -> move (Hand.shaping (Curve.holding point))
                | true, false -> move (Hand.shaping (Curve.holding point >> Curve.led step there))
                | false, _ -> move (Hand.shaping (Curve.led step there))
            | Some(Ringed ring) ->
                keyed := true

                match ring |> twisting column row, fresh, !turning with
                | Some(Twist.Rim step), true, _ -> turning := Some(ring, step)
                | Some(Twist.Rim step), false, Some(first, from) -> move (Hand.spinning (fun _ -> first |> Ring.spun (Spin.Turn(int (round (step - from))))))
                | Some(Twist.Spins spin), true, _ ->
                    turning := None
                    move (Hand.spinning (Ring.spun spin))
                | Some Twist.Resets, true, _ ->
                    turning := None
                    move Hand.putBack
                | None, true, _ -> turning := None
                | _, false, _ -> ()
            | Some(Dialled rack) ->
                keyed := true

                let drawn =
                    match drawnTo column with
                    | Some place -> Rack.moved (Fader.pulled step place)
                    | None -> id

                match rack |> dialling column row, fresh with
                | Some(Turn.Dial index), true -> move (Hand.dialling (Rack.holding index >> drawn))
                | Some Turn.Resets, true -> move Hand.putBack
                | Some(Turn.Leaf _), true
                | None, true -> holding := false
                | _, false -> move (Hand.dialling drawn)
            | Some(Laid suite) ->
                keyed := true

                match suite |> shoving column row, fresh, !carried with
                | Some(Plank.Grabs index), true, _ ->
                    let from, wide = suite |> Suite.spans |> List.item index
                    carried := Some(float column / float suiteWide - from - wide / 2.0)
                    move (Hand.suiting (Suite.shoved (Shove.Hold index)))
                | Some(Plank.Shoves shove), true, _ -> move (Hand.suiting (Suite.shoved shove))
                | Some Plank.Resets, true, _ -> move Hand.putBack
                | None, true, _ -> ()
                | _, false, Some apart -> move (Hand.suiting (Suite.shoved (Shove.To(suite |> Suite.nearest (float column / float suiteWide - apart)))))
                | _, false, None -> ()
            | Some(Stepped grid) ->
                keyed := true

                match grid |> grasping column row wide high, fresh, !painting with
                | Some Returns, true, _ -> move Hand.putBack
                | Some(Dabs(Paint(step, value) as dab)), true, _ ->
                    painting := Some(step, value)
                    move (Hand.dabbing (Grid.dabbed dab))
                | Some(Dabs(Dab.Key(step, number))), true, _ ->
                    let there = grid |> Grid.dabbed (Dab.Step step)
                    painting := Some(step, number)

                    match Grid.downs there |> List.exists (fun key -> key.Number = number) with
                    | true ->
                        lifted := Some(step, number)
                        move (Hand.dabbing (fun _ -> { there with Pitch = number }))
                    | false -> move (Hand.dabbing (Grid.dabbed (Dab.Key(step, number))))
                | Some(Dabs dab), true, _ ->
                    holding := false
                    painting := None
                    move (Hand.dabbing (Grid.dabbed dab))
                    keepFader ()
                | Some(Dabs(Paint(step, value))), false, Some _ when grid.Sort = Strengths -> move (Hand.dabbing (Grid.dabbed (Paint(step, value))))
                | Some(Dabs(Paint(step, _))), false, Some(last, value) when step <> last ->
                    painting := Some(step, value)
                    move (Hand.dabbing (Grid.dabbed (Paint(step, value))))
                | Some(Dabs(Dab.Key(step, _))), false, Some(from, _) when step > from ->
                    lifted := None
                    move (Hand.dabbing (Grid.dabbed (Dab.Hold(step - from))))
                | _, _, _ -> ()
            | Some(Row roll) ->
                match roll |> reached column row wide high, fresh with
                | reach, true ->
                    keyed := true
                    last := reach
                    reach |> Option.iter doing
                | (Some(Does(Poke.Press _ | Poke.Volume _)) as reach), false when reach <> !last ->
                    last := reach
                    reach |> Option.iter doing
                | _, false -> ()
            | Some(Note key) ->
                match key |> fingered column row, fresh with
                | Some(Press number), true ->
                    last := Some(Does(Poke.Press number))
                    move (Hand.tapping number)
                | Some(Press number), false when !last = Some(Does(Poke.Press number)) -> ()
                | Some(Press number), false ->
                    last := None
                    move (Hand.touching (Press number))
                | Some touch, true ->
                    holding := false
                    move (Hand.touching touch)
                    keepFader ()
                | Some _, false
                | None, _ -> ()
            | None -> ()

        let track () =
            let track =
                surface (fun wide high ->
                    shift.Value |> ignore

                    match !grip with
                    | None -> []
                    | Some held ->
                        let studio = kept.Value.Studio
                        let part = Hand.part held
                        let lane = studio.Parts |> List.tryFindIndex ((=) part) |> Option.defaultValue 0
                        let colour = colours[lane % List.length colours]

                        let beat = Studio.beat (clock ()) studio

                        let sounding part =
                            studio.Strikes
                            |> List.filter (fun strike -> Studio.sounding studio && strike.Part = part && strike.Begins <= beat && beat < strike.Begins + strike.Lasts)

                        let ringing = sounding part |> List.choose _.Key

                        match held with
                        | Stepped grid -> grid |> gridded !notation wide high colour ringing
                        | Shaped curve -> curve |> curved colour
                        | Ringed ring -> ring |> ringed colour
                        | Laid suite -> suite |> suited
                        | Dialled rack -> rack |> racked colour
                        | Row roll ->
                            let lane channel name =
                                let index = studio.Parts |> List.tryFindIndex ((=) name) |> Option.defaultValue channel
                                colours[index % List.length colours], not (List.isEmpty (sounding name))

                            roll |> rolled !notation wide high (List.mapi lane roll.Parts) ringing
                        | Volume { Subject = value }
                        | Amount value ->
                            let pad =
                                match Hand.timed held with
                                | true -> [ stroke 0 4 (Struck colour) ("tap the beat here, or with t".PadLeft((wide + 28) / 2).PadRight wide) ]
                                | false -> []

                            let bar = held |> Hand.grooving (text ()) |> Option.map (barred wide 4 colour) |> Option.defaultValue []

                            (value |> fader wide colour (Hand.said (Studio.sounding studio) held)) @ pad @ bar
                        | Place grip -> grip.Subject |> dome colour (Hand.said (Studio.sounding studio) held) (board ())
                        | Note key -> key |> keyboard !notation colour ringing)

            track.PointerPressedRouted.AddHandler(fun _ event ->
                event.Handled <- true

                match event.ClickCount > 1 with
                | true -> ()
                | false ->
                    holding := true
                    pulled true event.Modifiers event.LocalX event.LocalY track.Bounds.Width track.Bounds.Height)

            track.PointerMovedRouted.AddHandler(fun _ event ->
                match !holding with
                | true -> pulled false event.Modifiers event.LocalX event.LocalY track.Bounds.Width track.Bounds.Height
                | false -> ())

            track.PointerReleasedRouted.AddHandler(fun _ event ->
                event.Handled <- true
                holding := false
                let risen = !lifted
                lifted := None
                risen |> Option.iter (fun touch -> move (Hand.dabbing (Grid.dabbed (Dab.Key touch))))
                carried := None
                keepFader ()
                let act = !after
                after := ignore
                act ())

            track.PointerWheelRouted.AddHandler(fun _ event ->
                let turned = sign event.WheelDelta
                event.Handled <- true

                move (fun held ->
                    match held, turned with
                    | Row _, _ when event.LocalY < track.Bounds.Height - 5 -> held |> Hand.nudged false 0 turned
                    | Row _, 0 -> held
                    | Row _, _ -> held |> Hand.leapt false turned
                    | (Volume _ | Amount _), _ -> held |> Hand.nudged false 0 turned
                    | Place _, _ -> held |> Hand.leapt false turned
                    | Dialled rack, _ ->
                        match rack |> dialling event.LocalX event.LocalY with
                        | Some(Turn.Dial index) -> held |> Hand.dialling (Rack.holding index) |> Hand.nudged true (5 * turned) 0
                        | Some(Turn.Leaf _ | Turn.Resets)
                        | None -> held
                    | (Shaped _ | Ringed _ | Laid _), _ -> held |> Hand.nudged false 0 turned
                    | Stepped grid, _ when grid.Sort = Notes -> held |> Hand.dabbing (Grid.dabbed (Dab.Octave turned))
                    | Stepped _, _ -> held |> Hand.nudged false 0 turned
                    | Note _, 1 -> held |> Hand.touching Higher
                    | Note _, -1 -> held |> Hand.touching Lower
                    | Note _, _ -> held)

                keepFader ())

            track

        let raising withKeys found =
            match found, script.TryGetCursorCell() with
            | Some found, (true, column, line) ->
                shutFader ()
                let page = under.Bounds

                let wide, high, help =
                    match found with
                    | Place _ -> domeWide, domeHigh + 2, "←→↑↓ PgUp PgDn  Tab view  Esc undoes"
                    | Amount _ when Hand.timed found -> faderWide, 7, "←→ moves  t taps  Enter keeps  Esc undoes"
                    | Amount _ when (found |> Hand.grooving (text ())).IsSome -> faderWide, 8, "←→ moves  Enter keeps  Esc undoes"
                    | Volume _
                    | Amount _ -> faderWide, 5, "←→ moves  Enter keeps  Esc undoes"
                    | Note key when key |> Key.takes Accent -> keyboardWide, 8, "←→ note  ↑↓ octave  ! ~ .  F3 text"
                    | Note _ -> keyboardWide, 7, "←→↑↓ note  . off  Del ×  F3 row"
                    | Laid suite -> suiteWide, 3 + (suite |> suited |> List.map _.Down |> List.max) |> max 10, "←→ goes  PgUp PgDn moves  ↑↓ changes  Space twice  Del"
                    | Dialled rack -> rackWide, min rackMost (List.length rack.Dials) + 3, "←→ moves  ↑↓ goes  Enter keeps  Esc undoes"
                    | Ringed _ -> ringWide, ringHigh + 2, "←→ turns  ↑↓ hits  PgUp PgDn steps  Esc"
                    | Shaped _ -> curveWide, curveHigh + 4, "←→↑↓ moves  Tab next point  Esc undoes"
                    | Stepped grid ->
                        let columns, lines = grid |> spread page.Width page.Height
                        columns, lines + 2, "←→↑↓ moves  Space sets  Del ×  Esc undoes"
                    | Row roll -> 5 + 10 * Roll.channels roll |> max 48 |> min (page.Width - 4), page.Height - 2 |> min 26, "←→↑↓ Tab  z–m q–u notes  . off  Del ×  Esc undoes"

                let dialog = Dialog(track ())
                let cross = TextBlock " × "
                cross.PointerPressedRouted.AddHandler(fun _ event -> event.Handled <- true)

                cross.PointerReleasedRouted.AddHandler(fun _ event ->
                    event.Handled <- true
                    arrived.Enqueue shutFader)

                match Slab.corner with
                | Corner.Left -> dialog.Title <- HStack(cross, TextBlock(Hand.title found))
                | Corner.Right ->
                    dialog.Title <- TextBlock(Hand.title found)
                    dialog.TopRightText <- cross

                dialog.BottomLeftText <- TextBlock help

                match found |> Hand.numbered |> Option.bind named with
                | None -> ()
                | Some _ ->
                    let tack =
                        TextBlock(fun () ->
                            shift.Value |> ignore

                            match !grip |> Option.bind Hand.numbered |> Option.bind named |> Option.exists (fun name -> List.contains name !pinned) with
                            | true -> " ◆ k "
                            | false -> " ◇ k ")

                    tack.PointerPressedRouted.AddHandler(fun _ event -> event.Handled <- true)

                    tack.PointerReleasedRouted.AddHandler(fun _ event ->
                        event.Handled <- true
                        arrived.Enqueue pin)

                    dialog.BottomRightText <- tack
                dialog.IsModal <- false
                dialog.IsResizable <- false
                dialog.Width <- Nullable(wide + 2)
                dialog.Height <- Nullable high

                let left, top =
                    match Hand.rowed found, line + 1 + high <= page.Height - 2 with
                    | true, _ -> 1, max 0 ((page.Height - high) / 2)
                    | false, true -> column - 16, line + 1
                    | false, false -> column - 16, max 0 (line - high)

                dialog.Left <- Nullable(left |> min (page.Width - wide - 5) |> max 0)
                dialog.Top <- Nullable top

                grip := found |> Hand.placing Perch.turned |> Some
                keyed := withKeys
                closing := dialog.Close
                offer None
                kept.Value <- { kept.Value with Moment = now (); Resting = None }
                dialog.Show()
                script.App |> Option.ofObj |> Option.iter (fun app -> app.Focus script)
                ask ()
            | Some _, (false, _, _)
            | None, _ -> shutFader ()

        let widen () =
            raising true (!grip |> Option.map (Hand.widened (text ())))

        raised := widen

        let openFader withKeys =
            let text = text ()
            let found = Hand.at text (caret ())

            match found, !grip with
            | Some found, Some held when (held |> Hand.joined found).IsSome || Hand.whole held && (held |> Hand.joined (Hand.widened text found)).IsSome ->
                match withKeys && !keyed && Hand.spelt held && not (Hand.whole held) with
                | true -> widen ()
                | false ->
                    move (fun held -> held |> Hand.joined found |> Option.orElse (held |> Hand.joined (Hand.widened text found)) |> Option.defaultValue held)
                    keyed := withKeys || !keyed && Hand.whole held
            | _, _ -> raising withKeys found

        script.PointerReleasedRouted.AddHandler(fun _ event ->
            let across, down = event.UiX, event.UiY

            arrived.Enqueue(fun () ->
                match script.TryGetCursorCell() with
                | true, column, line when line = down && (column = across || Hand.at (text ()) (caret ()) |> Option.exists Hand.rowed) -> openFader false
                | true, _, _
                | false, _, _ -> shutFader ()))

        let onHeld fits name gesture needsKeys act =
            Command(
                Id = $"fandango.fader.{name}",
                LabelMarkup = name,
                Gesture = Nullable gesture,
                Presentation = CommandPresentation.None,
                CanExecute = (fun _ -> open' () && !grip |> Option.exists fits && (!keyed || not needsKeys)),
                ConsumesGestureWhenUnavailable = false,
                Execute = (fun _ -> act ())
            )
            |> script.AddCommand
            |> ignore

        let onFader name = onHeld (fun _ -> true) name

        let act change () =
            move change

            match !grip |> Option.exists Hand.prompt with
            | true -> keepFader ()
            | false -> ()

        for name, key, across, up in [ "right", TerminalKey.Right, 1, 0; "up", TerminalKey.Up, 0, 1; "left", TerminalKey.Left, -1, 0; "down", TerminalKey.Down, 0, -1 ] do
            onFader name (KeyGesture(key = key)) true (act (Hand.nudged false across up))
            onFader $"{name}Finely" (KeyGesture(key = key, modifiers = TerminalModifiers.Shift)) true (act (Hand.nudged true across up))

        for name, key, up in [ "leapUp", TerminalKey.PageUp, 1; "leapDown", TerminalKey.PageDown, -1 ] do
            onFader name (KeyGesture(key = key)) true (act (Hand.leapt false up))
            onFader $"{name}Finely" (KeyGesture(key = key, modifiers = TerminalModifiers.Shift)) true (act (Hand.leapt true up))

        onHeld Hand.rowed "nextChannel" (KeyGesture(key = TerminalKey.Tab)) true (act (Hand.rolling (Roll.beyond 1)))
        onHeld Hand.rowed "lastChannel" (KeyGesture(key = TerminalKey.Tab, modifiers = TerminalModifiers.Shift)) true (act (Hand.rolling (Roll.beyond -1)))
        onHeld Hand.clearing "empty" (KeyGesture(key = TerminalKey.Delete)) true (act (Hand.touching Clear))
        onHeld Hand.clearing "emptyBack" (KeyGesture(key = TerminalKey.Backspace)) true (act (Hand.touching Clear))
        onHeld Hand.rowed "wipe" (KeyGesture(key = TerminalKey.Delete, modifiers = TerminalModifiers.Shift)) true (act (Hand.rolling (Roll.poked Poke.Wipe)))
        onHeld Hand.turns "turn" (KeyGesture(key = TerminalKey.Tab)) true (act Hand.turning)
        onFader "keep" (KeyGesture(key = TerminalKey.Enter)) true shutFader

        onFader "undo" (KeyGesture(key = TerminalKey.Escape)) false (fun () ->
            move Hand.putBack
            shutFader ())

        bound "fader" (KeyGesture(key = TerminalKey.F3)) (fun () -> openFader true)
        bound "songs" (KeyGesture(key = TerminalKey.F2)) offerSongs
        bound "play" (KeyGesture(key = TerminalKey.F5)) play
        bound "stop" (KeyGesture(key = TerminalKey.F6)) stop
        bound "complete" (KeyGesture(key = TerminalKey.F4)) (fun () -> suggest true)
        bound "completeBySpace" (KeyGesture(key = TerminalKey.Space, modifiers = TerminalModifiers.Ctrl)) (fun () -> suggest true)
        bound "completeByCharacter" (KeyGesture(ch = ' ', modifiers = TerminalModifiers.Ctrl)) (fun () -> suggest true)
        bound "open" (KeyGesture(ch = TerminalChar.CtrlO, modifiers = TerminalModifiers.Ctrl)) fetch
        bound "save" (KeyGesture(ch = TerminalChar.CtrlS, modifiers = TerminalModifiers.Ctrl)) (fun () -> save false ignore)
        bound "saveElsewhere" (KeyGesture(key = TerminalKey.F7)) (fun () -> save true ignore)
        bound "notation" (KeyGesture(key = TerminalKey.F8)) offerNotations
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
            | Notations
            | Steps -> ())

        let system wide =
            match wide >= 100 with
            | true -> $"Notation {Notation.title !notation} ▾"
            | false -> $"{Notation.title !notation} ▾"

        let top =
            surface (fun wide _ ->
                let system = system wide
                let free = wide - String.length system - 1
                stroke free 0 Plain system :: (board () |> above (free - 1) (not (changed ()))))

        top.PointerReleasedRouted.AddHandler(fun _ event ->
            match event.LocalX >= top.Bounds.Width - 1 - String.length (system top.Bounds.Width) with
            | true ->
                event.Handled <- true
                arrived.Enqueue offerNotations
            | false -> ())

        top.MinHeight <- 1
        top.MaxHeight <- 1

        let rows () =
            standing () |> List.truncate (max 1 (under.Bounds.Height / 3))

        let bottom =
            surface (fun wide _ ->
                let from = (wide - String.length powered) / 2
                shift.Value |> ignore

                let said = (board ()).Said
                let held = !grip |> Option.bind Hand.numbered

                let faders =
                    rows ()
                    |> List.map (fun (name, fader) ->
                        let { Fader.From = from } = fader
                        name, held |> Option.filter (fun { Fader.From = there } -> there = from) |> Option.defaultValue fader)

                let down = List.length faders

                let colour part =
                    let lane = kept.Value.Studio.Parts |> List.tryFindIndex ((=) part) |> Option.defaultValue 0
                    colours[lane % List.length colours]

                let credit =
                    match String.length said < from - 1 with
                    | true -> [ stroke from down Quiet powered ]
                    | false -> []

                (faders |> stood colour)
                @ credit
                @ [ stroke
                        1
                        down
                        (match kept.Value.Studio.Refused with
                         | Some _ -> Inked 1
                         | None -> Plain)
                        (cut (wide - 2) said)
                    stroke 1 (down + 1) Quiet (cut (wide - 2) keys) ])

        let tall () =
            let high = 2 + List.length (rows ())

            match bottom.MinHeight = high with
            | true -> ()
            | false ->
                bottom.MinHeight <- high
                bottom.MaxHeight <- high

        let sliding = ref false

        let slide modifiers column =
            let step =
                match modifiers &&& TerminalModifiers.Shift with
                | TerminalModifiers.Shift -> Fader.fine
                | _ -> Fader.coarse

            move (Hand.fading (Fader.pulled step (stoodAt column)))

        bottom.PointerPressedRouted.AddHandler(fun _ event ->
            match rows () |> List.tryItem event.LocalY with
            | None -> ()
            | Some(name, _) ->
                event.Handled <- true
                shutFader ()

                name
                |> Rack.sought (text ())
                |> Option.iter (fun fader ->
                    grip := Some(Hand.taking fader)
                    sliding := true
                    ask ()
                    slide event.Modifiers event.LocalX))

        bottom.PointerMovedRouted.AddHandler(fun _ event ->
            match !sliding with
            | true -> slide event.Modifiers event.LocalX
            | false -> ())

        bottom.PointerReleasedRouted.AddHandler(fun _ event ->
            match !sliding with
            | true ->
                event.Handled <- true
                sliding := false
                shutFader ()
                shift.Value <- shift.Value + 1
            | false -> ())

        bottom.PointerWheelRouted.AddHandler(fun _ event ->
            match rows () |> List.tryItem event.LocalY |> Option.bind (fun (name, _) -> name |> Rack.sought (text ())) with
            | None -> ()
            | Some fader ->
                event.Handled <- true
                shutFader ()
                grip := Some(Hand.taking fader)
                move (Hand.fading (Fader.stepped Fader.fine (5 * sign event.WheelDelta)))
                shutFader ())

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
                        let ghost = menu |> Menu.ghost (now ()) |> Notation.told !notation

                        stroke column line Quiet (cut (max 0 (wide - column)) ghost)
                        :: (menu |> Menu.told !notation |> listed wide high column line)
                    | Steps, (false, _, _) -> []
                    | Notations, _ -> menu |> listed wide high wide 0
                    | Songs, _
                    | Files, _
                    | Answers, _ -> menu |> listed wide high 1 0)

        over.IsVisible <- false
        async { Studio.rehearsed () } |> Async.Start
        names.Ask { Opens = []; Text = ""; Offset = 0 } |> Async.Ignore |> Async.Start

        let root = ZStack(under, DockLayout(top, middle, bottom), over)
        root.SetStyle Theme.Terminal

        { Root = root
          Script = script
          Follow =
            fun () ->
                follow ()
                tall ()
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
