module Fandango.Host.Tests.TextDeskTests

open System
open System.Threading
open XenoAtom.Terminal
open XenoAtom.Terminal.Backends
open XenoAtom.Terminal.UI
open XenoAtom.Terminal.UI.Styling
open XenoAtom.Terminal.UI.Hosting
open XenoAtom.Terminal.UI.Testing
open Xunit
open Fandango.Host
open Fandango.Scene

/// <summary>
/// The text version in a terminal that exists only in memory.
/// </summary>
type private Seat =
    {
        /// The text version.
        Face: TextFace
        /// What presses its keys and reads its screen.
        Driver: TerminalAppDriver
        /// The time its clock tells.
        Time: float ref
        /// The songs it asked to have played.
        Played: Score list ref
    }

/// <summary>
/// Lets the text version finish what it has been asked.
/// </summary>
/// <param name="seat">The seat.</param>
let private settle seat =
    for _ in 1..4 do
        seat.Driver.Tick()
        seat.Face.Follow()

    seat.Driver.Tick()

/// <summary>
/// What the screen shows.
/// </summary>
/// <param name="seat">The seat.</param>
/// <returns>The text of the screen.</returns>
let private screen seat = seat.Driver.Screen.GetText()

/// <summary>
/// Presses one key.
/// </summary>
/// <param name="key">The key.</param>
/// <param name="seat">The seat.</param>
let private press key seat =
    seat.Driver.SendKey(key = key)
    settle seat

/// <summary>
/// Types letters one at a time.
/// </summary>
/// <param name="letters">The letters.</param>
/// <param name="seat">The seat.</param>
let private write letters seat =
    for letter in string letters do
        seat.Driver.SendText(string letter)
        settle seat

/// <summary>
/// Opens the second song and lets it come into view.
/// </summary>
/// <param name="seat">The seat.</param>
let private lanterns seat =
    seat |> press TerminalKey.F2
    seat |> press TerminalKey.Down
    seat |> press TerminalKey.Enter
    seat.Time := !seat.Time + 5.0
    settle seat

/// <summary>
/// Waits until the screen shows something, or for five seconds.
/// </summary>
/// <param name="words">What it is to show.</param>
/// <param name="seat">The seat.</param>
/// <returns>The screen.</returns>
let private awaited words seat =
    SpinWait.SpinUntil((fun () -> settle seat; (screen seat).Contains(string words)), 5000) |> ignore
    screen seat

/// <summary>
/// A memory without habits, which remembers the sliders of songs for as long as it is there.
/// </summary>
/// <returns>The memory.</returns>
let private pinboard () =
    let sliders = ref Map.empty

    { Recall = fun () -> Habits.none
      Keep = ignore
      Reads = fun () -> Notation.English
      Choose = ignore
      Kept = fun song -> !sliders |> Map.tryFind song |> Option.defaultValue []
      Hold = fun song names -> sliders := !sliders |> Map.add song names }

/// <summary>
/// The text version in a terminal of a hundred and twenty columns and thirty-four lines.
/// </summary>
/// <param name="playerFor">Makes the player, given what hears its reports.</param>
/// <param name="shelf">Where songs are kept.</param>
/// <param name="ask">Answers a question about names.</param>
/// <param name="act">What is done with it.</param>
let private playedBy playerFor shelf ask act =
    let played = ref []
    let time = ref 100.0

    let output tell =
        tell
            { Loudspeakers.none with
                Channels = Loudspeakers.placed 6
                Rate = 48000
                Bits = 32
                Floating = true
                Speed = 9216000L
                Device = "Line Output"
                Hardware = "Realtek ALC1220" }

        ignore

    let face = output |> TextDesk.desk { Ask = ask; Close = ignore } (pinboard ()) shelf "songs" (playerFor (fun score -> played := score :: !played)) (fun () -> !time) (fun tell -> tell 200)
    use backend = new InMemoryTerminalBackend(TerminalSize(120, 34))
    use terminal = new TerminalInstance(backend)
    let app = TerminalApp(face.Root, terminal, TerminalAppOptions(HostKind = TerminalHostKind.Fullscreen, ExitGesture = Nullable TextDesk.unused))
    use driver = new TerminalAppDriver(app)
    driver.Start()
    let seat = { Face = face; Driver = driver; Time = time; Played = played }
    settle seat
    act seat
    face.Leave()
    driver.Stop()

/// <summary>
/// The same with a player that begins every song at once.
/// </summary>
/// <param name="shelf">Where songs are kept.</param>
/// <param name="ask">Answers a question about names.</param>
/// <param name="act">What is done with it.</param>
let private shelved shelf ask act =
    let player note tell =
        { Play =
            fun score ->
                note score
                tell (Report.Hit(0, 0.0, 2.0))
                tell (Report.Began(120.0, 48000, 480000))
                tell (Report.At 36000L)
                tell (Report.Levels [ -6.0; -30.0; -120.0; -18.0; -41.0; -42.0 ])
          Prepare = ignore
          Carry = ignore
          Reach = ignore
          Move = ignore
          Stop = ignore
          Close = ignore }

    playedBy player shelf ask act

/// <summary>
/// The text version with an empty shelf.
/// </summary>
/// <param name="ask">Answers a question about names.</param>
/// <param name="act">What is done with it.</param>
let private seated ask act =
    shelved (fst (ShelfTests.inMemory [])) ask act

/// <summary>
/// Names that never come.
/// </summary>
/// <param name="_question">The question. It is not read.</param>
/// <returns>The answer.</returns>
let private silent _question = async { return Overtaken }

/// <summary>
/// The four regions and the line of keys are there before anything is chosen.
/// </summary>
[<Fact>]
let ``the empty text desk says how to begin and which keys there are`` () =
    seated silent (fun seat ->
        let shown = seat |> awaited "Rear right"

        for words in [ "No song"; "Stopped"; Board.nothingPlayed; "Line Output   Realtek ALC1220"; "48 kHz   32-bit float   9216 kbit/s"; "Front left"; "Rear right"; "F5 play"; "Tab accept"; "Ctrl+Q leave" ] do
            Assert.Contains(words, shown))

/// <summary>
/// F2 opens the songs, the arrows walk them, and Enter opens one with its parts.
/// </summary>
[<Fact>]
let ``a song is chosen from the text desk with the keys`` () =
    seated silent (fun seat ->
        seat |> press TerminalKey.F2
        Assert.Contains("Salt Arithmetic", screen seat)
        seat |> press TerminalKey.Escape
        Assert.Contains("Polyphony 0 of 200", screen seat)
        lanterns seat
        Assert.Contains("Polyphony 0 of 200", screen seat)
        let text = (Desk.choose "Seven Lanterns Down").Arrangement.Text
        Assert.Equal(text, seat.Face.Script.Text)
        Assert.Contains("Bar 1 of 80   Beat 1   145 bpm", screen seat)

        let parts = Submit.voices text |> List.distinct
        let told = System.Text.RegularExpressions.Regex.Match(screen seat, @"and (\d+) more, in a taller terminal")
        let shown = List.length parts - (if told.Success then int told.Groups[1].Value else 0)
        Assert.InRange(shown, 5, List.length parts)
        Assert.All(parts |> List.truncate shown, fun part -> Assert.Contains(part, screen seat)))

/// <summary>
/// A song chosen from the list is given to the player to prepare.
/// </summary>
[<Fact>]
let ``a song chosen in the text desk is prepared before it is played`` () =
    let given = ref []

    let watched _ _ =
        { Play = ignore
          Prepare = fun score -> given := (score |> Option.map _.Body) :: !given
          Carry = ignore
          Reach = ignore
          Move = ignore
          Stop = ignore
          Close = ignore }

    playedBy watched (fst (ShelfTests.inMemory [])) silent (fun seat ->
        lanterns seat
        Assert.Equal(Some seat.Face.Script.Text, List.head !given))

/// <summary>
/// Escape closes the songs and changes nothing.
/// </summary>
[<Fact>]
let ``escape closes the songs and leaves the script`` () =
    seated silent (fun seat ->
        seat |> press TerminalKey.F2
        seat |> press TerminalKey.Escape
        Assert.DoesNotContain("Salt Arithmetic", screen seat)
        Assert.Equal("", seat.Face.Script.Text))

/// <summary>
/// F5 plays the script as it is written, the place moves, and F6 returns it.
/// </summary>
[<Fact>]
let ``the text desk plays and stops with the same keys as the window`` () =
    seated silent (fun seat ->
        lanterns seat
        seat |> press TerminalKey.F5
        Assert.Contains("Playing", screen seat)
        Assert.Contains("Beat 2   120 bpm", screen seat)

        for words in [ "-6 dB"; "-30 dB"; "-∞ dB"; "-18 dB"; "-41 dB"; "-42 dB" ] do
            Assert.Contains(words, screen seat)

        Assert.Equal<string list>([ seat.Face.Script.Text ], !seat.Played |> List.map _.Body)
        seat |> press TerminalKey.F6
        Assert.Contains("Stopped", screen seat)
        Assert.Contains("Beat 1", screen seat))

/// <summary>
/// What is written while a song sounds is given to the player by itself after a pause, and once. Nothing is given while nothing sounds.
/// </summary>
[<Fact>]
let ``what is written while a song sounds is played without a key in the text desk`` () =
    let given seat = !seat.Played |> List.length

    let later seconds seat =
        seat.Time := !seat.Time + seconds
        settle seat

    seated silent (fun seat ->
        lanterns seat
        seat |> write "z"
        seat |> later 2.0
        Assert.Equal(0, given seat)
        seat |> press TerminalKey.F5
        Assert.Equal(1, given seat)
        seat |> later 2.0
        Assert.Equal(1, given seat)
        seat |> write "y"
        seat |> later 0.3
        Assert.Equal(1, given seat)
        seat |> later 0.3
        Assert.Equal(2, given seat)
        Assert.Equal(seat.Face.Script.Text, (List.head !seat.Played).Body)
        Assert.StartsWith("zy", (List.head !seat.Played).Body)
        seat |> later 2.0
        Assert.Equal(2, given seat)
        seat |> press TerminalKey.F6
        seat |> write "x"
        seat |> later 2.0
        Assert.Equal(2, given seat))

/// <summary>
/// An empty script is not sent.
/// </summary>
[<Fact>]
let ``an empty script is not played`` () =
    seated silent (fun seat ->
        seat |> press TerminalKey.F5
        Assert.Empty !seat.Played
        Assert.Contains("Stopped", screen seat))

/// <summary>
/// Typing the start of a name offers it. Once a row is chosen with the arrow keys, Enter writes it instead of a new line.
/// </summary>
[<Fact>]
let ``a name is completed in the text desk`` () =
    seated (fun _ -> async { return Offered [ "Compare"; "Part"; "Party"; "Song" ] }) (fun seat ->
        seat |> write "Par"
        Assert.Contains("Party", seat |> awaited "Party")
        seat |> press TerminalKey.Down
        seat |> press TerminalKey.Enter
        Assert.Equal("Party", seat.Face.Script.Text)
        seat |> press TerminalKey.Escape
        seat |> press TerminalKey.Enter
        Assert.Equal("Party\n", seat.Face.Script.Text.Replace("\r", "")))

/// <summary>
/// F4 and Ctrl+Space open the list where the caret stands. A terminal sends Ctrl+Space as a character or as a code.
/// </summary>
[<Fact>]
let ``the completion keys open the list`` () =
    for pressed in
        [ fun seat -> seat.Driver.SendKey(key = TerminalKey.F4)
          fun seat -> seat.Driver.SendKey(ch = ' ', modifiers = TerminalModifiers.Ctrl)
          fun seat -> seat.Driver.SendRaw("\u001b[32;5u".AsSpan()) ] do
        seated (fun _ -> async { return Offered [ "Partita" ] }) (fun seat ->
            pressed seat
            Assert.Contains("Partita", seat |> awaited "Partita"))

/// <summary>
/// The reason completion is off is told on the line below.
/// </summary>
[<Fact>]
let ``the text desk says why no names come`` () =
    seated (fun _ -> async { return Unavailable "Completion is off." }) (fun seat ->
        seat |> write "P"
        Assert.Contains("Completion is off.", seat |> awaited "Completion is off."))

/// <summary>
/// A note taken from the list keeps its octave until the next letter, which replaces it.
/// </summary>
[<Fact>]
let ``the octave of a note taken from the list is replaced by the next digit`` () =
    seated silent (fun seat ->
        seat |> write "Notes.on \"c"
        Assert.Contains("c3", seat |> awaited "c3")
        seat |> press TerminalKey.Tab
        Assert.Equal("Notes.on \"c3", seat.Face.Script.Text)
        seat |> write "5"
        Assert.Equal("Notes.on \"c5", seat.Face.Script.Text))

/// <summary>
/// The page keeps inside its columns and its lines at every size, and says when parts are left out.
/// </summary>
[<Fact>]
let ``the page of the text desk stays inside its size`` () =
    let board = Studio.opened |> Studio.chosen 0.0 "Salt Arithmetic" |> Studio.board 60.0

    for wide, high in [ 60, 40; 60, 24; 40, 10; 30, 8 ] do
        for stroke in board |> TextDesk.page wide high do
            Assert.InRange(stroke.Down, 0, high - 1)
            Assert.InRange(stroke.Across + String.length stroke.Text, 0, wide)

    Assert.Contains("and 10 more, in a taller terminal", board |> TextDesk.page 60 8 |> List.map _.Text)

/// <summary>
/// With any number of channels the page keeps inside its size, and names them, or counts them and shows a sign of each level.
/// </summary>
/// <param name="count">How many channels the output has.</param>
[<Theory>]
[<InlineData(1)>]
[<InlineData(2)>]
[<InlineData(8)>]
[<InlineData(12)>]
[<InlineData(24)>]
[<InlineData(200)>]
let ``the page of the text desk holds any number of channels`` count =
    let board =
        { (Studio.opened |> Studio.chosen 0.0 "Salt Arithmetic" |> Studio.board 60.0) with
            Output = Some { Loudspeakers.none with Channels = Loudspeakers.placed count; Rate = 48000; Bits = 24 }
            Loud = List.replicate count { Share = 1.0; Held = 1.0; Peak = 0.0 }
            Movers = [ { Lane = 0; Rightwards = 1.6; Forwards = 0.0; Upwards = 0.0; Shine = 1.0; Trail = [ 0.0, 1.6, 0.0; -1.6, 0.0, 0.0; 0.0, -1.6, 0.0 ] } ] }

    for wide, high in [ 90, 50; 62, 36; 40, 24; 30, 12 ] do
        let strokes = board |> TextDesk.page wide high

        for stroke in strokes do
            Assert.InRange(stroke.Down, 0, high - 1)
            Assert.InRange(stroke.Across, 0, wide)
            Assert.InRange(stroke.Across + String.length stroke.Text, 0, wide)

        let told = strokes |> List.map _.Text
        let named = told |> List.contains (Loudspeakers.placed count |> List.last |> Board.channel)
        let counted = told |> List.exists _.StartsWith($"{count} chan")
        Assert.True((named <> counted), $"{count} channels in {wide} by {high}")

/// <summary>
/// The cells of the screen painted in some way, joined line by line.
/// </summary>
/// <param name="manner">The way.</param>
/// <param name="seat">The seat.</param>
/// <returns>The text of those cells.</returns>
let private painted manner seat =
    [ for line in 1 .. seat.Driver.Screen.Height - 2 do
          for column in 0 .. 58 do
              let cell = seat.Driver.Screen[column, line]

              match cell.Style.TextStyle &&& manner = manner with
              | true -> cell.Text
              | false -> () ]
    |> String.concat ""

/// <summary>
/// A note that was refused is marked in the script, and the reason stands below with its line.
/// </summary>
[<Fact>]
let ``a refused note is marked and told in the text desk`` () =
    let refusing _ tell =
        { Play = fun _ -> tell (Report.Misread(4, "f#5", "did you mean fs5?"))
          Prepare = ignore
          Carry = ignore
          Reach = ignore
          Move = ignore
          Stop = ignore
          Close = ignore }

    playedBy refusing (fst (ShelfTests.inMemory [])) silent (fun seat ->
        seat.Face.Script.Text <- "let one = 1\nlet tune = \"a4 f#5\""
        settle seat
        seat |> press TerminalKey.F5
        Assert.Contains("Line 2: did you mean fs5?", screen seat)
        Assert.Equal("f#5", seat |> painted TextStyle.Invert)
        seat.Face.Script.Text <- "let one = 1\nlet tune = \"a4 fs5\""
        settle seat
        Assert.Equal("", seat |> painted TextStyle.Invert))

/// <summary>
/// With twelve channels the four loudspeakers overhead stand on a dome in lines of their own above the ears, under the title. A sound up there has a line down to the ears, and where a sound was covers no loudspeaker.
/// </summary>
[<Fact>]
let ``what is overhead stands above the ears in the text desk`` () =
    let mover = { Lane = 0; Rightwards = 0.2; Forwards = 0.0; Upwards = 1.0; Shine = 1.0; Trail = [ -1.0, 0.0, 0.0 ] }

    let strokes =
        { (Studio.opened |> Studio.board 0.0) with
            Output = Some { Loudspeakers.none with Channels = Loudspeakers.placed 12; Rate = 48000; Bits = 24 }
            Loud = List.replicate 12 { Share = 0.5; Held = 0.5; Peak = -30.0 }
            Movers = [ mover ] }
        |> TextDesk.page 60 50

    let lines text = strokes |> List.filter (fun stroke -> stroke.Text = text) |> List.map (fun stroke -> stroke.Down, stroke.Across)
    let ears = lines "◤" |> List.exactlyOne |> fst
    Assert.Equal<(int * int) list>([ ears - 4, 0 ], lines "Positional sound ")
    Assert.Equal<(int * int) list>([ ears - 3, 5 ], lines "╭─────╮")
    let marks = lines "■" |> List.countBy fst |> List.sort
    Assert.Equal<(int * int) list>([ ears - 3, 2; ears - 2, 1; ears - 1, 5; ears, 1; ears + 1, 2 ], marks)
    Assert.Distinct(lines "■")
    let raised, across = lines "▲" |> List.exactlyOne
    Assert.Equal<(int * int) list>([ raised + 1 .. ears ] |> List.map (fun line -> line, across), lines "┆")
    Assert.True(raised < ears - 1)

    let painted text = strokes |> List.tryFindIndexBack (fun stroke -> stroke.Text = text)
    Assert.True(painted "∙" < painted "■")

/// <summary>
/// The voices are written on the line of the title at any size, and where there is room a needle stands at their right, further right for more of them, with its unit on the line under it.
/// </summary>
[<Fact>]
let ``the voices have a needle in the text desk`` () =
    let strokes wide high swing =
        { (Studio.opened |> Studio.board 0.0) with
            Output = Some { Loudspeakers.none with Channels = Loudspeakers.placed 2; Rate = 48000; Bits = 24 }
            Voices = { Sounding = 23; Possible = Some 200; Swing = swing } }
        |> TextDesk.page wide high

    let needle swing = strokes 60 40 swing |> List.filter (fun stroke -> stroke.Paint = Strong) |> List.map _.Across |> List.min
    Assert.True(needle 0.9 > needle 0.1 && needle 0.1 >= 47, $"{needle 0.1} {needle 0.9}")
    Assert.All([ 60, 40; 40, 24 ], fun (wide, high) -> Assert.Contains(" Polyphony 23 of 200", strokes wide high 0.3 |> List.map _.Text))
    Assert.Empty(strokes 40 24 0.3 |> List.filter (fun stroke -> stroke.Paint = Strong))
    let unit' wide high = strokes wide high 0.3 |> List.filter (fun stroke -> stroke.Text = "Voices") |> List.map _.Down
    let foot = strokes 60 40 0.3 |> List.filter (fun stroke -> stroke.Paint = Strong) |> List.map _.Down |> List.max
    Assert.Equal<int list>([ foot + 1 ], unit' 60 40)
    Assert.Empty(unit' 40 24)
    Assert.All(strokes 60 40 0.3, fun stroke -> Assert.True(stroke.Across + String.length stroke.Text <= 60, stroke.Text))

/// <summary>
/// The lowest note sits on the bottom half line of its lane and the highest on the top one.
/// </summary>
[<Fact>]
let ``a bar of colour stands on the half line of its pitch`` () =
    let block height = { From = 0.5; Until = 0.75; Height = height; Glow = 0.0; Seen = 1.0; Called = "" }
    Assert.Equal((2, 20, 9, "▄"), block 0.0 |> TextDesk.placed 3 40)
    Assert.Equal((0, 20, 9, "▀"), block 1.0 |> TextDesk.placed 3 40)

/// <summary>
/// The note that sounds is marked in the script, and the name of its part in the section, and no longer once the song has stopped.
/// </summary>
[<Fact>]
let ``a note that sounds is marked in the script of the text desk`` () =
    seated silent (fun seat ->
        seat.Face.Script.Text <- "let kick = \"x .\" |> Hits.on pulse\n\n[ [ kick ] |> Bars.together 1<bar> ]"
        settle seat
        Assert.Equal("", seat |> painted TextStyle.Invert)
        seat |> press TerminalKey.F5
        Assert.Equal("xkick", seat |> painted TextStyle.Invert)
        seat |> press TerminalKey.F6
        Assert.Equal("", seat |> painted TextStyle.Invert))

/// <summary>
/// A beat and a half into a section of four beats, three eighths of what is written for it is underlined, but for the name that sounds. Nothing is once the song has stopped.
/// </summary>
[<Fact>]
let ``the section that is playing is underlined as far as the song is`` () =
    seated silent (fun seat ->
        seat.Face.Script.Text <- "let kick = \"x .\" |> Hits.on pulse\n\n[ [ kick ] |> Bars.together 1<bar> ]"
        settle seat
        Assert.Equal("", seat |> painted TextStyle.Underline)
        seat |> press TerminalKey.F5
        Assert.Equal("[  ] |> ", seat |> painted TextStyle.Underline)
        seat |> press TerminalKey.F6
        Assert.Equal("", seat |> painted TextStyle.Underline))

/// <summary>
/// The lines of a song that is opened come into view from the top, and all of them do.
/// </summary>
[<Fact>]
let ``the script of a song comes into view line after line`` () =
    seated silent (fun seat ->
        seat |> press TerminalKey.F2
        seat |> press TerminalKey.Down
        seat |> press TerminalKey.Enter
        seat.Time := !seat.Time + 0.05
        settle seat
        let hidden = seat |> painted TextStyle.Hidden
        Assert.NotEqual<string>("", hidden)
        Assert.DoesNotContain("let lead", hidden)
        seat.Time := !seat.Time + 5.0
        settle seat
        Assert.Equal("", seat |> painted TextStyle.Hidden))

/// <summary>
/// The sounds of a song are written above its notes, so playing it brings the notes into view.
/// </summary>
[<Fact>]
let ``playing a song brings its notes into view in the text desk`` () =
    seated silent (fun seat ->
        let script = "let kick = \"x .\" |> Hits.on pulse\n\n[ [ kick ] |> Bars.together 1<bar> ]"
        seat.Face.Script.Text <- String.replicate 60 "\n" + script
        settle seat
        Assert.DoesNotContain("let kick", screen seat)
        seat |> press TerminalKey.F5
        seat.Time := !seat.Time + 1.0
        settle seat
        Assert.Contains("let kick", screen seat))

/// <summary>
/// The list opens on an empty script before a key is pressed, and Escape closes it.
/// </summary>
[<Fact>]
let ``the text desk offers a beginning before a key is pressed`` () =
    seated silent (fun seat ->
        Assert.DoesNotContain("A small song", screen seat)
        seat.Time := !seat.Time + 0.3
        settle seat
        Assert.Contains("A small song", screen seat)
        seat |> press TerminalKey.Escape
        Assert.DoesNotContain("A small song", screen seat)
        Assert.Equal("", seat.Face.Script.Text))

/// <summary>
/// The guess stands in the text itself, Enter stays a new line, and the arrow keys stay with the caret.
/// </summary>
[<Fact>]
let ``an open list does not get in the way in the text desk`` () =
    seated silent (fun seat ->
        seat |> write "let a = \"a1 . c2 e2\""
        Assert.Contains("e2\" |> Notes.", screen seat)
        seat |> press TerminalKey.Enter
        Assert.StartsWith("let a = \"a1 . c2 e2\"\n", seat.Face.Script.Text.Replace("\r", ""))
        seat |> press TerminalKey.Up
        Assert.True(seat.Face.Script.CaretIndex < 21))

/// <summary>
/// Tab takes the guess, and the next one is there at once.
/// </summary>
[<Fact>]
let ``Tab after Tab writes on in the text desk`` () =
    seated silent (fun seat ->
        seat.Time := !seat.Time + 0.3
        settle seat
        seat |> press TerminalKey.Tab
        seat |> press TerminalKey.Tab
        let text = seat.Face.Script.Text.Replace("\r", "")
        Assert.StartsWith("let lead =", text)
        Assert.Contains("\n\nlet bass =", text))

/// <summary>
/// Presses a letter with Ctrl.
/// </summary>
/// <param name="letter">The letter.</param>
/// <param name="seat">The seat.</param>
let private control letter seat =
    seat.Driver.SendKey(char letter, TerminalModifiers.Ctrl)
    settle seat

/// <summary>
/// Ctrl+O offers the songs of the folder; the one chosen opens, and Ctrl+S saves it in its own file.
/// </summary>
[<Fact>]
let ``the text desk opens a song, and saves it`` () =
    let shelf, held = ShelfTests.inMemory [ "songs/Rain.fandango", SongFile.written { Opens = [ "open Fonia.Patch" ]; Body = "let rain = 1" } ]

    shelved shelf silent (fun seat ->
        seat |> control 'o'
        Assert.Contains("Rain", screen seat)
        Assert.Contains("Another file…", screen seat)
        seat |> press TerminalKey.Enter
        Assert.Equal("let rain = 1", seat.Face.Script.Text)
        Assert.DoesNotContain("Not saved", screen seat)
        seat |> write "a"
        Assert.Contains("Not saved", screen seat)
        seat |> control 's'
        Assert.Equal(SongFile.written { Opens = [ "open Fonia.Patch" ]; Body = string seat.Face.Script.Text }, held["songs/Rain.fandango"])
        Assert.DoesNotContain("Not saved", screen seat))

/// <summary>
/// A new song is saved under the name that is typed, and one that is there already is asked about.
/// </summary>
[<Fact>]
let ``the text desk asks for a name, and before it replaces a song`` () =
    let shelf, held = ShelfTests.inMemory [ "songs/New song.fandango", SongFile.written { Opens = []; Body = "let old = 1" } ]

    shelved shelf silent (fun seat ->
        seat |> write "x"
        seat |> control 's'
        Assert.Contains("Save the song as", screen seat)
        seat |> press TerminalKey.Enter
        Assert.Contains("Replace New song.fandango", screen seat)
        seat |> press TerminalKey.Enter
        Assert.Equal(SongFile.written { Opens = []; Body = "let old = 1" }, held["songs/New song.fandango"])
        seat |> control 's'

        for _ in 1 .. "New song.fandango".Length do
            seat |> press TerminalKey.Backspace

        seat |> write "Mine"
        seat |> press TerminalKey.Enter
        Assert.Equal(SongFile.written { Opens = []; Body = "x" }, held["songs/Mine.fandango"])
        seat |> write "y"
        Assert.Equal("xy", seat.Face.Script.Text))

/// <summary>
/// Leaving with a song that is not saved asks first, and Cancel stays.
/// </summary>
[<Fact>]
let ``the text desk does not leave without asking about the song`` () =
    seated silent (fun seat ->
        seat |> control 'q'
        Assert.True(seat.Face.Done()))

    seated silent (fun seat ->
        seat |> write "x"
        seat |> control 'q'
        Assert.False(seat.Face.Done())
        Assert.Contains("Don't save", screen seat)
        seat |> press TerminalKey.Escape
        Assert.DoesNotContain("What you changed is lost", screen seat)
        seat |> control 'q'
        seat |> press TerminalKey.Down
        seat |> press TerminalKey.Down
        seat |> press TerminalKey.Enter
        Assert.False(seat.Face.Done())
        Assert.Equal("x", seat.Face.Script.Text)
        seat |> control 'q'
        seat |> press TerminalKey.Down
        seat |> press TerminalKey.Enter
        Assert.True(seat.Face.Done()))

/// <summary>
/// A list belongs to the cursor: when the script is scrolled away from it, the list is out of sight with it.
/// </summary>
[<Fact>]
let ``the list goes out of sight with the cursor`` () =
    seated silent (fun seat ->
        seat.Face.Script.Text <- String.replicate 80 "\n"
        seat.Face.Script.CaretIndex <- 0
        settle seat
        seat |> press TerminalKey.F4
        Assert.Contains("A small song", screen seat)
        seat.Face.Script.Scroll.SetOffset(0, 50)
        settle seat
        Assert.DoesNotContain("A small song", screen seat))

/// <summary>
/// The text version shows no line that belongs to the file and not to the song, and what is hidden still goes to the player.
/// </summary>
[<Fact>]
let ``the text desk never shows the first lines of a file or a write to a file of sound`` () =
    let shelf, _ = ShelfTests.inMemory ShelfTests.files

    shelved shelf silent (fun seat ->
        for index, (_, score) in Shelf.offered shelf |> List.indexed do
            seat |> press TerminalKey.F2

            for _ in 1..index do
                seat |> press TerminalKey.Down

            seat |> press TerminalKey.Enter
            Assert.NotEqual<string>("", string seat.Face.Script.Text)
            Assert.Empty(ShelfTests.unwanted seat.Face.Script.Text)
            seat |> press TerminalKey.F5
            Assert.Equal<string list>(score.Opens, (List.head !seat.Played).Opens)
            seat |> press TerminalKey.F6)

    for index in 0 .. List.length ShelfTests.files - 1 do
        shelved shelf silent (fun seat ->
            seat |> control 'o'

            for _ in 1..index do
                seat |> press TerminalKey.Down

            seat |> press TerminalKey.Enter
            Assert.StartsWith("let song", string seat.Face.Script.Text)
            Assert.Empty(ShelfTests.unwanted seat.Face.Script.Text))

/// <summary>
/// While a song is made ready, the text version shows a turning sign, a bar and the share that is done.
/// </summary>
[<Fact>]
let ``the text desk shows how far a song is while it loads`` () =
    let studio = Studio.opened |> Studio.sent "a" |> Studio.told 0.0 (Report.Ready(1, 2))
    let line moment = studio |> Studio.board moment |> TextDesk.above 100 true |> List.map _.Text |> String.concat " "
    Assert.Contains("Loading ████████░░░░░░░░ 52%", line 0.0)
    Assert.NotEqual<string>(line 0.0, line 0.35)

/// <summary>
/// Fonia is named in the middle of the last lines of the terminal.
/// </summary>
[<Fact>]
let ``the text desk credits Fonia in the middle at the bottom`` () =
    seated silent (fun seat ->
        let line = (screen seat).Split '\n' |> Array.find (fun line -> line.Contains "Powered by Fonia")
        Assert.Equal(52, line.IndexOf "Powered by Fonia"))

/// <summary>
/// The text version with a song that sounds, whose player finds three notes for every volume, and what the player was asked.
/// </summary>
/// <param name="act">What is done with it.</param>
let private withFader act =
    let asked = ref []

    let player note tell =
        { Play =
            fun score ->
                note score
                tell (Report.Began(120.0, 48000, 480000))
          Prepare = ignore
          Carry = ignore
          Reach =
            fun score ->
                asked := score.Body :: !asked
                tell (Report.Reached 3)
          Move = fun held -> asked := WindowTests.said held :: !asked
          Stop = ignore
          Close = ignore }

    playedBy player (fst (ShelfTests.inMemory [])) (fun _ -> async { return Overtaken }) (fun seat ->
        seat |> write "let bass = 1 |> Part.volume -7.0<dB>"
        seat |> press TerminalKey.Escape
        act asked seat)

/// <summary>
/// F3 opens the window of the volume the caret stands on. The arrows move it, Enter writes it, and Escape puts back what was there.
/// </summary>
[<Fact>]
let ``a volume is moved in a window with the keys`` () =
    withFader (fun _ seat ->
        seat |> press TerminalKey.F3
        Assert.Contains("bass · volume", screen seat)
        Assert.Contains("−7.0 dB", screen seat)
        seat |> press TerminalKey.Right
        seat |> press TerminalKey.Right
        Assert.Contains("−6.0 dB", screen seat)
        Assert.Contains("Part.volume -7.0<dB>", screen seat)
        seat |> press TerminalKey.Enter
        Assert.DoesNotContain("bass · volume", screen seat)
        Assert.Contains("Part.volume -6.0<dB>", screen seat)
        seat |> press TerminalKey.F3
        seat |> press TerminalKey.Left
        seat |> press TerminalKey.Escape
        Assert.DoesNotContain("bass · volume", screen seat)
        Assert.Contains("Part.volume -6.0<dB>", screen seat))

/// <summary>
/// While a song sounds the player is asked which notes the volume moves, then told every move, and given the script once the volume is kept.
/// </summary>
[<Fact>]
let ``a volume that is moved is told to the player at once`` () =
    withFader (fun asked seat ->
        seat |> press TerminalKey.F5
        seat |> press TerminalKey.F3
        Assert.Equal<string list>([ "let bass = 1 |> Part.volume -1.3203125<dB>" ], !asked)
        seat |> press TerminalKey.Up
        Assert.Equal("fade -6.5", List.head !asked)
        let before = List.length !seat.Played
        seat |> press TerminalKey.Enter
        Assert.Equal(before + 1, List.length !seat.Played)
        Assert.Equal("let bass = 1 |> Part.volume -6.5<dB>", (List.head !seat.Played).Body))

/// <summary>
/// A click on the volume opens its window, a click in the track moves it, and a letter typed in the script closes it.
/// </summary>
[<Fact>]
let ``a volume is opened and moved with the mouse`` () =
    withFader (fun _ seat ->
        let find words =
            (screen seat).Split '\n' |> Array.indexed |> Array.pick (fun (line, text) -> match text.IndexOf(string words) with -1 -> None | column -> Some(column, line))

        let column, line = find "-7.0<dB>"
        seat.Driver.Click(column + 1, line)
        settle seat
        Assert.Contains("bass · volume", screen seat)
        let thumb, track = find "●─"
        seat.Driver.Click(thumb + 6, track)
        settle seat
        Assert.Equal((thumb + 6, track), find "●─")
        Assert.DoesNotContain("Part.volume -7.0<dB>", screen seat)
        Assert.Contains("bass · volume", screen seat)
        seat |> write "0"
        Assert.DoesNotContain("bass · volume", screen seat))

/// <summary>
/// The text version has every number with a unit in the same window: a part of a beat is picked with the arrows and written at once, and a tempo is tapped with T.
/// </summary>
[<Fact>]
let ``beats are picked and a tempo is tapped in a window of the terminal`` () =
    withFader (fun _ seat ->
        seat.Face.Script.Text <- "let a = tune |> Part.shift 0.5<beat>"
        settle seat
        seat |> press TerminalKey.F3
        Assert.Contains("a · shift", screen seat)
        Assert.Contains("½ beat", screen seat)
        seat |> press TerminalKey.Right
        Assert.Contains("Part.shift 0.75<beat>", screen seat)
        seat |> press TerminalKey.Escape
        Assert.Contains("Part.shift 0.5<beat>", screen seat)
        seat.Face.Script.Text <- "let a = [ b ] |> Song.inOrder 138.0<bpm>"
        settle seat
        seat |> press TerminalKey.F3
        Assert.Contains("tap the beat here, or with t", screen seat)
        seat |> press TerminalKey.Right
        Assert.Contains("Song.inOrder 143.0<bpm>", screen seat)
        seat |> write "t"
        Assert.Contains("a · tempo", screen seat)
        Assert.Contains("Song.inOrder 143.0<bpm>", screen seat))

/// <summary>
/// The text version has the steps of a text in a window: hits are touched, strengths painted, and a roll of notes opens from the keyboard with F3.
/// </summary>
[<Fact>]
let ``the steps of a text are open in a window of the terminal`` () =
    withFader (fun _ seat ->
        let find words =
            (screen seat).Split '\n' |> Array.indexed |> Array.pick (fun (line, text) -> match text.IndexOf(string words) with -1 -> None | column -> Some(column, line))

        let click (column, line) =
            seat.Driver.Click(column, line)
            settle seat

        let opens text words =
            seat.Face.Script.Text <- text
            settle seat
            let column, line = find words
            click (column, line)

        opens "let a = \"x . :2 | %\" |> Hits.on hat" ". :2"
        Assert.Contains("a · hits", screen seat)
        Assert.Contains("bar 1 of 2", screen seat)
        click (find "·   ■")
        Assert.Contains("\"x x :2 | %\"", screen seat)
        click (find " this one only")
        click (find "■   ■   ■")
        Assert.Contains("\". x x x | x x :2\"", screen seat)
        seat |> press TerminalKey.Escape
        Assert.Contains("\"x . :2 | %\"", screen seat)
        Assert.DoesNotContain("a · hits", screen seat)

        opens "let a = tune |> Part.strength \"50 70\"" "50 70"
        seat |> press TerminalKey.F3
        seat |> press TerminalKey.Up
        Assert.Contains("Part.strength \"55 70\"", screen seat)
        seat |> press TerminalKey.Enter

        opens "let a = \"a3 . c4 .\" |> Notes.on pad" "a3 ."
        Assert.Contains("a · note 1 of 4", screen seat)
        click (find "whole text")
        Assert.Contains("a · notes", screen seat)
        seat |> press TerminalKey.Right
        seat |> press TerminalKey.Down
        seat |> write " "
        settle seat
        Assert.True((screen seat).Contains "\"a3 gs3 c4 .\"", screen seat))

/// <summary>
/// Every window of the text version has a cross in its frame, and a click on it closes the window and writes nothing.
/// </summary>
[<Fact>]
let ``every window of the terminal is closed by its cross`` () =
    withFader (fun _ seat ->
        let find words =
            (screen seat).Split '\n' |> Array.indexed |> Array.tryPick (fun (line, text) -> match text.IndexOf(string words) with -1 -> None | column -> Some(column, line))

        let click (column, line) =
            seat.Driver.Click(column, line)
            settle seat

        for text, word in
            [ "let bass = 1 |> Part.volume -7.0<dB>", "-7.0<dB>"
              "let a = [ b ] |> Song.inOrder 138.0<bpm>", "138.0<bpm>"
              "let a = \"a3 . c4 .\" |> Notes.on pad", "a3 ."
              "let a = \"x . x .\" |> Hits.on hat", "x . x"
              "let a = 1 |> Part.at Place.near", "Place.near"
              "let a = saw |> Filter.lowPassAt 200.0<Hz> (Q 1.0)", "200.0"
              "let a = hat |> Hits.evenly 5<hit> 16<step>", "16<step>"
              "let squelch = saw |> Synth.level 0.3", "squelch"
              "let page =\n    [ (a_1, pl, v51, ___), (hit, ki, ___, ___) ]\n    |> Tracker.rows 4<row/beat>", "v51" ] do
            seat.Face.Script.Text <- text
            settle seat
            Assert.Equal(None, find "×")
            let column, line = find word |> Option.get
            click (column + 1, line)
            Assert.True((find "×").IsSome, screen seat)
            click (find "×" |> Option.get)
            Assert.Equal(None, find "×")
            Assert.Equal(text, seat.Face.Script.Text))

/// <summary>
/// The name of a sound opens all its numbers, one on each line: the arrows go to another and move it, a finger draws it along its line, and Escape puts all of them back.
/// </summary>
[<Fact>]
let ``the numbers of a sound stand one under the other in the terminal`` () =
    withFader (fun _ seat ->
        let line = "let squelch = saw |> Filter.lowPassAt 200.0<Hz> (Q 1.0) |> Synth.level 0.3"
        seat.Face.Script.Text <- line
        settle seat
        seat |> press TerminalKey.Home
        for _ in 1..5 do seat |> press TerminalKey.Right
        seat |> press TerminalKey.F3
        Assert.Contains("squelch · all its numbers", screen seat)
        Assert.Contains("▸ cutoff", screen seat)
        Assert.Contains("200.0 Hz", screen seat)
        seat |> press TerminalKey.Up
        Assert.Contains("▸ level", screen seat)
        seat |> press TerminalKey.Right
        Assert.Equal(line.Replace("level 0.3", "level 0.35"), seat.Face.Script.Text)
        let row, text = (screen seat).Split '\n' |> Array.indexed |> Array.find (fun (_, text) -> text.Contains "▸ level")
        seat.Driver.Click(text.IndexOf "▸ level" + 15, row)
        settle seat
        Assert.Equal(line.Replace("level 0.3", "level 0.0"), seat.Face.Script.Text)
        seat |> press TerminalKey.Escape
        Assert.DoesNotContain("all its numbers", screen seat)
        Assert.Equal(line, seat.Face.Script.Text))

/// <summary>
/// K keeps the slider of an open number under the script. It is drawn with the mouse, and goes when K is pressed again.
/// </summary>
[<Fact>]
let ``a slider is kept under the script in the terminal`` () =
    withFader (fun _ seat ->
        let line = "let squelch = saw |> Synth.level 0.3 |> Sound.lasting 0.5<s>"
        seat.Face.Script.Text <- line
        settle seat

        let toggle () =
            seat.Face.Script.CaretIndex <- line.IndexOf "0.3" + 1
            settle seat
            seat |> press TerminalKey.F3
            Assert.Contains("squelch · level", screen seat)
            seat.Driver.SendText "k"
            settle seat
            seat |> press TerminalKey.Escape
            settle seat

        toggle ()
        Assert.Equal(line, seat.Face.Script.Text)
        let row, text = (screen seat).Split '\n' |> Array.indexed |> Array.find (fun (_, text) -> text.Contains "squelch · level")
        Assert.Contains("0.3", text.Substring(text.IndexOf "●"))
        seat.Driver.Click(26 + 29, row)
        settle seat
        Assert.Equal(line.Replace("0.3", "1.0"), seat.Face.Script.Text)
        seat.Driver.Click(26, row)
        settle seat
        Assert.Equal(line.Replace("0.3", "0.0"), seat.Face.Script.Text)
        seat.Face.Script.Text <- line
        settle seat
        toggle ()
        Assert.DoesNotContain("squelch · level", screen seat))

/// <summary>
/// Where no volume is written F3 opens nothing.
/// </summary>
[<Fact>]
let ``no window opens where there is no volume`` () =
    withFader (fun _ seat ->
        seat |> press TerminalKey.Home
        seat |> press TerminalKey.F3
        Assert.DoesNotContain("bass · volume", screen seat))

/// <summary>
/// The text version has the keyboard in a window of its own: the arrows and the mouse choose the note, which is written at once, and Escape puts it back.
/// </summary>
[<Fact>]
let ``a note is chosen on a keyboard in the terminal`` () =
    withFader (fun _ seat ->
        let find words =
            (screen seat).Split '\n' |> Array.indexed |> Array.pick (fun (line, text) -> match text.IndexOf(string words) with -1 -> None | column -> Some(column, line))

        let click (column, line) =
            seat.Driver.Click(column, line)
            settle seat

        let says notes = Assert.Contains($"let bass = \"{notes}\"", screen seat)
        seat.Face.Script.Text <- "let bass = \"a1 . c2 e2\" |> Notes.on Synths.tightBass"
        settle seat
        seat |> press TerminalKey.F5
        let column, line = find "a1 ."
        click (column + 1, line)
        Assert.Contains("bass · note 1 of 4", screen seat)
        Assert.Contains("[a ]", screen seat)
        let before = List.length !seat.Played
        let left, row = find "┃c1┃"
        click (left + 1, row)
        says "c1 . c2 e2"
        Assert.Contains("[c1]", screen seat)
        Assert.Equal(before + 1, List.length !seat.Played)
        click (left + 3, row - 2)
        says "cs1 . c2 e2"
        Assert.Contains("[●]", screen seat)
        click (find "○ accent")
        says "cs1! . c2 e2"
        Assert.Contains("● accent", screen seat)
        click (find "○ rest")
        says ". . c2 e2"
        seat |> press TerminalKey.Escape
        says "a1 . c2 e2"
        Assert.DoesNotContain("bass · note", screen seat)
        seat |> press TerminalKey.F3
        seat |> press TerminalKey.Right
        says "as1 . c2 e2"
        seat |> press TerminalKey.Up
        says "as2 . c2 e2"
        seat |> write "~"
        settle seat
        says "as2~ . c2 e2"
        seat.Driver.SendRaw("!".AsSpan())
        settle seat
        says "as2!~ . c2 e2"
        seat |> press TerminalKey.Enter
        Assert.DoesNotContain("bass · note", screen seat)
        says "as2!~ . c2 e2")

/// <summary>
/// The text version opens the same keyboard on a note of a tracker page, without the marks a cell cannot hold.
/// </summary>
[<Fact>]
let ``a note of a tracker page is chosen on a keyboard in the terminal`` () =
    withFader (fun _ seat ->
        let find words =
            (screen seat).Split '\n' |> Array.indexed |> Array.pick (fun (line, text) -> match text.IndexOf(string words) with -1 -> None | column -> Some(column, line))

        let click (column, line) =
            seat.Driver.Click(column, line)
            settle seat

        let page = "let page =\n    [ (a_1, pl, v51, ___), (hit, ki, ___, ___) ]\n    |> Tracker.rows 4<row/beat>"
        seat.Face.Script.Text <- page
        settle seat
        seat |> press TerminalKey.F5
        let column, line = find "a_1,"
        click (column + 1, line)
        Assert.Contains("page · row 1 of 1", screen seat)
        Assert.Contains("○ off", screen seat)
        Assert.DoesNotContain("accent", screen seat)
        Assert.DoesNotContain("hold", screen seat)
        Assert.DoesNotContain("! ~", screen seat)
        let before = List.length !seat.Played
        let left, row = find "┃c1┃"
        click (left + 1, row)
        Assert.Equal(page.Replace("a_1", "c_1"), seat.Face.Script.Text)
        Assert.Equal(before + 1, List.length !seat.Played)
        click (find "×      ○ off")
        Assert.Equal(page.Replace("(a_1, pl, v51, ___)", "(___, pl, ___, ___)"), seat.Face.Script.Text)
        click (find "○ off")
        Assert.Equal(page.Replace("(a_1, pl, v51, ___)", "(off, pl, ___, ___)"), seat.Face.Script.Text)
        seat |> press TerminalKey.Escape
        Assert.Equal(page, seat.Face.Script.Text))

/// <summary>
/// The text version opens the whole row of a tracker page as well: from the keyboard, or beside a note. The mouse and the keys do in it what they do in the window.
/// </summary>
[<Fact>]
let ``a row of a tracker page is open in a window of the terminal`` () =
    withFader (fun _ seat ->
        let find words =
            (screen seat).Split '\n' |> Array.indexed |> Array.pick (fun (line, text) -> match text.IndexOf(string words) with -1 -> None | column -> Some(column, line))

        let click (column, line) =
            seat.Driver.Click(column, line)
            settle seat

        let page = "let page =\n    [ (a_1, pl, v51, ___), (hit, ki, ___, ___)\n      (___, __, ___, ___), (___, __, ___, ___) ]\n    |> Tracker.rows 4<row/beat>"
        seat.Face.Script.Text <- page
        settle seat
        seat |> press TerminalKey.F5
        let column, line = find "a_1,"
        click (column + 1, line)
        click (find "▤ whole row")
        Assert.Contains("● hit", screen seat)
        let before = List.length !seat.Played
        let across, down = find "│  1 "

        let there sign =
            let line = (screen seat).Split '\n' |> Array.item down
            line.IndexOf(string sign, across), down

        click (there "×")
        Assert.Equal(page.Replace("(a_1, pl, v51, ___)", "(___, pl, ___, ___)"), seat.Face.Script.Text)
        Assert.Equal(before + 1, List.length !seat.Played)
        click (there "↶")
        Assert.Equal(page, seat.Face.Script.Text)
        seat |> press TerminalKey.Down
        Assert.Contains("page · row", screen seat)
        seat.Driver.SendText "z"
        settle seat
        Assert.Equal(page.Replace("(___, __, ___, ___), (___", "(c_1, __, ___, ___), (___"), seat.Face.Script.Text)
        seat |> press TerminalKey.Delete
        Assert.Equal(page, seat.Face.Script.Text)
        seat |> press TerminalKey.Right
        seat |> press TerminalKey.Right
        Assert.Contains("▁▂▃▄▅▆▇█", screen seat)
        click (find "×")
        Assert.DoesNotContain("page · row", screen seat)
        let column, line = find "v51"
        click (column + 1, line)
        Assert.Contains("▁▂▃▄▅▆▇█", screen seat)
        seat |> press TerminalKey.Escape
        Assert.Equal(page, seat.Face.Script.Text))

/// <summary>
/// The text version draws a curve in dots: once F3 has given it the keys the arrows move its held point and Tab takes the next one, and the mouse leads any of them.
/// </summary>
[<Fact>]
let ``an envelope is led in the terminal`` () =
    withFader (fun _ seat ->
        let line = "let a = saw |> Synth.envelope { Attack = 0.01<s>; Decay = 0.3<s>; Sustain = 0.5; Release = 0.1<s> }"
        seat.Face.Script.Text <- line
        settle seat
        let row = (screen seat).Split '\n' |> Array.findIndex _.Contains("Attack")
        let column = ((screen seat).Split '\n' |> Array.item row).IndexOf "Attack"
        seat.Driver.Click(column + 10, row)
        settle seat
        Assert.Contains("a · envelope", screen seat)
        Assert.Contains("Attack 10", screen seat)
        seat |> press TerminalKey.F3
        seat |> press TerminalKey.Tab
        Assert.Contains("Decay 300", screen seat)
        seat |> press TerminalKey.Up
        Assert.Contains("Sustain = 0.55", seat.Face.Script.Text)
        seat |> press TerminalKey.Escape
        Assert.Equal(line, seat.Face.Script.Text)
        Assert.DoesNotContain("a · envelope", screen seat))

/// <summary>
/// The text version draws an even spread as a ring that the arrows turn, and shows a number of groove with the bar it shapes.
/// </summary>
[<Fact>]
let ``a ring and a groove are shown in the terminal`` () =
    withFader (fun _ seat ->
        let shown words =
            settle seat
            let row = (screen seat).Split '\n' |> Array.findIndex _.Contains(string words)
            let column = ((screen seat).Split '\n' |> Array.item row).IndexOf(string words)
            seat.Driver.Click(column + 1, row)
            settle seat

        let line = "let a = hat |> Hits.evenly 5<hit> 16<step>"
        seat.Face.Script.Text <- line
        shown "evenly"
        Assert.Contains("a · even spread", screen seat)
        Assert.Contains("5 on 16", screen seat)
        seat |> press TerminalKey.F3
        seat |> press TerminalKey.Right
        Assert.Equal(line + " |> Part.turn 1<step>", seat.Face.Script.Text)
        seat |> press TerminalKey.Escape
        Assert.Equal(line, seat.Face.Script.Text)
        seat.Face.Script.Text <- "let a =\n    \"x x x x\" |> Hits.on hat\n    |> Part.chanceAt 3<step> 40<pct>"
        shown "40<pct>"
        Assert.Contains("█", screen seat)
        Assert.Contains("░", screen seat))

/// <summary>
/// The text version shows the parts of a section and the order of the sections as blocks, and the keys move, double and take them away.
/// </summary>
[<Fact>]
let ``sections are moved in the terminal`` () =
    withFader (fun _ seat ->
        let script =
            "let song = [ Dawn; Noon; Dusk ] |> List.map play |> Song.inOrder 120.0<bpm>\nlet play part =\n    match part with\n    | Dawn -> [ a ] |> Bars.together 8<bar>\n    | Noon -> [ b ] |> Bars.together 4<bar>\n    | Dusk -> [ a; b ] |> Bars.together 8<bar>"

        let given order = script.Replace("[ Dawn; Noon; Dusk ]", order)

        let shown words =
            settle seat
            let row = (screen seat).Split '\n' |> Array.findIndex _.Contains(string words)
            let column = ((screen seat).Split '\n' |> Array.item row).IndexOf(string words)
            seat.Driver.Click(column + 1, row)
            settle seat

        seat.Face.Script.Text <- script
        shown "Dawn; N"
        Assert.Contains("3 sections · 20 bars", screen seat)
        seat |> press TerminalKey.F3
        seat |> press TerminalKey.PageDown
        Assert.Equal(given "[ Noon; Dawn; Dusk ]", seat.Face.Script.Text)
        seat |> press TerminalKey.Delete
        Assert.Equal(given "[ Noon; Dusk ]", seat.Face.Script.Text)
        seat |> press TerminalKey.Up
        Assert.Equal(given "[ Noon; Dawn ]", seat.Face.Script.Text)
        seat |> press TerminalKey.Escape
        Assert.Equal(script, seat.Face.Script.Text)
        shown "a; b"
        Assert.Contains("Dusk · parts together", screen seat))

/// <summary>
/// The text version shows the whole way of a path in its dome, and its other places are taken by their numbers.
/// </summary>
[<Fact>]
let ``the places of a path are led in the terminal`` () =
    withFader (fun _ seat ->
        seat.Face.Script.Text <- "let bass = 1 |> Part.path (Path.line Place.left Place.right 4<bar>)"
        seat.Face.Script.CaretIndex <- 0
        settle seat
        let lines () = (screen seat).Split '\n'
        let row index = lines () |> Array.item index
        let line = lines () |> Array.findIndex _.Contains("Place.left")
        seat.Driver.Click((row line).IndexOf "Place.left" + 2, line)
        settle seat
        let top = lines () |> Array.findIndex _.Contains("bass · place")
        let edge = (row top).IndexOf '┌'
        Assert.Equal('2', row (top + 8) |> Seq.item (edge + 26))
        seat.Driver.Click(edge + 26, top + 8)
        settle seat
        Assert.Equal('1', row (top + 8) |> Seq.item (edge + 6))
        seat.Driver.Click(edge + 16, top + 10)
        settle seat
        Assert.StartsWith("let bass = 1 |> Part.path (Path.line Place.left (Place.at ", seat.Face.Script.Text))

/// <summary>
/// The text version has the dome in a window of its own: the mouse and the arrows lead the sound over the floor, the heights beside it and the keys for a page lift it, Tab turns the room, and it is heard as it moves.
/// </summary>
[<Fact>]
let ``a place is led and lifted in a window of the terminal`` () =
    withFader (fun asked seat ->
        let find words =
            (screen seat).Split '\n' |> Array.indexed |> Array.pick (fun (line, text) -> match text.IndexOf(string words) with -1 -> None | column -> Some(column, line))

        let click (column, line) =
            seat.Driver.Click(column, line)
            settle seat

        let says place = Assert.Contains($"let bass = 1 |> Part.at {place}", screen seat)
        seat.Face.Script.Text <- "let bass = 1 |> Part.at Place.near"
        settle seat
        seat |> press TerminalKey.F5
        let column, line = find "Place.near"
        click (column + 1, line)
        Assert.Contains("bass · place", screen seat)
        let _, top = find "bass · place"
        let edge = ((screen seat).Split '\n' |> Array.item top).IndexOf '┌'
        let middle, floor = edge + 16, top + 8
        let row = (screen seat).Split '\n' |> Array.item floor
        Assert.Equal('▲', row[middle])
        click (middle + 10, floor)
        says "Place.right"
        Assert.Equal("place 1.00 0.00 0.00", List.head !asked)
        click (edge + 34, floor - 4)
        Assert.Contains("m up", screen seat)
        seat |> press TerminalKey.Escape
        says "Place.near"
        Assert.DoesNotContain("bass · place", screen seat)
        seat |> press TerminalKey.F3
        seat |> press TerminalKey.Up
        seat |> press TerminalKey.PageUp
        Assert.Equal("place 0.00 1.10 0.10", List.head !asked)
        let over = screen seat
        seat |> press TerminalKey.Tab
        Assert.NotEqual<string>(over, screen seat)
        Assert.Contains("0° · 1.1 m · 0.1 m up", screen seat)
        seat |> press TerminalKey.Enter
        Assert.Equal("let bass = 1 |> Part.at (Place.at 0.0<degree> 1.1<metre> |> Place.raised 0.1<metre>)", seat.Face.Script.Text))

/// <summary>
/// F8 changes how notes are shown in the text version: in the script, in the editors, and back. The notes are written, played and typed by their English names.
/// </summary>
[<Fact>]
let ``the notation is chosen in the terminal`` () =
    withFader (fun _ seat ->
        let text = "let a = \"c4 . cs4 e4\" |> Notes.on pad"
        seat.Face.Script.Text <- text
        settle seat
        Assert.Contains("Notation English", screen seat)
        seat |> press TerminalKey.F8
        seat |> press TerminalKey.Down
        seat |> press TerminalKey.Enter
        Assert.Contains("Notation Solfège", screen seat)
        Assert.Contains("\"do4 . do♯4 mi4\"", screen seat)
        let line = (screen seat).Split '\n' |> Array.findIndex _.Contains("do♯4")
        let column = ((screen seat).Split '\n' |> Array.item line).IndexOf "do♯4"
        seat.Driver.Click(column + 1, line)
        settle seat
        Assert.Contains("a · note 3 of 4", screen seat)
        seat |> press TerminalKey.F3
        seat |> press TerminalKey.Right
        Assert.Contains("\"do4 . re4 mi4\"", screen seat)
        seat |> press TerminalKey.Enter
        seat |> press TerminalKey.F5
        Assert.Equal("let a = \"c4 . d4 e4\" |> Notes.on pad", (List.head !seat.Played).Body)
        seat.Face.Script.CaretIndex <- seat.Face.Script.Text.IndexOf "mi4" + 3
        settle seat

        for letter in [ " "; "g"; "4" ] do
            seat |> write letter
            settle seat

        Assert.Contains("\"do4 . re4 mi4 sol4\"", screen seat)
        seat |> press TerminalKey.Escape
        seat |> press TerminalKey.F8
        seat |> press TerminalKey.Up
        seat |> press TerminalKey.Enter
        Assert.Equal("let a = \"c4 . d4 e4 g4\" |> Notes.on pad", seat.Face.Script.Text))
