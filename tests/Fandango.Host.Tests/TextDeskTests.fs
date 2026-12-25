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

    let face = output |> TextDesk.desk { Ask = ask; Close = ignore } { Recall = (fun () -> Habits.none); Keep = ignore } shelf "songs" (playerFor (fun score -> played := score :: !played)) (fun () -> !time) (fun tell -> tell 200)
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
          Carry = ignore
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
          Carry = ignore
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
    Assert.Equal<(int * int) list>([ ears - 3, 1; ears - 2, 2; ears - 1, 4; ears, 2; ears + 1, 2 ], marks)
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
    let block height = { From = 0.5; Until = 0.75; Height = height; Glow = 0.0; Seen = 1.0 }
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
