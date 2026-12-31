module Fandango.Host.Tests.WindowTests

open System
open System.Linq
open System.Threading
open Avalonia
open Avalonia.Controls
open Avalonia.Headless
open Avalonia.Input
open Avalonia.Media
open Avalonia.Styling
open Avalonia.Threading
open Avalonia.VisualTree
open AvaloniaEdit
open Xunit
open Fandango.Host
open Fandango.Scene
open Fandango.Stage

let private session = lazy (HeadlessUnitTestSession.StartNew typeof<DeskApp>)

/// <summary>
/// Lets the window finish what it has been asked, layout included.
/// </summary>
let private settle () =
    for _ in 1..4 do
        Dispatcher.UIThread.RunJobs()
        AvaloniaHeadlessPlatform.ForceRenderTimerTick()

/// <summary>
/// A player that says a song is sounding as soon as it is asked, and makes no sound.
/// </summary>
/// <param name="tell">Hears its reports.</param>
/// <returns>The player.</returns>
let private silent tell =
    { Play =
        fun _ ->
            tell (Report.Hit(0, 0.0, 2.0))
            tell (Report.Began(120.0, 48000, 480000))
            tell (Report.At 36000L)
      Prepare = ignore
      Carry = ignore
      Reach = ignore
      Move = ignore
      Stop = ignore
      Close = ignore }

/// <summary>
/// An output of six channels that never changes.
/// </summary>
/// <param name="tell">Hears what the output is.</param>
/// <returns>What stops the telling.</returns>
let private output tell =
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

/// <summary>
/// Every text a window shows.
/// </summary>
/// <param name="window">The window.</param>
/// <returns>The texts.</returns>
let private texts window =
    (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<TextBlock>().Select(_.Text) |> List.ofSeq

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
/// A window holding the desk, with everything it asks for given.
/// </summary>
/// <param name="clock">Tells the time, in seconds.</param>
/// <param name="playerFor">Makes the player, given what hears its reports.</param>
/// <param name="shelf">Where songs are kept.</param>
/// <param name="dialogs">Answers what is asked about files.</param>
/// <param name="ask">Answers a question about names.</param>
/// <param name="act">What is done with the window and with what it asks before it closes, on its own thread.</param>
/// <param name="output">Tells what the output is.</param>
let private timedOn clock playerFor shelf dialogs ask act output =
    session.Value.Dispatch(
        (fun () ->
            let desk, closing, leave =
                output
                |> Panels.desk { Ask = ask; Close = ignore } (pinboard ()) shelf (fun _ -> dialogs) playerFor clock (fun tell -> tell 200)

            let window = Window(Content = desk, Width = 1120.0, Height = 720.0)
            window.Show()
            settle ()
            act window closing
            leave ()
            window.Close()),
        CancellationToken.None
    )
    |> Async.AwaitTask
    |> Async.RunSynchronously

/// <summary>
/// One of the two lists above the desk.
/// </summary>
/// <param name="notes">Whether it is the list of the notations, or that of the songs.</param>
/// <param name="window">The window.</param>
/// <returns>The list.</returns>
let private listOf notes window =
    (window :> Window).GetVisualDescendants().OfType<ComboBox>().First(fun list -> (Avalonia.Automation.AutomationProperties.GetName list = "Notation") = notes)

/// <summary>
/// The list of the songs.
/// </summary>
/// <param name="window">The window.</param>
/// <returns>The list.</returns>
let private songsOf window = window |> listOf false

/// <summary>
/// The same on an output of six channels.
/// </summary>
/// <param name="clock">Tells the time, in seconds.</param>
/// <param name="playerFor">Makes the player, given what hears its reports.</param>
/// <param name="shelf">Where songs are kept.</param>
/// <param name="dialogs">Answers what is asked about files.</param>
/// <param name="ask">Answers a question about names.</param>
/// <param name="act">What is done with the window and with what it asks before it closes, on its own thread.</param>
let private timedBy clock playerFor shelf dialogs ask act =
    output |> timedOn clock playerFor shelf dialogs ask act

/// <summary>
/// A window holding the desk, on this computer's clock.
/// </summary>
/// <param name="playerFor">Makes the player, given what hears its reports.</param>
/// <param name="shelf">Where songs are kept.</param>
/// <param name="dialogs">Answers what is asked about files.</param>
/// <param name="ask">Answers a question about names.</param>
/// <param name="act">What is done with the window and with what it asks before it closes, on its own thread.</param>
let private playedBy playerFor shelf dialogs ask act =
    timedBy Panels.ticking playerFor shelf dialogs ask act

/// <summary>
/// A window holding the desk, with a player that makes no sound.
/// </summary>
/// <param name="shelf">Where songs are kept.</param>
/// <param name="dialogs">Answers what is asked about files.</param>
/// <param name="ask">Answers a question about names.</param>
/// <param name="act">What is done with the window and with what it asks before it closes, on its own thread.</param>
let private withFiles shelf dialogs ask act = playedBy silent shelf dialogs ask act

/// <summary>
/// Dialogs that give the same answers each time.
/// </summary>
/// <param name="path">The file chosen.</param>
/// <param name="leaving">What becomes of a song that is not saved.</param>
/// <returns>The dialogs.</returns>
let private answering path leaving =
    { Open = fun () -> async { return path }
      Destination = fun _ -> async { return path }
      Leave = fun _ -> async { return leaving } }

/// <summary>
/// A window holding the desk, with names from a list instead of the compiler.
/// </summary>
/// <param name="ask">Answers a question.</param>
/// <param name="act">What is done with the window, on its own thread.</param>
let private withDesk ask act =
    withFiles (fst (ShelfTests.inMemory [])) (answering None Drop) ask (fun window _ -> act window)

/// <summary>
/// Types letters in the arrangement, one at a time.
/// </summary>
/// <param name="letters">The letters.</param>
/// <param name="window">The window.</param>
/// <returns>The editor they were typed in.</returns>
let private typed letters window =
    let editor = (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<TextEditor>().First()
    editor.TextArea.Focus() |> ignore

    for letter in string letters do
        (window |> TopLevel.GetTopLevel).KeyTextInput(string letter)
        settle ()

    editor

/// <summary>
/// How strongly one colour stands out from another, from 1 to 21, as the accessibility guidelines measure it.
/// </summary>
/// <param name="one">A colour.</param>
/// <param name="other">Another colour.</param>
/// <returns>The contrast.</returns>
let private contrast one other =
    let share value =
        match float value / 255.0 with
        | low when low <= 0.04045 -> low / 12.92
        | high -> ((high + 0.055) / 1.055) ** 2.4

    let light hex =
        let colour = Color.Parse(string hex)
        0.2126 * share colour.R + 0.7152 * share colour.G + 0.0722 * share colour.B

    let a, b = light one, light other
    (max a b + 0.05) / (min a b + 0.05)

/// <summary>
/// The names and the notes stand out from the ground of their own theme.
/// </summary>
[<Fact>]
let ``the notes can be read in light and in dark`` () =
    for tone, ground in [ Page.light, Page.light.Panel; Page.dark, Page.dark.Panel ] do
        for ink in [ tone.Ink; tone.Quiet; tone.Live ] do
            Assert.True(contrast ink ground >= 4.5, $"{ink} on {ground}")

        for part in tone.Parts do
            Assert.True(contrast part tone.Lane >= 4.5, $"{part} on {tone.Lane}")

/// <summary>
/// When the system changes its theme, a window that is already open changes with it.
/// </summary>
[<Fact>]
let ``an open window follows a change of theme`` () =
    withDesk (fun _ -> async { return Overtaken }) (fun window ->
        let inks () =
            window
                .GetVisualDescendants()
                .OfType<TextBlock>()
                .Where(fun block -> block.Text = "floor" && block.FontSize = 13.0)
                .Select(fun block -> string block.Foreground)
            |> List.ofSeq
            |> List.map Color.Parse

        (songsOf window).SelectedIndex <- 1
        Application.Current.RequestedThemeVariant <- ThemeVariant.Light
        settle ()
        let light = inks ()
        Application.Current.RequestedThemeVariant <- ThemeVariant.Dark
        settle ()
        let dark = inks ()
        Application.Current.RequestedThemeVariant <- ThemeVariant.Default
        Assert.Equal<Color list>([ Color.Parse Page.light.Ink ], light)
        Assert.Equal<Color list>([ Color.Parse Page.dark.Ink ], dark))

/// <summary>
/// Waits until the names that Tab would take are open over the script, and one of them is there.
/// </summary>
/// <param name="name">The name.</param>
/// <param name="window">The window.</param>
let private named name window =
    let shown () =
        settle ()
        let words = texts window
        words |> List.exists (fun text -> (string text).EndsWith "takes it, Esc closes") && words |> List.contains name

    SpinWait.SpinUntil(shown, 5000) |> Assert.True

/// <summary>
/// Typing the beginning of a name and pressing Tab writes the name.
/// </summary>
[<Fact>]
let ``typing the start of a name and pressing Tab writes the name`` () =
    withDesk (fun _ -> async { return Offered [ "A0"; "Compare"; "Part"; "Song" ] }) (fun window ->
        let editor = window |> typed "Par"
        window |> named "Part"
        window.KeyPress(Key.Tab, RawInputModifiers.None, PhysicalKey.Tab, null)
        settle ()
        Assert.Equal("Part", editor.Text))

/// <summary>
/// An answer that arrives after more letters of the same name were typed is still used.
/// </summary>
[<Fact>]
let ``a late answer still completes the name being typed`` () =
    let answered = new ManualResetEventSlim(false)

    let ask _ =
        async {
            answered.Wait()
            return Offered [ "Song"; "Part"; "Parts" ]
        }

    withDesk ask (fun window ->
        let editor = window |> typed "So"
        answered.Set()
        window |> named "Song"
        window.KeyPress(Key.Tab, RawInputModifiers.None, PhysicalKey.Tab, null)
        settle ()
        Assert.Equal("Song", editor.Text))

/// <summary>
/// Waits until the window shows a text, or for five seconds.
/// </summary>
/// <param name="words">The text.</param>
/// <param name="window">The window.</param>
/// <returns>Whether it shows it.</returns>
/// <remarks>The timers of the window tick only while its own loop runs, so the wait runs that loop.</remarks>
let private awaited words window =
    let shown () =
        use pause = new CancellationTokenSource(10)
        Dispatcher.UIThread.MainLoop pause.Token
        settle ()
        window |> texts |> List.exists (fun text -> (string text).Contains(string words))

    SpinWait.SpinUntil(shown, 5000)

/// <summary>
/// The reason completion is off is told in the window.
/// </summary>
[<Fact>]
let ``the window says why no names come`` () =
    withDesk (fun _ -> async { return Unavailable "Completion is off." }) (fun window ->
        window |> typed "P" |> ignore
        Assert.True(window |> awaited "Completion is off."))

/// <summary>
/// Choosing a song writes its script and shows its parts and its place, before anything sounds.
/// </summary>
[<Fact>]
let ``choosing a song shows its script and its parts`` () =
    withDesk (fun _ -> async { return Overtaken }) (fun window ->
        Assert.Contains(Board.nothingPlayed, texts window)
        (songsOf window).SelectedIndex <- 1
        settle ()
        let editor = window.GetVisualDescendants().OfType<TextEditor>().First()
        Assert.Equal((Desk.choose "Seven Lanterns Down").Arrangement.Text, editor.Text)

        for part in Submit.voices editor.Text do
            Assert.Contains(part, texts window)

        Assert.Contains("Stopped", texts window))

/// <summary>
/// F5 plays and F6 stops, and the window shows where the song is.
/// </summary>
[<Fact>]
let ``the play key moves the place and the stop key returns it`` () =
    withDesk (fun _ -> async { return Overtaken }) (fun window ->
        (songsOf window).SelectedIndex <- 1
        settle ()
        window.GetVisualDescendants().OfType<TextEditor>().First().TextArea.Focus() |> ignore
        window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
        settle ()
        Assert.Contains("Playing", texts window)
        Assert.Contains("Bar 1 of 1   Beat 2   120 bpm", texts window)
        window.KeyPress(Key.F6, RawInputModifiers.None, PhysicalKey.F6, null)
        settle ()
        Assert.Contains("Stopped", texts window)
        Assert.Contains("Bar 1 of 1   Beat 1   120 bpm", texts window))

/// <summary>
/// The window's text is shaped by Farfbuzz, and no native library for it lies beside the program.
/// </summary>
[<Fact>]
let ``the text of the window is shaped by Farfbuzz`` () =
    let shaper = typeof<HarfBuzzSharp.Buffer>.Assembly

    Assert.Contains(
        shaper.GetReferencedAssemblies(),
        fun assembly -> (string assembly.Name).StartsWith("Farfbuzz", System.StringComparison.Ordinal)
    )

    let beside = System.IO.Path.GetDirectoryName typeof<DeskApp>.Assembly.Location |> string
    Assert.Empty(System.IO.Directory.GetFiles(beside, "libHarfBuzzSharp*", System.IO.SearchOption.AllDirectories))

/// <summary>
/// The sounds of a song are written above its notes, so playing it brings the notes into view.
/// </summary>
[<Fact>]
let ``playing a song brings its notes into view in the window`` () =
    withDesk (fun _ -> async { return Overtaken }) (fun window ->
        let editor = window.GetVisualDescendants().OfType<TextEditor>().First()
        let script = "let kick = \"x .\" |> Hits.on pulse\n\n[ [ kick ] |> Bars.together 1<bar> ]"
        editor.Text <- String.replicate 60 "\n" + script
        settle ()
        Assert.Equal(0.0, editor.VerticalOffset)
        window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)

        System.Threading.SpinWait.SpinUntil((fun () -> settle (); editor.VerticalOffset > 200.0), 5000)
        |> Assert.True)

/// <summary>
/// Another song is shown from its first line, wherever the last one was scrolled to.
/// </summary>
[<Fact>]
let ``another song is shown from its first line`` () =
    withDesk (fun _ -> async { return Overtaken }) (fun window ->
        let editor = window.GetVisualDescendants().OfType<TextEditor>().First()
        let songs = (songsOf window)
        songs.SelectedIndex <- 1
        settle ()
        let area = editor.GetVisualDescendants().OfType<ScrollViewer>().First()
        area.Offset <- area.Offset.WithY 300.0
        settle ()
        Assert.Equal(300.0, editor.VerticalOffset)
        songs.SelectedIndex <- 2
        settle ()
        Assert.Equal(0.0, editor.VerticalOffset))

/// <summary>
/// The window names every channel of the output and tells its format.
/// </summary>
[<Fact>]
let ``the window shows every channel of the output and its format`` () =
    withDesk (fun _ -> async { return Overtaken }) (fun window ->
        let shown () = texts window

        System.Threading.SpinWait.SpinUntil((fun () -> settle (); shown () |> List.contains "Rear right"), 5000)
        |> Assert.True

        for words in "0 of 200" :: "Polyphony" :: "Voices" :: Board.roomTitle :: "Line Output   Realtek ALC1220" :: "48 kHz   32-bit float   9216 kbit/s" :: (Loudspeakers.placed 6 |> List.map Board.channel) do
            Assert.Contains(words, shown ()))

/// <summary>
/// The list opens on an empty script before a key is pressed, with the first line in grey after the caret.
/// </summary>
[<Fact>]
let ``the window offers a beginning before a key is pressed`` () =
    withDesk (fun _ -> async { return Overtaken }) (fun window ->
        Assert.True(window |> awaited "A small song")
        Assert.Contains("let lead = …", texts window)
        window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.Escape, null)
        settle ()
        Assert.DoesNotContain("A small song", texts window)
        Assert.Equal("", (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<TextEditor>().First().Text))

/// <summary>
/// A list that opened by itself leaves Enter and the arrow keys to the text.
/// </summary>
[<Fact>]
let ``an open list does not get in the way of writing`` () =
    withDesk (fun _ -> async { return Overtaken }) (fun window ->
        let editor = window |> typed "let a = \"a1 . c2 e2\""
        Assert.True(window |> awaited "|> Notes.read")
        window.KeyPress(Key.Enter, RawInputModifiers.None, PhysicalKey.Enter, null)
        settle ()
        Assert.Equal("let a = \"a1 . c2 e2\"\n", editor.Text.Replace("\r", ""))
        window.KeyPress(Key.Up, RawInputModifiers.None, PhysicalKey.ArrowUp, null)
        settle ()
        Assert.Equal(1, editor.TextArea.Caret.Line))

/// <summary>
/// Tab takes the guess, and the next one is there at once.
/// </summary>
[<Fact>]
let ``Tab after Tab writes on`` () =
    withDesk (fun _ -> async { return Overtaken }) (fun window ->
        let editor = window |> typed ""
        Assert.True(window |> awaited "A small song")

        for _ in 1..2 do
            window.KeyPress(Key.Tab, RawInputModifiers.None, PhysicalKey.Tab, null)
            settle ()

        Assert.StartsWith("let lead =", editor.Text)
        Assert.Contains("\n\nlet bass =", editor.Text))

/// <summary>
/// The logo stands in the window, in its own proportions.
/// </summary>
[<Fact>]
let ``the window shows the logo`` () =
    withDesk (fun _ -> async { return Overtaken }) (fun window ->
        let logo = (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<Image>().First()
        Assert.True(logo.IsEffectivelyVisible)
        Assert.Equal(logo.Source.Size.AspectRatio, logo.Bounds.Width / logo.Bounds.Height, 6)
        Assert.True(logo.Bounds.Height >= 36.0))

/// <summary>
/// Presses a letter with the key that gives commands.
/// </summary>
/// <param name="key">The letter.</param>
/// <param name="window">The window.</param>
let private command key window =
    (window |> TopLevel.GetTopLevel).KeyPress(key, RawInputModifiers.Meta, PhysicalKey.None, null)
    settle ()

/// <summary>
/// The editor of a window.
/// </summary>
/// <param name="window">The window.</param>
/// <returns>The editor.</returns>
let private editing window =
    (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<TextEditor>().First()

/// <summary>
/// Whether the window says that the song is not saved.
/// </summary>
/// <param name="window">The window.</param>
/// <returns>Whether it does.</returns>
let private unsaved window =
    (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<TextBlock>().Any(fun block -> block.Text = "Not saved" && block.IsVisible)

/// <summary>
/// Names that never come.
/// </summary>
/// <returns>No names.</returns>
let private nameless _ = async { return Overtaken }

/// <summary>
/// A song is opened, changed and saved in its own file, and the window tells whether it is saved.
/// </summary>
[<Fact>]
let ``a song is opened, changed and saved`` () =
    let shelf, held = ShelfTests.inMemory [ "/songs/Rain.fandango", SongFile.written { Opens = []; Body = "let rain = 1\n" } ]

    withFiles shelf (answering (Some "/songs/Rain.fandango") Drop) nameless (fun window _ ->
        window |> command Key.O
        Assert.Equal("let rain = 1\n", (editing window).Text)
        Assert.Contains("Rain", texts window)
        Assert.False(unsaved window)
        (editing window).Text <- "let rain = 2\n"
        settle ()
        Assert.True(unsaved window)
        window |> command Key.S
        Assert.Equal(SongFile.written { Opens = []; Body = "let rain = 2\n" }, held["/songs/Rain.fandango"])
        Assert.False(unsaved window))

/// <summary>
/// An example song has no file: saving it asks where, and the example stays as it was.
/// </summary>
[<Fact>]
let ``an example song is saved in a file of its own`` () =
    let shelf, held = ShelfTests.inMemory []

    withFiles shelf (answering (Some "/songs/Mine.fandango") Drop) nameless (fun window _ ->
        let songs = (songsOf window)
        songs.SelectedIndex <- 1
        settle ()
        Assert.False(unsaved window)
        window |> command Key.S
        Assert.Equal(Desk.songs |> Map.ofList |> Map.find "Seven Lanterns Down" |> SongFile.written, held["/songs/Mine.fandango"])
        Assert.Equal(-1, songs.SelectedIndex)
        Assert.Contains("Mine", texts window)
        songs.SelectedIndex <- 1
        settle ()
        Assert.Equal((Desk.choose "Seven Lanterns Down").Arrangement.Text, (editing window).Text)
        Assert.Equal(1, songs.SelectedIndex))

/// <summary>
/// Nothing a person wrote goes without being asked about, whichever way it would go.
/// </summary>
[<Fact>]
let ``a song that is not saved is asked about before it goes`` () =
    let shelf, held = ShelfTests.inMemory [ "/songs/Rain.fandango", SongFile.written { Opens = []; Body = "let rain = 1\n" } ]

    withFiles shelf (answering (Some "/songs/Rain.fandango") Stay) nameless (fun window closing ->
        (editing window).Text <- "let mine = 1"
        settle ()
        window |> command Key.O
        window |> command Key.N
        (songsOf window).SelectedIndex <- 1
        settle ()
        Assert.False(closing (fun () -> failwith "It closed."))
        settle ()
        Assert.Equal(-1, (songsOf window).SelectedIndex)
        Assert.Equal("let mine = 1", (editing window).Text))

    withFiles shelf (answering (Some "/songs/Mine.fandango") Save) nameless (fun window closing ->
        let closed = ref false
        Assert.True(closing ignore)
        (editing window).Text <- "let mine = 1"
        settle ()
        Assert.False(closing (fun () -> closed := true))
        settle ()
        Assert.True !closed
        Assert.Equal(SongFile.written { Opens = []; Body = "let mine = 1" }, held["/songs/Mine.fandango"]))

/// <summary>
/// A file that cannot be opened says why and leaves the song on the desk.
/// </summary>
[<Fact>]
let ``a file that cannot be opened leaves the desk as it is`` () =
    withFiles (fst (ShelfTests.inMemory [])) (answering (Some "/songs/Gone.fandango") Drop) nameless (fun window _ ->
        (songsOf window).SelectedIndex <- 1
        settle ()
        window |> command Key.O
        Assert.Contains("Gone.fandango is not there.", texts window)
        Assert.Equal((Desk.choose "Seven Lanterns Down").Arrangement.Text, (editing window).Text))

/// <summary>
/// A list that is open when the system changes its theme takes the colours of the new one.
/// </summary>
[<Fact>]
let ``an open list follows a change of theme`` () =
    withDesk (fun _ -> async { return Offered [ "Part"; "Parts" ] }) (fun window ->
        window |> typed "Par" |> ignore

        let ink () =
            settle ()

            window.GetVisualDescendants().OfType<TextBlock>().Where(fun block -> block.Text = "Parts").Select(fun block -> string block.Foreground)
            |> List.ofSeq
            |> List.map Color.Parse

        Application.Current.RequestedThemeVariant <- ThemeVariant.Light
        SpinWait.SpinUntil((fun () -> ink () <> []), 5000) |> ignore
        let light = ink ()
        Application.Current.RequestedThemeVariant <- ThemeVariant.Dark
        let dark = ink ()
        Application.Current.RequestedThemeVariant <- ThemeVariant.Default
        Assert.Equal<Color list>([ Color.Parse Page.light.Ink ], light)
        Assert.Equal<Color list>([ Color.Parse Page.dark.Ink ], dark))

/// <summary>
/// The window shows no line that belongs to the file and not to the song: not in a listed song, nor in one opened from a file or saved.
/// </summary>
[<Fact>]
let ``the window never shows the first lines of a file or a write to a file of sound`` () =
    let shelf, _ = ShelfTests.inMemory ShelfTests.files

    withFiles shelf (answering None Drop) nameless (fun window _ ->
        let songs = (songsOf window)
        Assert.Equal(List.length Desk.songs + 1, songs.ItemCount)

        for index in 0 .. songs.ItemCount - 1 do
            songs.SelectedIndex <- index
            settle ()
            Assert.NotEqual<string>("", (editing window).Text)
            Assert.Empty(ShelfTests.unwanted (editing window).Text))

    for path, _ in ShelfTests.files do
        withFiles shelf (answering (Some path) Drop) nameless (fun window _ ->
            window |> command Key.O
            Assert.StartsWith("let song", (editing window).Text)
            Assert.Empty(ShelfTests.unwanted (editing window).Text)
            window |> command Key.S
            Assert.Empty(ShelfTests.unwanted (editing window).Text))

/// <summary>
/// A song chosen from the list is given to the player to prepare, and a file or a new page drops it.
/// </summary>
[<Fact>]
let ``a song chosen in the window is prepared before it is played`` () =
    let given = ref []
    let shelf, _ = ShelfTests.inMemory [ "/songs/Rain.fandango", SongFile.written { Opens = []; Body = "let rain = 1" } ]
    let watched tell = { silent tell with Prepare = fun score -> given := (score |> Option.map _.Body) :: !given }

    playedBy watched shelf (answering (Some "/songs/Rain.fandango") Drop) nameless (fun window _ ->
        (songsOf window).SelectedIndex <- 1
        settle ()
        Assert.Equal<string option list>([ Some (editing window).Text ], !given)
        window |> command Key.O
        settle ()
        Assert.Equal("let rain = 1", (editing window).Text)
        Assert.Equal(None, List.head !given))

/// <summary>
/// While a song is made ready, the window shows a turning sign, a bar and the share that is done, and they go when it sounds.
/// </summary>
[<Fact>]
let ``the window shows how far a song is while it loads`` () =
    let shelf, _ = ShelfTests.inMemory []
    let telling = ref ignore

    let slow tell =
        telling := tell

        { Play = fun _ -> tell (Report.Ready(1, 2))
          Prepare = ignore
          Carry = ignore
          Reach = ignore
          Move = ignore
          Stop = ignore
          Close = ignore }

    playedBy slow shelf (answering None Drop) nameless (fun window _ ->
        let bar = window.GetVisualDescendants().OfType<ProgressBar>().First()
        let sign = window.GetVisualDescendants().OfType<Avalonia.Controls.Shapes.Path>() |> Seq.find (fun path -> path.StrokeThickness = 2.5)
        Assert.Equal(0.0, bar.Opacity)
        Assert.False sign.IsVisible
        (songsOf window).SelectedIndex <- 1
        settle ()
        window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
        settle ()
        Assert.Contains("Loading", texts window)
        Assert.Contains("52%", texts window)
        Assert.Equal(0.525, bar.Value, 6)
        Assert.Equal(1.0, bar.Opacity)
        Assert.True sign.IsVisible
        (!telling) (Report.Began(120.0, 48000, 480000))
        settle ()
        Assert.Contains("Playing", texts window)
        Assert.Equal(0.0, bar.Opacity)
        Assert.False sign.IsVisible)

/// <summary>
/// The system lists the program as Fandango: macOS by the name of the application, Windows by the title and the product written into the program.
/// </summary>
[<Fact>]
let ``the program is called Fandango by the system`` () =
    let shelf, _ = ShelfTests.inMemory []
    let written = Diagnostics.FileVersionInfo.GetVersionInfo typeof<DeskApp>.Assembly.Location
    Assert.Equal(("Fandango", "Fandango"), (written.FileDescription, written.ProductName))
    withFiles shelf (answering None Drop) nameless (fun _ _ -> Assert.Equal("Fandango", Application.Current.Name))

/// <summary>
/// Windows draws the program's icon in the bar of the window itself, so the desk leaves its own out there and nowhere else.
/// </summary>
[<Fact>]
let ``the icon beside the songs is left out on Windows alone`` () =
    let shelf, _ = ShelfTests.inMemory []

    withFiles shelf (answering None Drop) nameless (fun window _ ->
        let logo = window.GetVisualDescendants().OfType<Image>() |> Seq.find (fun image -> Avalonia.Automation.AutomationProperties.GetName image = "Fandango")
        Assert.Equal(not (System.OperatingSystem.IsWindows()), logo.IsVisible))

/// <summary>
/// Fonia is credited with its whole logo, which has its name in it, in the middle of the bottom of the window. The name is not written beside it once more.
/// </summary>
[<Fact>]
let ``Fonia is credited in the middle at the bottom`` () =
    let shelf, _ = ShelfTests.inMemory []

    withFiles shelf (answering None Drop) nameless (fun window _ ->
        let logo = window.GetVisualDescendants().OfType<Image>() |> Seq.find (fun image -> Avalonia.Automation.AutomationProperties.GetName image = "Fonia")
        let credit = logo.GetVisualAncestors().OfType<StackPanel>().First()
        let corner = credit.TranslatePoint(Point(0.0, 0.0), window).Value
        Assert.Contains("Powered by", texts window)
        Assert.Equal(window.Bounds.Width / 2.0, corner.X + credit.Bounds.Width / 2.0, 0)
        Assert.True(corner.Y > window.Bounds.Height - 70.0)
        Assert.DoesNotContain("Fonia", texts window)
        Assert.Equal(56.0, logo.Bounds.Height))

/// <summary>
/// Each loudspeaker shows the level of its own channel.
/// </summary>
[<Fact>]
let ``the window shows the level of each channel`` () =
    let shelf, _ = ShelfTests.inMemory []

    let loud tell =
        { Play =
            fun _ ->
                tell (Report.Began(120.0, 48000, 480000))
                tell (Report.Levels [ -6.0; -30.0; -120.0; -18.0; -41.0; -42.0 ])
          Prepare = ignore
          Carry = ignore
          Reach = ignore
          Move = ignore
          Stop = ignore
          Close = ignore }

    playedBy loud shelf (answering None Drop) nameless (fun window _ ->
        (songsOf window).SelectedIndex <- 1
        settle ()
        window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
        settle ()

        for words in [ "-6 dB"; "-30 dB"; "-∞ dB"; "-18 dB"; "-41 dB"; "-42 dB" ] do
            Assert.Contains(words, texts window))

/// <summary>
/// An output with more channels than can be named still fits: they are counted, the first bar is numbered, and nothing is drawn past the edge of the page.
/// </summary>
/// <param name="count">How many channels the output has.</param>
[<Theory>]
[<InlineData(24)>]
[<InlineData(64)>]
[<InlineData(200)>]
let ``the window holds an output of many channels`` count =
    let shelf, _ = ShelfTests.inMemory []

    let wide tell =
        tell { Loudspeakers.none with Channels = Loudspeakers.placed count; Rate = 48000; Bits = 24; Device = "Wide Output" }
        ignore

    wide
    |> timedOn Panels.ticking silent shelf (answering None Drop) nameless (fun window _ ->
        System.Threading.SpinWait.SpinUntil((fun () -> settle (); texts window |> List.contains "Wide Output"), 5000)
        |> Assert.True

        let shown = texts window
        Assert.Contains(shown, fun words -> not (isNull words) && words.StartsWith $"{count} channels")
        Assert.DoesNotContain("Channel 1", shown)

        let numbers =
            window.GetVisualDescendants().OfType<TextBlock>().Where(fun block -> block.FontSize = 9.0 && not (Double.IsNaN(Canvas.GetTop block)))
            |> List.ofSeq

        Assert.Equal("1", (List.head numbers).Text)

        for number in numbers do
            let page = number.GetVisualParent().Bounds
            Assert.InRange(Canvas.GetLeft number, 0.0, page.Width - 8.0)
            Assert.InRange(Canvas.GetTop number + number.Bounds.Height, 0.0, page.Height + 1.0))

/// <summary>
/// The middle of the capital letters of every name stands at the height of the middle of its dot, for the channels and for the parts, whatever the font.
/// </summary>
[<Fact>]
let ``every name stands level with its dot`` () =
    withDesk (fun _ -> async { return Overtaken }) (fun window ->
        (songsOf window).SelectedIndex <- 1

        System.Threading.SpinWait.SpinUntil((fun () -> settle (); texts window |> List.contains "Rear right"), 5000)
        |> Assert.True

        let parts = (Studio.opened |> Studio.chosen 0.0 (Desk.samples |> List.item 1).Title |> Studio.board 60.0).Lanes |> List.map _.Name

        for name in parts @ (Loudspeakers.placed 6 |> List.map Board.channel) do
            let words = window.GetVisualDescendants().OfType<TextBlock>().First(fun block -> block.Text = name && not (Double.IsNaN(Canvas.GetTop block)))
            let letters = Canvas.GetTop words + words.TextLayout.Baseline - 0.36 * words.FontSize

            let nearest =
                words.GetVisualParent().GetVisualChildren().OfType<Border>()
                    .Where(fun dot -> dot.Width = dot.Height && Canvas.GetLeft dot < Canvas.GetLeft words && Canvas.GetLeft words - Canvas.GetLeft dot < 24.0)
                    .Select(fun dot -> Canvas.GetTop dot + dot.Height / 2.0 - letters |> abs)
                    .Min()

            Assert.True(nearest < 0.75, $"{name}: {nearest}"))

/// <summary>
/// The list of songs opens inside the window, as glass over the script.
/// </summary>
[<Fact>]
let ``the script shows softly through the list of songs`` () =
    let shelf, _ = ShelfTests.inMemory []

    withFiles shelf (answering None Drop) nameless (fun window _ ->
        window.KeyPress(Key.F2, RawInputModifiers.None, PhysicalKey.F2, null)
        settle ()
        let sheet = window.GetVisualDescendants().OfType<Border>() |> Seq.find (fun border -> border.Name = "PopupBorder")
        Assert.NotNull sheet.BackdropEffect
        Assert.True(sheet.Background.Opacity < 1.0)
        let shown = sheet.GetVisualDescendants().OfType<TextBlock>().Select(_.Text) |> List.ofSeq

        for title, _ in Desk.songs do
            Assert.Contains(title, shown))

/// <summary>
/// What is written while a song sounds is given to the player by itself after a pause, and once. Nothing is given while nothing sounds.
/// </summary>
[<Fact>]
let ``what is written while a song sounds is played without a key in the window`` () =
    let played = ref []
    let time = ref 100.0

    let counting tell =
        let player = silent tell

        { player with
            Play =
                fun score ->
                    played := score.Body :: !played
                    player.Play score }

    let later seconds =
        time := !time + seconds
        settle ()

    timedBy (fun () -> !time) counting (fst (ShelfTests.inMemory [])) (answering None Drop) (fun _ -> async { return Overtaken }) (fun window _ ->
        window |> typed "x" |> ignore
        later 2.0
        Assert.Empty !played
        window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
        settle ()
        Assert.Equal<string list>([ "x" ], !played)
        later 2.0
        Assert.Equal<string list>([ "x" ], !played)
        window |> typed "yz" |> ignore
        later 0.3
        Assert.Equal<string list>([ "x" ], !played)
        later 0.3
        Assert.Equal<string list>([ "xyz"; "x" ], !played)
        later 2.0
        Assert.Equal<string list>([ "xyz"; "x" ], !played)
        window.KeyPress(Key.F6, RawInputModifiers.None, PhysicalKey.F6, null)
        window |> typed "w" |> ignore
        later 2.0
        Assert.Equal<string list>([ "xyz"; "x" ], !played))

/// <summary>
/// The reason a script was refused stands in the panel of the script while it was refused, and not once it is given again and heard.
/// </summary>
[<Fact>]
let ``the window says over the script why it was refused`` () =
    let refusing tell =
        { silent tell with
            Play =
                fun score ->
                    match score.Body.Contains "f#5" with
                    | true -> tell (Report.Misread(1, "f#5", "did you mean fs5?"))
                    | false -> () }

    playedBy refusing (fst (ShelfTests.inMemory [])) (answering None Drop) (fun _ -> async { return Overtaken }) (fun window _ ->
        let told () =
            window.GetVisualDescendants().OfType<TextBlock>().Where(fun block -> block.IsEffectivelyVisible && block.Text = "Line 1: did you mean fs5?").Count()

        let editor = window.GetVisualDescendants().OfType<TextEditor>().First()
        editor.Text <- "let tune = \"f#5\""
        window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
        settle ()
        Assert.Equal(1, told ())
        editor.Text <- "let tune = \"fs5\""
        window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
        settle ()
        Assert.Equal(0, told ()))

/// <summary>
/// The script is written in a font the program carries, so it looks the same where that font is not installed.
/// </summary>
[<Fact>]
let ``the script is written in a font the program carries`` () =
    withDesk (fun _ -> async { return Overtaken }) (fun window ->
        let editor = (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<TextEditor>().First()
        let found, face = Typeface editor.FontFamily |> FontManager.Current.TryGetGlyphTypeface
        Assert.True found
        Assert.Equal("D2CodingLigature Nerd Font Mono", face.FamilyName)
        Assert.True(Avalonia.Platform.AssetLoader.Exists(Uri "avares://Fandango.Host/Assets/D2CodingLigatureNerdFontMono-Regular.ttf")))

/// <summary>
/// What a hand told the player, in words.
/// </summary>
/// <param name="held">What it holds.</param>
/// <returns>The words.</returns>
let said held =
    match held with
    | Loudness decibels -> $"fade {float decibels}"
    | Whereabouts spot -> [ spot.Right; spot.Front; spot.Above ] |> List.map (fun metres -> sprintf "%.2f" (Math.Round(metres, 2) + 0.0)) |> String.concat " " |> (+) "place "

/// <summary>
/// Waits until a part of the window has slid to its place, so that what is measured there stays there.
/// </summary>
/// <param name="part">The part.</param>
let private arrived part =
    let still () =
        settle ()

        part
        |> VisualExtensions.GetSelfAndVisualAncestors
        |> Seq.forall (fun above -> above.Opacity = 1.0 && above.RenderTransform |> Option.ofObj |> Option.forall _.Value.IsIdentity)

    SpinWait.SpinUntil(still, 5000) |> Assert.True

/// <summary>
/// A window whose song sounds, with one thing in its script that a hand can hold and a player that finds three notes for it, on a clock the test holds.
/// </summary>
/// <param name="text">The script.</param>
/// <param name="first">The first character of what can be held.</param>
/// <param name="long">How many characters it has.</param>
/// <param name="act">Given the window, its editor, what lets time pass, where the thing stands in the window, and what the player was asked, the newest first.</param>
let private withScript text first long act =
    let time = ref 100.0
    let asked = ref []

    let player tell =
        { Play =
            fun score ->
                asked := score.Body :: !asked
                tell (Report.Began(120.0, 48000, 480000))
          Prepare = ignore
          Carry = ignore
          Reach =
            fun score ->
                asked := "reach " + score.Body :: !asked
                tell (Report.Reached 3)
          Move = fun held -> asked := said held :: !asked
          Stop = ignore
          Close = ignore }

    timedBy (fun () -> !time) player (fst (ShelfTests.inMemory [])) (answering None Drop) (fun _ -> async { return Overtaken }) (fun window _ ->
        let pass seconds =
            time := !time + seconds
            settle ()

        let editor = window.GetVisualDescendants().OfType<TextEditor>().First()
        editor.Text <- text
        editor.TextArea.Focus() |> ignore
        pass 1.0
        let view = editor.TextArea.TextView
        arrived view
        let segment = Document.TextSegment(StartOffset = first, Length = long)
        let number = (Rendering.BackgroundGeometryBuilder.GetRectsForSegment(view, segment)).First()
        let corner = view.TranslatePoint(Point(0.0, 0.0), window).Value
        act window editor pass (number.Translate(Vector(corner.X, corner.Y))) asked)

/// <summary>
/// The same with a volume in the script.
/// </summary>
/// <param name="act">What is done, given the window, its editor, what lets time pass, where the volume is, and what the player was asked, the newest first.</param>
let private withVolume act =
    withScript "let bass = 1 |> Part.volume -7.0<dB>" 28 8 act

/// <summary>
/// The fader that is open over the script of a window.
/// </summary>
/// <param name="window">The window.</param>
/// <returns>What it is called and where it stands, or nothing when none is open.</returns>
let private faderOf window =
    (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<Image>()
    |> Seq.filter (fun image -> image.Source |> Option.ofObj |> Option.isSome)
    |> Seq.map Avalonia.Automation.AutomationProperties.GetName
    |> Seq.tryFind (fun name -> (string name).EndsWith " dB")

/// <summary>
/// Clicks the left button.
/// </summary>
/// <param name="place">Where.</param>
/// <param name="window">The window.</param>
let private clicked place window =
    let window = window |> TopLevel.GetTopLevel
    window.MouseMove(place, RawInputModifiers.None)
    window.MouseDown(place, MouseButton.Left, RawInputModifiers.None)
    window.MouseUp(place, MouseButton.Left, RawInputModifiers.None)

/// <summary>
/// A click on the volume opens it, a click elsewhere closes it, and nothing was written.
/// </summary>
[<Fact>]
let ``a click on a volume opens its fader and a click elsewhere closes it`` () =
    withVolume (fun window editor pass number _ ->
        window |> clicked number.Center
        pass 1.0
        Assert.Equal(Some "bass · volume −7.0 dB", faderOf window)
        window |> clicked (number.Center + Vector(-150.0, 0.0))
        pass 0.1
        Assert.True((faderOf window).IsSome)
        pass 0.3
        Assert.Equal(None, faderOf window)
        Assert.Equal("let bass = 1 |> Part.volume -7.0<dB>", editor.Text))

/// <summary>
/// The thumb is dragged: every move is told to the player, the script is written once, when the button is let go, and one undo takes it back.
/// </summary>
[<Fact>]
let ``a dragged volume is heard as it moves and written when it is let go`` () =
    withVolume (fun window editor pass number asked ->
        window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
        pass 0.1
        window |> clicked number.Center
        pass 1.0
        Assert.Equal("reach let bass = 1 |> Part.volume -1.3203125<dB>", List.head !asked)
        let track = Point(number.Center.X, number.Bottom + 14.0 + 68.0)
        window.MouseMove(track, RawInputModifiers.None)
        window.MouseDown(track, MouseButton.Left, RawInputModifiers.None)
        window.MouseMove(track + Vector(20.0, 0.0), RawInputModifiers.None)
        window.MouseMove(track + Vector(40.0, 0.0), RawInputModifiers.None)
        let moves = !asked |> List.takeWhile _.StartsWith("fade ")
        Assert.True(List.length moves >= 2, $"{!asked}")
        Assert.Equal("let bass = 1 |> Part.volume -7.0<dB>", editor.Text)
        window.MouseUp(track + Vector(40.0, 0.0), MouseButton.Left, RawInputModifiers.None)
        pass 0.1
        let last = (List.head moves).Substring 5 |> float
        let written = editor.Text
        Assert.Equal($"let bass = 1 |> Part.volume {string (decimal last + 0.0m)}<dB>", written)
        Assert.Equal(written, List.head !asked)
        editor.Undo() |> ignore
        Assert.Equal("let bass = 1 |> Part.volume -7.0<dB>", editor.Text))

/// <summary>
/// F3 opens the volume the caret stands on and gives it the keys. Shift moves it finely, Enter writes it, and Escape puts back what was there.
/// </summary>
[<Fact>]
let ``a volume is moved with the keys`` () =
    withVolume (fun window editor pass _ _ ->
        let press key modifiers =
            window.KeyPress(key, modifiers, PhysicalKey.None, null)
            pass 1.0

        editor.CaretOffset <- 30
        press Key.F3 RawInputModifiers.None
        press Key.Right RawInputModifiers.None
        press Key.Right RawInputModifiers.Shift
        Assert.Equal(Some "bass · volume −6.4 dB", faderOf window)
        press Key.Enter RawInputModifiers.None
        Assert.Equal("let bass = 1 |> Part.volume -6.4<dB>", editor.Text)
        press Key.F3 RawInputModifiers.None
        press Key.PageDown RawInputModifiers.None
        Assert.Equal(Some "bass · volume −9.4 dB", faderOf window)
        press Key.Escape RawInputModifiers.None
        Assert.Equal(None, faderOf window)
        Assert.Equal("let bass = 1 |> Part.volume -6.4<dB>", editor.Text))

/// <summary>
/// How the places of a window and those of the editors that open over it are found from one another: the editors stand enlarged.
/// </summary>
/// <param name="sheet">What the editors are drawn on.</param>
/// <param name="window">The window.</param>
/// <returns>What makes the page and the value of a place of the window, and what makes a place of the window of one of the page.</returns>
let private scaled sheet window =
    let sheet = sheet :> Control
    let corner = sheet.TranslatePoint(Point(0.0, 0.0), window |> TopLevel.GetTopLevel).Value
    let near = Slab.enlarged sheet.Bounds.Size

    let grounded number =
        let number = Rect.Parse(string number)

        { Page = sheet.Bounds.Size / near
          Number = Rect((number.X - corner.X) / near, (number.Y - corner.Y) / near, number.Width / near, number.Height / near) }

    let there place = Point.op_Addition (corner, Point.op_Multiply (place, near))
    grounded, there

/// <summary>
/// The names of all that is open over the script of a window.
/// </summary>
/// <param name="window">The window.</param>
/// <returns>The names.</returns>
let private opened window =
    (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<Image>()
    |> Seq.filter (fun image -> image.Source |> Option.ofObj |> Option.isSome)
    |> Seq.map (Avalonia.Automation.AutomationProperties.GetName >> string)
    |> List.ofSeq

/// <summary>
/// What the open editors of a window are drawn on.
/// </summary>
/// <param name="name">Words of the name of the one that is open.</param>
/// <param name="window">The window.</param>
/// <returns>What it is drawn on.</returns>
let private sheetOf name window =
    (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<Image>().First(fun image -> (string (Avalonia.Automation.AutomationProperties.GetName image)).Contains(string name))

/// <summary>
/// The middle of what the open steps of a text have for a finger.
/// </summary>
/// <param name="wanted">What is looked for.</param>
/// <param name="grid">The steps, as they are open.</param>
/// <param name="number">Where the text stands in the window.</param>
/// <param name="window">The window.</param>
/// <returns>The place in the window.</returns>
let private reaching wanted grid number window =
    let window = window |> TopLevel.GetTopLevel
    let sheet = window.GetVisualDescendants().OfType<Image>().First(fun image -> (string (Avalonia.Automation.AutomationProperties.GetName image)).Contains " bar ")
    let grounded, there = window |> scaled sheet
    let number = Rect.Parse(string number)
    let ground = number.WithWidth(min 90.0 number.Width) |> grounded

    let found =
        [ for across in 0..3 .. int ground.Page.Width do
              for down in 0..3 .. int ground.Page.Height do
                  let place = Point(float across, float down)

                  match grid |> Gridplate.touched place ground = Some wanted with
                  | true -> place
                  | false -> () ]

    Point(found |> List.averageBy _.X, found |> List.averageBy _.Y) |> there

/// <summary>
/// A text of hits opens as its steps. A touch writes a hit, a finger that is drawn over the steps writes them all in one, and what repeats can be changed in one place alone.
/// </summary>
[<Fact>]
let ``hits are touched on a grid`` () =
    let line = "let a = \"x . :2 | %\" |> Hits.on hat"

    withScript line 9 9 (fun window editor pass number _ ->
        let open' () = Grid.at editor.Text 9 |> Option.get
        let at wanted grid = window |> reaching (Dabs wanted) grid number
        window |> clicked (number.TopLeft + Vector(4.0, 8.0))
        pass 1.0
        Assert.Contains("a · hits bar 1 of 2", opened window)
        window |> clicked (open' () |> at (Paint(1, 1)))
        pass 1.0
        Assert.Equal(line.Replace("x .", "x x"), editor.Text)
        window |> clicked (open' () |> at (Dab.Alone true))
        pass 1.0
        window |> clicked ({ open' () with Alone = true } |> at (Paint(2, 0)))
        pass 1.0
        Assert.Equal("let a = \"x x . x | x x :2\" |> Hits.on hat", editor.Text)
        window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.Escape, null)
        pass 1.0
        Assert.Equal(line, editor.Text)
        Assert.DoesNotContain("a · hits bar 1 of 2", opened window))

/// <summary>
/// A click between two notes opens the whole text at once, as it does on a tracker page.
/// </summary>
[<Fact>]
let ``a click between two notes opens the whole text`` () =
    withScript "let a = \"a3 . c4      e4\" |> Notes.on pad" 18 2 (fun window _ pass number _ ->
        window |> clicked number.Center
        pass 1.0
        Assert.Contains("a · notes bar 1 of 1", opened window))

/// <summary>
/// The border of the keyboard of a note opens the whole text as a roll. A touch puts a key down, and drawn to the right it is held longer.
/// </summary>
[<Fact>]
let ``the border of the keyboard opens the whole text`` () =
    withScript "let a = \"a3 . c4 .\" |> Notes.on pad" 9 2 (fun window editor pass number _ ->
        window |> clicked number.Center
        pass 1.0
        Assert.Contains("a · note 1 of 4 a3", opened window)
        let grounded, there = window |> scaled (sheetOf " · note " window)
        let plate = number |> grounded |> Keyplate.beside (Key.at editor.Text 9 |> Option.get)
        window |> clicked (Point(plate.Center.X, plate.Bottom - 4.0) |> there)
        pass 1.0
        Assert.Contains("a · notes bar 1 of 1", opened window)
        let text = Rect(number.X, number.Y, 90.0, number.Height)
        let grid = Grid.at editor.Text 9 |> Option.get
        window |> clicked (window |> reaching (Dabs(Dab.Octave 1)) grid text)
        pass 1.0
        let at wanted = window |> reaching (Dabs wanted) (grid |> Grid.dabbed (Dab.Octave 1)) text
        let from, until = at (Dab.Key(1, 64)), at (Dab.Key(3, 64))
        window.MouseMove(from, RawInputModifiers.None)
        window.MouseDown(from, MouseButton.Left, RawInputModifiers.None)
        window.MouseMove(until, RawInputModifiers.None)
        window.MouseUp(until, MouseButton.Left, RawInputModifiers.None)
        pass 1.0
        Assert.Equal("let a = \"a3 e4~~ c4 .\" |> Notes.on pad", editor.Text)
        window.KeyPress(Key.Space, RawInputModifiers.None, PhysicalKey.Space, " ")
        pass 1.0
        Assert.Equal("let a = \"a3 . c4 .\" |> Notes.on pad", editor.Text))

/// <summary>
/// The numbers of a filter open as its curve, whose point moves both of them, and one gesture is one step to undo.
/// </summary>
[<Fact>]
let ``a filter is led by its curve`` () =
    let line = "let a = saw |> Filter.lowPassAt 200.0<Hz> (Q 1.0)"

    withScript line (line.IndexOf "200.0") 5 (fun window editor pass number _ ->
        window |> clicked number.Center
        pass 1.0
        Assert.Contains("a · filter 200.0 Hz · Q 1", opened window)
        let grounded, there = window |> scaled (sheetOf " · filter " window)
        let whole = line.Substring(line.IndexOf "Filter")
        let left = number.X - number.Width * float (line.IndexOf "200.0" - line.IndexOf "Filter") / 5.0
        let first = Rect(left, number.Y, min 90.0 (number.Width * float whole.Length / 5.0), number.Height)
        let plate = first |> grounded |> Curveplate.beside
        let at (across, up) = Point(plate.X + 24.0 + 336.0 * across, plate.Y + 56.0 + 142.0 * (1.0 - up)) |> there
        let from, until = at (1.0 / 3.0, 0.5), at (2.0 / 3.0, 0.75)
        window.MouseMove(from, RawInputModifiers.None)
        window.MouseDown(from, MouseButton.Left, RawInputModifiers.None)
        window.MouseMove(until, RawInputModifiers.LeftMouseButton)
        pass 0.1
        Assert.Equal(line, editor.Text)
        window.MouseUp(until, MouseButton.Left, RawInputModifiers.None)
        pass 0.1
        Assert.Equal("let a = saw |> Filter.lowPassAt 2000.0<Hz> (Q 7.9)", editor.Text)
        window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.Escape, null)
        pass 1.0
        Assert.Equal(line, editor.Text))

/// <summary>
/// An even spread opens as a ring: a finger on its rim turns it, its pads change the hits, and the script is written once the finger lifts.
/// </summary>
[<Fact>]
let ``an even spread is turned by its ring`` () =
    let line = "let a = hat |> Hits.evenly 5<hit> 16<step>"

    withScript line (line.IndexOf "evenly") 6 (fun window editor pass number _ ->
        window |> clicked number.Center
        pass 1.0
        Assert.Contains("a · even spread 5 on 16", opened window)
        let grounded, there = window |> scaled (sheetOf " · even spread " window)
        let whole = line.Substring(line.IndexOf "Hits")
        let left = number.X - number.Width * 5.0 / 6.0
        let first = Rect(left, number.Y, min 90.0 (number.Width * float whole.Length / 6.0), number.Height)
        let plate = first |> grounded |> Ringplate.beside
        let at across down = Point(plate.X + across, plate.Y + down) |> there
        let from, until = at 116.0 62.0, at 190.0 136.0
        window.MouseMove(from, RawInputModifiers.None)
        window.MouseDown(from, MouseButton.Left, RawInputModifiers.None)
        window.MouseMove(until, RawInputModifiers.LeftMouseButton)
        pass 0.1
        Assert.Equal(line, editor.Text)
        window.MouseUp(until, MouseButton.Left, RawInputModifiers.None)
        pass 0.1
        Assert.Equal(line + " |> Part.turn 4<step>", editor.Text)
        window |> clicked (at 345.0 102.0)
        pass 0.1
        Assert.Equal("let a = hat |> Hits.evenly 6<hit> 16<step> |> Part.turn 4<step>", editor.Text)
        window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.Escape, null)
        pass 1.0
        Assert.Equal(line, editor.Text))

/// <summary>
/// The sections of a song open as blocks: one is carried to another place, played twice with a pad, and Escape writes the order back.
/// </summary>
[<Fact>]
let ``a section is carried to another place`` () =
    let script =
        "let song = [ Dawn; Noon; Dusk ] |> List.map play |> Song.inOrder 120.0<bpm>\nlet play part =\n    match part with\n    | Dawn -> [ a ] |> Bars.together 8<bar>\n    | Noon -> [ b ] |> Bars.together 8<bar>\n    | Dusk -> [ a; b ] |> Bars.together 8<bar>"

    let list = "[ Dawn; Noon; Dusk ]"

    withScript script (script.IndexOf "Dawn") 4 (fun window editor pass number _ ->
        window |> clicked number.Center
        pass 1.0
        Assert.Contains("order of the sections Dawn · bars 1 to 8", opened window)
        let grounded, there = window |> scaled (sheetOf "order of the sections" window)
        let letter = number.Width / 4.0
        let ground = Rect(number.X - 2.0 * letter, number.Y, min 90.0 (letter * float list.Length), number.Height) |> grounded
        let suite = script.IndexOf "Dawn" |> Fandango.Scene.Suite.at script |> Option.get
        let plate = suite |> Suiteplate.beside ground
        let at across down = Point(plate.X + across, plate.Y + down) |> there
        let room = plate.Width - 36.0
        let from, until = at (18.0 + room / 6.0) 90.0, at (18.0 + 5.0 * room / 6.0) 90.0
        window.MouseMove(from, RawInputModifiers.None)
        window.MouseDown(from, MouseButton.Left, RawInputModifiers.None)
        window.MouseMove(until, RawInputModifiers.LeftMouseButton)
        pass 0.1
        Assert.Equal(script, editor.Text)
        window.MouseUp(until, MouseButton.Left, RawInputModifiers.None)
        pass 0.5
        Assert.Equal(script.Replace(list, "[ Noon; Dusk; Dawn ]"), editor.Text)
        window |> clicked (at 130.0 142.0)
        pass 0.5
        Assert.Equal(script.Replace(list, "[ Noon; Dusk; Dawn; Dawn ]"), editor.Text)
        window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.Escape, null)
        pass 1.0
        Assert.Equal(script, editor.Text))

/// <summary>
/// A number of bars opens as a row of steps: a click on a step writes it at once, and the keys go from step to step.
/// </summary>
[<Fact>]
let ``bars are picked from a row of steps`` () =
    withScript "let a = tune |> Bars.together 4<bar>" 30 6 (fun window editor pass number _ ->
        window |> clicked number.Center
        pass 1.0
        Assert.Contains("a · together 4 bars", opened window)
        let grounded, there = window |> scaled (sheetOf " · together " window)
        let plate = number |> grounded |> Faceplate.beside
        window |> clicked (Point(plate.Right - 36.0, plate.Y + 68.0) |> there)
        pass 1.0
        Assert.Equal("let a = tune |> Bars.together 64<bar>", editor.Text)
        window.KeyPress(Key.Left, RawInputModifiers.None, PhysicalKey.ArrowLeft, null)
        pass 1.0
        Assert.Equal("let a = tune |> Bars.together 48<bar>", editor.Text))

/// <summary>
/// A tempo opens as a dial. Its beat is tapped on the pad or with T, and the tempo is written and stays open.
/// </summary>
[<Fact>]
let ``a tempo is turned and tapped`` () =
    withScript "let a = [ b ] |> Song.inOrder 138.0<bpm>" 30 10 (fun window editor pass number _ ->
        window |> clicked number.Center
        pass 1.0
        Assert.Contains("a · tempo 138.0 bpm", opened window)

        let grounded, there = window |> scaled (sheetOf " · tempo " window)
        let plate = number |> grounded |> Dialplate.beside

        for _ in 1..3 do
            window |> clicked (Point(plate.X + 242.0, plate.Y + 118.0) |> there)
            pass 0.6

        Assert.Equal("let a = [ b ] |> Song.inOrder 100.0<bpm>", editor.Text)
        pass 3.0

        for _ in 1..4 do
            window.KeyPress(Key.T, RawInputModifiers.None, PhysicalKey.T, "t")
            pass 0.5

        Assert.Equal("let a = [ b ] |> Song.inOrder 120.0<bpm>", editor.Text)
        window.KeyPress(Key.Up, RawInputModifiers.None, PhysicalKey.ArrowUp, null)
        pass 0.5
        Assert.Contains("a · tempo 125.0 bpm", opened window))

/// <summary>
/// Writing in the script closes the fader, and what is written stays.
/// </summary>
[<Fact>]
let ``typing closes the fader`` () =
    withVolume (fun window editor pass number _ ->
        window |> clicked number.Center
        pass 1.0
        editor.CaretOffset <- String.length editor.Text
        window |> typed " " |> ignore
        pass 1.0
        Assert.Equal(None, faderOf window)
        Assert.Equal("let bass = 1 |> Part.volume -7.0<dB> ", editor.Text))

/// <summary>
/// The fader goes with its number when the script is scrolled, and closes when the number leaves the window.
/// </summary>
[<Fact>]
let ``a scrolled script takes its open fader along`` () =
    withVolume (fun window editor pass number _ ->
        editor.Text <- editor.Text + String.replicate 90 "\n"
        pass 1.0
        window |> clicked number.Center
        pass 1.0
        let area = editor.GetVisualDescendants().OfType<ScrollViewer>().First()
        area.Offset <- area.Offset.WithY 8.0
        pass 0.1
        Assert.Equal(8.0, editor.VerticalOffset)
        Assert.Equal(Some "bass · volume −7.0 dB", faderOf window)
        area.Offset <- area.Offset.WithY 400.0
        pass 0.1
        Assert.Equal(None, faderOf window))

/// <summary>
/// A song that begins brings its notes into view, but not while a fader is held open: the number would leave the hand.
/// </summary>
[<Fact>]
let ``the script does not follow the song under an open fader`` () =
    withVolume (fun window editor pass number _ ->
        editor.Text <- editor.Text + String.replicate 90 "\n" + "[ [ bass ] |> Bars.together 1<bar> ]"
        pass 1.0
        window |> clicked number.Center
        pass 1.0
        window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)

        for _ in 1..10 do
            pass 0.2

        Assert.Equal(0.0, editor.VerticalOffset)
        Assert.Equal(Some "bass · volume −7.0 dB", faderOf window))

/// <summary>
/// A window whose song sounds, with a text of notes in its script, on a clock the test holds.
/// </summary>
/// <param name="act">Given the window, its editor, what lets time pass, the place of a note in the window by its first character, and the scripts that were played, the newest first.</param>
let private withNotes act =
    let time = ref 100.0
    let played = ref []

    let player tell =
        { Play =
            fun score ->
                played := score.Body :: !played
                tell (Report.Began(120.0, 48000, 480000))
          Prepare = ignore
          Carry = ignore
          Reach = ignore
          Move = ignore
          Stop = ignore
          Close = ignore }

    timedBy (fun () -> !time) player (fst (ShelfTests.inMemory [])) (answering None Drop) (fun _ -> async { return Overtaken }) (fun window _ ->
        let pass seconds =
            time := !time + seconds
            settle ()

        let editor = window.GetVisualDescendants().OfType<TextEditor>().First()
        editor.Text <- "let bass = \"a1 . c2 e2\" |> Notes.on Synths.tightBass"
        editor.TextArea.Focus() |> ignore
        pass 1.0
        let view = editor.TextArea.TextView
        arrived view

        let note from =
            let number = (Rendering.BackgroundGeometryBuilder.GetRectsForSegment(view, Document.TextSegment(StartOffset = from, Length = 2))).First()
            let corner = view.TranslatePoint(Point(0.0, 0.0), window).Value
            number.Translate(Vector(corner.X, corner.Y))

        window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
        pass 0.1
        act window editor pass note played)

/// <summary>
/// The keyboard that is open over the script of a window.
/// </summary>
/// <param name="window">The window.</param>
/// <returns>What it is called and the note that is down, or nothing when none is open.</returns>
let private keyboardOf window =
    (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<Image>()
    |> Seq.filter (fun image -> image.Source |> Option.ofObj |> Option.isSome)
    |> Seq.map Avalonia.Automation.AutomationProperties.GetName
    |> Seq.tryFind (fun name -> (string name).Contains " · note " || (string name).Contains " · row ")

/// <summary>
/// A click on a note opens the keyboard. A click on a key writes the note and gives the script to the player, and one undo takes it back.
/// </summary>
[<Fact>]
let ``a note is chosen on the keyboard that opens over it`` () =
    withNotes (fun window editor pass note played ->
        window |> clicked (note 12).Center
        pass 1.0
        Assert.Equal(Some "bass · note 1 of 4 a1", keyboardOf window)
        let before = List.length !played
        let grounded, there = window |> scaled (sheetOf " · note " window)
        let plate = note 12 |> grounded |> Keyplate.beside (Key.at editor.Text 12 |> Option.get)
        let left, foot = plate.X, plate.Y + 136.0
        window |> clicked (Point(left + 24.0 + 24.0 * 0.5, foot) |> there)
        pass 0.1
        Assert.Equal("let bass = \"c1 . c2 e2\" |> Notes.on Synths.tightBass", editor.Text)
        Assert.Equal(Some "bass · note 1 of 4 c1", keyboardOf window)
        Assert.Equal(before + 1, List.length !played)
        Assert.Equal(editor.Text, List.head !played)
        window |> clicked (Point(left + 24.0 + 71.0 + 30.0, foot + 28.0) |> there)
        pass 0.1
        Assert.Equal("let bass = \"c1! . c2 e2\" |> Notes.on Synths.tightBass", editor.Text)
        editor.Undo() |> ignore
        editor.Undo() |> ignore
        Assert.Equal("let bass = \"a1 . c2 e2\" |> Notes.on Synths.tightBass", editor.Text))

/// <summary>
/// A click on a note of a tracker page opens the same keyboard, which writes the note as wide as it was. It has no accent there.
/// </summary>
[<Fact>]
let ``a note of a tracker page is chosen on the keyboard`` () =
    withNotes (fun window editor pass note played ->
        let page = "let page =\n    [ (b_3, pl, v51, ___), (hit, ki, ___, ___)\n      (___, __, ___, ___), (hit, __, ___, ___) ]\n    |> Tracker.rows 4<row/beat>"
        editor.Text <- page
        pass 1.0
        window |> clicked (note (page.IndexOf "b_3")).Center
        pass 1.0
        Assert.Equal(Some "page · row 1 of 2 b_3", keyboardOf window)
        let before = List.length !played
        editor.TextArea.Focus() |> ignore
        window.KeyPress(Key.F3, RawInputModifiers.None, PhysicalKey.F3, null)
        window.KeyPress(Key.Right, RawInputModifiers.None, PhysicalKey.None, null)
        pass 1.0
        Assert.Equal(page.Replace("b_3", "c_4"), editor.Text)
        Assert.Equal((before + 1, editor.Text), (List.length !played, List.head !played))
        (window |> TopLevel.GetTopLevel).KeyTextInput "!"
        pass 0.1
        Assert.Equal(page.Replace("b_3", "c_4"), editor.Text)
        (window |> TopLevel.GetTopLevel).KeyTextInput "."
        pass 0.1
        Assert.Equal(page.Replace("(b_3, pl, v51, ___)", "(off, pl, ___, ___)"), editor.Text)
        window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.None, null)
        pass 1.0
        Assert.Equal(page, editor.Text)
        window |> clicked (note (page.IndexOf "(___" + 1)).Center
        pass 1.0
        Assert.Equal(Some "page · row 2 of 2 empty", keyboardOf window)
        window |> clicked (note (page.IndexOf "let page")).Center
        pass 1.0
        Assert.Equal(None, keyboardOf window))

let private rows =
    "let pl = Synths.brightPluck |> Tracker.voice\nlet page =\n    [ (b_3, pl, v51, ___), (hit, pl, ___, ___)\n      (___, __, ___, ___), (hit, __, ___, ___)\n      (d_4, __, v20, ___), (___, __, ___, ___) ]\n    |> Tracker.rows 4<row/beat>"

/// <summary>
/// Runs a test on a window whose script is a page of a tracker.
/// </summary>
/// <param name="act">The test: the window, the editor, how to let time go by, where some words of the page are, how to touch what the rows show, and what was played.</param>
let private withRows act =
    withNotes (fun window editor pass note played ->
        editor.Text <- rows
        pass 1.0
        let sheet () = window.GetVisualDescendants().OfType<Image>().First(fun image -> (string (Avalonia.Automation.AutomationProperties.GetName image)).Contains " · row ")

        let touch reach =
            let sheet = sheet ()
            let near = Slab.enlarged sheet.Bounds.Size
            let _, there = window |> scaled sheet
            let roll = Roll.at editor.Text (editor.Text.IndexOf "(b_3" |> max (editor.Text.IndexOf "[ (" + 2)) |> Option.get
            let row = System.Text.RegularExpressions.Regex.Match(keyboardOf window |> Option.get, "row (\\d+)").Groups[1].Value |> int
            let column, row = snd reach, row - 1
            let open' = roll |> Roll.poked (Poke.Go(row, fst column, snd column))
            let page = sheet.Bounds.Size / near

            let place =
                Seq.allPairs (seq { 0.0 .. 6.0 .. page.Height }) (seq { 0.0 .. 6.0 .. page.Width })
                |> Seq.map (fun (down, across) -> Point(across, down))
                |> Seq.find (fun place -> (open' |> Rollplate.touched place page) = Some(fst reach))

            window |> clicked (there place)
            pass 1.0

        act window editor pass (fun words -> note (editor.Text.IndexOf(string words))) touch played)

/// <summary>
/// The border of the keyboard of a tracker note opens the whole row, and so does F3 a second time.
/// </summary>
[<Fact>]
let ``the border of the keyboard opens the whole row`` () =
    withRows (fun window editor pass note _ _ ->
        window |> clicked (note "b_3").Center
        pass 1.0
        Assert.Equal(Some "page · row 1 of 3 b_3", keyboardOf window)
        let grounded, there = window |> scaled (sheetOf " · row " window)
        let plate = note "b_3" |> grounded |> Keyplate.beside (Key.at editor.Text (editor.Text.IndexOf "b_3") |> Option.get)
        window |> clicked (Point(plate.X + 5.0, plate.Y + 90.0) |> there)
        pass 1.0
        Assert.Equal(Some "page · row 1 of 3 b3", keyboardOf window)
        window.KeyPress(Key.Down, RawInputModifiers.None, PhysicalKey.None, null)
        pass 0.1
        Assert.Equal(Some "page · row 2 of 3 empty", keyboardOf window)
        window.KeyPress(Key.Enter, RawInputModifiers.None, PhysicalKey.None, null)
        pass 1.0
        Assert.Equal(None, keyboardOf window)
        editor.TextArea.Focus() |> ignore
        editor.CaretOffset <- editor.Text.IndexOf "d_4"
        window.KeyPress(Key.F3, RawInputModifiers.None, PhysicalKey.F3, null)
        pass 1.0
        Assert.Equal(Some "page · row 3 of 3 d_4", keyboardOf window)
        window.KeyPress(Key.F3, RawInputModifiers.None, PhysicalKey.F3, null)
        pass 1.0
        Assert.Equal(Some "page · row 3 of 3 d4", keyboardOf window)
        Assert.Equal(rows, editor.Text))

/// <summary>
/// A click between two notes, on another column or between two lines opens the row without the keyboard before it. A click outside the page opens nothing.
/// </summary>
[<Fact>]
let ``a click beside a note opens the row`` () =
    withRows (fun window editor pass note _ _ ->
        let opens place name =
            window |> clicked place
            pass 1.0
            Assert.Equal(name, keyboardOf window)
            window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.None, null)
            pass 1.0

        opens (note "v51").Center (Some "page · row 1 of 3 v51")
        opens (note "pl, v51").Center (Some "page · row 1 of 3 pl")
        opens (note "hit, __").Center (Some "page · row 2 of 3 hit")
        opens ((note "), (hit, pl").BottomRight + Vector(0.0, -2.0)) (Some "page · row 1 of 3 b3")
        opens (note "|> Tracker.rows").Center None
        Assert.Equal(rows, editor.Text))

/// <summary>
/// With fingers alone a note is taken away with its cross, had back with the arrow in its place, ended with Off, and the editor is closed with the cross in its corner.
/// </summary>
[<Fact>]
let ``a row is changed by touch alone`` () =
    withRows (fun window editor pass note touch played ->
        window |> clicked (note "v51").Center
        pass 1.0
        let before = List.length !played
        touch (Does(Poke.Remove 0), (0, Slot.Volume))
        Assert.Equal(rows.Replace("(b_3, pl, v51, ___)", "(___, pl, ___, ___)"), editor.Text)
        Assert.Equal((before + 1, editor.Text), (List.length !played, List.head !played))
        window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.None, null)
        pass 1.0
        Assert.Equal(rows, editor.Text)
        window |> clicked (note "b_3").Center
        pass 1.0
        window.KeyPress(Key.F3, RawInputModifiers.None, PhysicalKey.F3, null)
        window.KeyPress(Key.F3, RawInputModifiers.None, PhysicalKey.F3, null)
        pass 1.0
        touch (Does Poke.Off, (0, Slot.Pitch))
        Assert.Equal(rows.Replace("(b_3, pl, v51, ___)", "(off, pl, ___, ___)"), editor.Text)
        touch (Does(Poke.Press 60), (0, Slot.Pitch))
        Assert.Equal(rows.Replace("(b_3, pl, v51, ___)", "(c_4, pl, ___, ___)"), editor.Text)
        touch (Undoes, (0, Slot.Pitch))
        Assert.Equal(rows, editor.Text)
        let grounded, there = window |> scaled (sheetOf " · row " window)
        let plate = Roll.at editor.Text (editor.Text.IndexOf "(b_3") |> Option.get |> Rollplate.beside (grounded (note "b_3")).Page
        window |> clicked ((plate.Size |> Slab.shutting Slab.corner).Center + Vector(plate.X, plate.Y) |> there)
        pass 1.0
        Assert.Equal(None, keyboardOf window))

/// <summary>
/// The button that closes an editor stands where the system has it: at the right on Windows and Linux, at the left elsewhere.
/// </summary>
[<Fact>]
let ``an editor is closed in the corner where its system closes windows`` () =
    let size = Size(348.0, 116.0)
    let left, right = size |> Slab.shutting Corner.Left, size |> Slab.shutting Corner.Right
    Assert.Equal(14.0, left.X)
    Assert.Equal(14.0, size.Width - right.Right)
    Assert.Equal(left.Size, right.Size)

    let expected =
        match OperatingSystem.IsWindows() || OperatingSystem.IsLinux() with
        | true -> Corner.Right
        | false -> Corner.Left

    Assert.Equal(expected, Slab.corner)

/// <summary>
/// How small the smallest thing on a page is that a finger can touch.
/// </summary>
/// <param name="page">How large the page is.</param>
/// <param name="touched">What is touched at a place.</param>
/// <returns>The shorter side of it.</returns>
let private pressed page touched =
    let page = Rect(size = page)
    let step = 2.0

    let found =
        [ for across in 0.0 .. step .. page.Width do
              for down in 0.0 .. step .. page.Height do
                  match touched (Point(across, down)) with
                  | Some touch -> touch, (across, down)
                  | None -> () ]
        |> List.groupBy fst

    Assert.True(List.length found > 5)

    found
    |> List.map (fun (_, places) ->
        let across, down = places |> List.map snd |> List.unzip
        step + min (List.max across - List.min across) (List.max down - List.min down))
    |> List.min

/// <summary>
/// Everything that is pressed on an editor is large enough for a finger in a window of the usual size, and nothing falls off the page in the smallest one.
/// </summary>
[<Fact>]
let ``everything on an editor can be pressed with a finger`` () =
    let middle = Size(1148.0, 602.0)
    let near = Slab.enlarged middle
    let ground = { Page = middle / near; Number = Rect(100.0, 30.0, 40.0, 12.0) }
    let held take text word = (string text).IndexOf(string word) |> take text |> Option.get
    let page = "[ (a_1, pl, v51, ___), (hit, ki, ___, ___)\n  (c_2, __, ___, ___), (___, __, ___, ___)\n  (___, __, ___, ___), (hit, __, ___, ___) ]\n|> Tracker.rows 4<row/beat>"
    let hits = held Grid.at "let a = \"x . :8 | %\" |> Hits.on hat" "x"
    let notes = held Grid.at "let a = \"a2 . :8 | %\" |> Notes.on bass" ". :8"
    let roll = held Roll.at page "c_2"

    let suite =
        held Fandango.Scene.Suite.at "let song = [ Dawn; Noon ] |> List.map play |> Song.inOrder 120.0<bpm>\nlet play part =\n    match part with\n    | Dawn -> [ a ] |> Bars.together 8<bar>\n    | Noon -> [ b ] |> Bars.together 8<bar>" "Dawn"

    let ring = held Ring.at "let a = hat |> Hits.evenly 5<hit> 16<step>" "evenly"
    let rack = held Rack.at ("let a = b" + String.replicate 30 " |> Part.volume -7.0<dB>") "a"

    let steady touch =
        match touch with
        | Does(Poke.Press _ | Poke.Volume _) -> false
        | _ -> true

    let turned touch =
        match touch with
        | Twist.Rim _ -> false
        | _ -> true

    for size in
        [ (fun place -> hits |> Gridplate.touched place ground) |> pressed ground.Page
          (fun place -> roll |> Rollplate.touched place ground.Page |> Option.filter steady) |> pressed ground.Page
          (fun place -> suite |> Suiteplate.touched place ground) |> pressed ground.Page
          (fun place -> rack |> Rackplate.touched place ground) |> pressed ground.Page
          (fun place -> ring |> Ringplate.touched place ground |> Option.filter turned) |> pressed ground.Page ] do
        Assert.True(near * size >= 36.0, $"{near * size}")

    let keys = (fun place -> notes |> Gridplate.touched place ground) |> pressed ground.Page
    Assert.True(near * keys >= 22.0, $"{near * keys}")

    let small = Size(848.0, 382.0)
    let least = small / Slab.enlarged small
    let whole = Rect(size = least)
    let ground = { Page = least; Number = Rect(100.0, 30.0, 40.0, 12.0) }

    for plate in [ hits |> Gridplate.beside ground; notes |> Gridplate.beside ground; roll |> Rollplate.beside least; rack |> Rackplate.beside ground; Domeplate.beside ground ] do
        Assert.True(whole.Contains plate, $"{plate} in {whole}")

/// <summary>
/// The name of a sound opens all its numbers as dials. One that is drawn upwards is written when it is let go, and Escape puts back every one of them.
/// </summary>
[<Fact>]
let ``the dials of a sound are turned by a finger`` () =
    let line = "let squelch = saw |> Filter.lowPassAt 200.0<Hz> (Q 1.0) |> Synth.level 0.3"

    withScript line 4 7 (fun window editor pass number _ ->
        window |> clicked number.Center
        pass 1.0
        Assert.Contains("squelch · all its numbers cutoff 200.0 Hz", opened window)
        let grounded, there = window |> scaled (sheetOf " · all its numbers " window)
        let ground = grounded number
        let rack = Rack.at line 5 |> Option.get

        let places =
            [ for across in 0.0 .. 4.0 .. ground.Page.Width do
                  for down in 0.0 .. 4.0 .. ground.Page.Height do
                      match rack |> Rackplate.touched (Point(across, down)) ground with
                      | Some(Turn.Dial 2) -> Point(across, down)
                      | Some _
                      | None -> () ]

        let from = Point(places |> List.averageBy _.X, places |> List.averageBy _.Y)
        let until = from + Vector(0.0, -30.0) |> there
        window.MouseMove(there from, RawInputModifiers.None)
        window.MouseDown(there from, MouseButton.Left, RawInputModifiers.None)
        window.MouseMove(until, RawInputModifiers.LeftMouseButton)
        pass 0.1
        Assert.Equal(line, editor.Text)
        window.MouseUp(until, MouseButton.Left, RawInputModifiers.None)
        pass 0.1
        Assert.Equal(line.Replace("level 0.3", "level 0.5"), editor.Text)
        Assert.Contains("squelch · all its numbers level 0.5", opened window)
        window.KeyPress(Key.Down, RawInputModifiers.None, PhysicalKey.ArrowDown, null)
        window.KeyPress(Key.Right, RawInputModifiers.Shift, PhysicalKey.ArrowRight, null)
        pass 0.1
        Assert.Contains("lowPassAt 202.0<Hz>", editor.Text)
        window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.Escape, null)
        pass 1.0
        Assert.Equal(line, editor.Text))

/// <summary>
/// The sliders that stand in the script of a window, by what they say.
/// </summary>
/// <param name="window">The window.</param>
/// <returns>Each slider with its words.</returns>
let private slidersOf window =
    (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<Image>()
    |> Seq.map (fun image -> string (Avalonia.Automation.AutomationProperties.GetName image), image)
    |> Seq.filter (fun (name, _) -> name.StartsWith "slider ")
    |> List.ofSeq

/// <summary>
/// The pin on a fader keeps its slider in the script, right after the number. A finger draws it, the script is written when it is lifted, and the pin takes it away again.
/// </summary>
[<Fact>]
let ``a slider is kept in the line of its number`` () =
    let line = "let squelch = saw |> Synth.level 0.3 |> Sound.lasting 0.5<s>"

    withScript line (line.IndexOf "0.3") 3 (fun window editor pass number _ ->
        let place () =
            let from = AvaloniaEdit.Rendering.BackgroundGeometryBuilder.GetRectsForSegment(editor.TextArea.TextView, AvaloniaEdit.Document.TextSegment(StartOffset = line.IndexOf "0.3", Length = 3)).First()
            editor.TextArea.TextView.TranslatePoint(from.Center, window).Value

        window |> clicked number.Center
        pass 1.0
        let grounded, there = window |> scaled (sheetOf "squelch · level" window)
        let plate = Rect(number.X, number.Y, min 90.0 number.Width, number.Height) |> grounded |> Faceplate.beside
        let tack = (plate.Size |> Slab.tack 0).Center
        window |> clicked (Point(plate.X + tack.X, plate.Y + tack.Y) |> there)
        pass 1.0
        window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.Escape, null)
        pass 1.0
        Assert.Equal(line, editor.Text)
        let name, slider = slidersOf window |> List.exactlyOne
        Assert.Equal("slider squelch · level 0.3", name)
        let corner = slider.TranslatePoint(Point(0.0, 0.0), window).Value
        Assert.InRange(corner.X - (place ()).X, 0.0, 40.0)
        let at share = corner + Vector(15.0 + share * (Slider.size.Width - 30.0), 20.0)
        window.MouseMove(at 0.3, RawInputModifiers.None)
        window.MouseDown(at 0.3, MouseButton.Left, RawInputModifiers.None)
        window.MouseMove(at 0.8, RawInputModifiers.LeftMouseButton)
        pass 0.1
        Assert.Equal(line, editor.Text)
        Assert.Equal("slider squelch · level 0.8", slidersOf window |> List.exactlyOne |> fst)
        window.MouseUp(at 0.8, MouseButton.Left, RawInputModifiers.None)
        pass 0.1
        Assert.Equal(line.Replace("0.3", "0.8"), editor.Text)
        Assert.Equal("slider squelch · level 0.8", slidersOf window |> List.exactlyOne |> fst)
        editor.Undo() |> ignore
        pass 0.1
        Assert.Equal(line, editor.Text)
        editor.Document.Insert(0, "let first = 1\n")
        pass 0.1
        Assert.Equal("slider squelch · level 0.3", slidersOf window |> List.exactlyOne |> fst)
        editor.Document.Remove(0, 14)
        pass 0.1
        editor.TextArea.Focus() |> ignore
        editor.CaretOffset <- line.IndexOf "0.3" + 1
        window.KeyPress(Key.F3, RawInputModifiers.None, PhysicalKey.F3, null)
        pass 1.0
        window.KeyPress(Key.K, RawInputModifiers.None, PhysicalKey.K, "k")
        pass 1.0
        Assert.Empty(slidersOf window)
        Assert.Equal(line, editor.Text))

/// <summary>
/// Every editor there is has the button that closes it, and a touch of it closes the editor and writes nothing.
/// </summary>
[<Fact>]
let ``every editor is closed by its cross`` () =
    let held take text word = (string text).IndexOf(string word) |> take text |> Option.get

    let editors =
        [ "let bass = 1 |> Part.volume -7.0<dB>", "-7.0<dB>", (fun _ _ ground -> Faceplate.beside ground)
          "let a = [ b ] |> Song.inOrder 138.0<bpm>", "138.0<bpm>", (fun _ _ ground -> Dialplate.beside ground)
          "let a = \"a3 . c4 .\" |> Notes.on pad", "c4", (fun text word ground -> ground |> Keyplate.beside (held Key.at text word))
          "let a = \"x . x .\" |> Hits.on hat", "x .", (fun text word ground -> held Grid.at text word |> Gridplate.beside ground)
          "let a = 1 |> Part.at Place.near", "Place.near", (fun _ _ ground -> Domeplate.beside ground)
          "let a = saw |> Filter.lowPassAt 200.0<Hz> (Q 1.0)", "Filter.lowPassAt 200.0<Hz> (Q 1.0)", (fun _ _ ground -> Curveplate.beside ground)
          "let a = hat |> Hits.evenly 5<hit> 16<step>", "evenly", (fun _ _ ground -> Ringplate.beside ground)
          "let a = tune |> Bars.together 4<bar>", "4<bar>", (fun _ _ ground -> Faceplate.beside ground)
          "let squelch = saw |> Filter.lowPassAt 200.0<Hz> (Q 1.0) |> Synth.level 0.3", "squelch", (fun text word ground -> held Rack.at text word |> Rackplate.beside ground)
          "let song = [ Dawn; Noon; Dusk ] |> List.map play |> Song.inOrder 120.0<bpm>\nlet play part =\n    match part with\n    | Dawn -> [ a ] |> Bars.together 8<bar>\n    | Noon -> [ b ] |> Bars.together 8<bar>\n    | Dusk -> [ a; b ] |> Bars.together 8<bar>", "Dawn", (fun text word ground -> held Fandango.Scene.Suite.at text word |> Suiteplate.beside ground) ]

    for text, word, beside in editors do
        withScript text (text.IndexOf(string word)) (String.length word) (fun window editor pass number _ ->
            let opened () =
                (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<Image>()
                |> Seq.filter (fun image -> image.Source |> Option.ofObj |> Option.isSome && image.Stretch = Stretch.None)
                |> List.ofSeq

            Assert.Empty(opened ())
            window |> clicked (Point(number.X + 6.0, number.Center.Y))
            pass 1.0
            let sheet = (opened () |> List.exactlyOne).GetVisualAncestors().OfType<Panel>().First()
            let grounded, there = window |> scaled sheet
            let plate = Rect(number.X, number.Y, min 90.0 number.Width, number.Height) |> grounded |> beside text word
            let cross = (plate.Size |> Slab.shutting Slab.corner).Center
            window |> clicked (Point(plate.X + cross.X, plate.Y + cross.Y) |> there)
            pass 1.0
            Assert.True(List.isEmpty (opened ()), $"still open: {word}")
            Assert.Equal(text, editor.Text))

/// <summary>
/// The letters of the computer play notes into the page and go down it. They never reach the script as letters.
/// </summary>
[<Fact>]
let ``letters are keys of the piano in an open row`` () =
    withRows (fun window editor pass _ _ _ ->
        editor.TextArea.Focus() |> ignore
        editor.CaretOffset <- editor.Text.IndexOf "b_3"
        window.KeyPress(Key.F3, RawInputModifiers.None, PhysicalKey.F3, null)
        window.KeyPress(Key.F3, RawInputModifiers.None, PhysicalKey.F3, null)
        pass 1.0
        let lowest = (Roll.at rows (rows.IndexOf "b_3") |> Option.get).Lowest
        window.KeyPress(Key.Z, RawInputModifiers.None, PhysicalKey.Z, "z")
        window.KeyPress(Key.C, RawInputModifiers.None, PhysicalKey.C, "c")
        pass 0.1
        Assert.Equal(rows.Replace("(b_3", $"(c_{lowest}").Replace("(___, __, ___, ___), (hit, __", $"(e_{lowest}, __, ___, ___), (hit, __"), editor.Text)
        Assert.Equal(Some "page · row 3 of 3 d4", keyboardOf window)
        (window |> TopLevel.GetTopLevel).KeyTextInput "k"
        window.KeyPress(Key.Delete, RawInputModifiers.None, PhysicalKey.None, null)
        pass 0.1
        Assert.Contains("(___, __, ___, ___), (___, __, ___, ___) ]", editor.Text)
        window.KeyPress(Key.Tab, RawInputModifiers.None, PhysicalKey.None, null)
        (window |> TopLevel.GetTopLevel).KeyTextInput "."
        pass 0.1
        Assert.Contains("(___, __, ___, ___), (off, __, ___, ___) ]", editor.Text)
        window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.None, null)
        pass 1.0
        Assert.Equal(rows, editor.Text))

/// <summary>
/// A finger on the rows pushes the page and changes nothing in it.
/// </summary>
[<Fact>]
let ``a finger pushes the page up`` () =
    withRows (fun window editor pass note _ _ ->
        window |> clicked (note "v51").Center
        pass 1.0
        let grounded, there = window |> scaled (sheetOf " · row " window)
        let roll = Roll.at rows (rows.IndexOf "v51") |> Option.get
        let plate = roll |> Rollplate.beside (grounded (note "v51")).Page
        let from = Point(plate.Center.X, plate.Y + 180.0) |> there
        let until = Point(plate.Center.X, plate.Y + 180.0 - 2.0 * Rollplate.each) |> there
        window.MouseDown(from, MouseButton.Left, RawInputModifiers.None)
        window.MouseMove(until, RawInputModifiers.None)
        window.MouseUp(until, MouseButton.Left, RawInputModifiers.None)
        pass 1.0
        Assert.Equal(Some "page · row 3 of 3 v20", keyboardOf window)
        Assert.Equal(rows, editor.Text))

/// <summary>
/// The list of words that is open where the caret stands goes away when a keyboard opens there, and does not come back over it.
/// </summary>
[<Fact>]
let ``no list of words is open with the keyboard`` () =
    withNotes (fun window editor pass _ _ ->
        editor.CaretOffset <- 13
        window.KeyPress(Key.F4, RawInputModifiers.None, PhysicalKey.F4, null)
        System.Threading.SpinWait.SpinUntil((fun () -> settle (); texts window |> List.contains "Tab takes it, Esc closes"), 5000) |> Assert.True
        window.KeyPress(Key.F3, RawInputModifiers.None, PhysicalKey.F3, null)
        pass 1.0
        System.Threading.SpinWait.SpinUntil((fun () -> settle (); false), 400) |> ignore
        Assert.True((keyboardOf window).IsSome)
        Assert.DoesNotContain("Tab takes it, Esc closes", texts window))

/// <summary>
/// With F3 the arrows choose the note, its signs set its marks, and Escape puts back what was there.
/// </summary>
[<Fact>]
let ``a note is chosen with the keys`` () =
    withNotes (fun window editor pass _ _ ->
        let press key =
            window.KeyPress(key, RawInputModifiers.None, PhysicalKey.None, null)
            pass 1.0

        let sign letter =
            (window |> TopLevel.GetTopLevel).KeyTextInput letter
            pass 0.1

        let says notes = Assert.Equal($"let bass = \"{notes}\" |> Notes.on Synths.tightBass", editor.Text)
        editor.CaretOffset <- 13
        press Key.F3
        press Key.Right
        says "as1 . c2 e2"
        press Key.Up
        says "as2 . c2 e2"
        sign "!"
        sign "~"
        says "as2!~ . c2 e2"
        sign "."
        says ". . c2 e2"
        Assert.Equal(Some "bass · note 1 of 4 rest", keyboardOf window)
        press Key.Escape
        says "a1 . c2 e2"
        Assert.Equal(None, keyboardOf window)
        sign "!"
        Assert.Contains("!", editor.Text))

/// <summary>
/// A letter typed while the keyboard is open goes into the script and closes the keyboard.
/// </summary>
[<Fact>]
let ``typing closes the keyboard`` () =
    withNotes (fun window editor pass note _ ->
        window |> clicked (note 17).Center
        pass 1.0
        Assert.Equal(Some "bass · note 3 of 4 c2", keyboardOf window)
        window |> typed "x" |> ignore
        pass 1.0
        Assert.Equal(None, keyboardOf window)
        Assert.Contains("x", editor.Text))

/// <summary>
/// The keyboard never lies over the note it was opened from, wherever that stands.
/// </summary>
[<Fact>]
let ``the keyboard never lies over its note`` () =
    for key in [ Key.at "\"a1 c2\"" 1; Key.at "[ (a_1, pl, v51, ___), (hit, ki, ___, ___) ]" 4 ] |> List.map Option.get do
        for down in 0.0 .. 20.0 .. 580.0 do
            for across in 0.0 .. 50.0 .. 550.0 do
                let note = Rect(across, down, 16.0, 19.0)
                let plate = { Page = Size(600.0, 600.0); Number = note } |> Keyplate.beside key
                Assert.False(plate.Intersects note, $"{note} {plate}")
                Assert.True(Rect(0.0, 0.0, 600.0, 600.0).Contains plate, $"{note} {plate}")

/// <summary>
/// The shader of the glass is one Skia accepts, and its plate never covers the number it was opened from, wherever that stands.
/// </summary>
[<Fact>]
let ``the glass can be made and never lies over its number`` () =
    Assert.Equal(None, Glass.refused ())

    for down in 0.0 .. 20.0 .. 580.0 do
        for across in 0.0 .. 50.0 .. 550.0 do
            let number = Rect(across, down, 56.0, 19.0)
            let plate = { Page = Size(600.0, 600.0); Number = number } |> Faceplate.beside
            Assert.False(plate.Intersects number, $"{number} {plate}")
            Assert.True(Rect(0.0, 0.0, 600.0, 600.0).Contains plate, $"{number} {plate}")

/// <summary>
/// The name of the dome that is open over the script of a window.
/// </summary>
/// <param name="window">The window.</param>
/// <returns>What it is called and where the sound stands, or nothing when none is open.</returns>
let private domeOf window =
    (window |> TopLevel.GetTopLevel).GetVisualDescendants().OfType<Image>()
    |> Seq.filter (fun image -> image.Source |> Option.ofObj |> Option.isSome)
    |> Seq.map Avalonia.Automation.AutomationProperties.GetName
    |> Seq.tryFind (fun name -> (string name).Contains " · place ")

/// <summary>
/// The place of a part, open over the script of a window in which its song sounds.
/// </summary>
/// <param name="act">What is done, given the window, its editor, what lets time pass, where a place put somewhere stands on the dome of the first one, and what the player was asked, the newest first.</param>
let private withPlace act =
    let text = "let bass = 1 |> Part.at Place.near"

    withScript text 24 10 (fun window editor pass number asked ->
        window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
        pass 0.1
        window |> clicked number.Center
        pass 1.0
        let sheet = window.GetVisualDescendants().OfType<Image>().First(fun image -> (string (Avalonia.Automation.AutomationProperties.GetName image)).Contains " · place ").GetVisualAncestors().OfType<Panel>().First()
        let grounded, there = window |> scaled sheet
        let ground = grounded number

        let standing change =
            let sound, shadow, handle = Perch.at text 26 |> Option.get |> change |> Domeplate.standing ground
            there sound, there shadow, there handle

        act window editor pass standing asked)

/// <summary>
/// A place put at a spot.
/// </summary>
/// <param name="right">How far to the right.</param>
/// <param name="front">How far in front.</param>
/// <param name="above">How high.</param>
/// <param name="perch">The place.</param>
/// <returns>The place.</returns>
let private put (right, front, above) perch =
    { perch with Perch.Stands = { Right = right; Front = front; Above = above } }

/// <summary>
/// A sound is dragged over the floor: every move is told to the player, the script is written once, when the button is let go, and Escape puts it back.
/// </summary>
[<Fact>]
let ``a place is led over the floor, heard as it moves, and written when it is let go`` () =
    withPlace (fun window editor pass standing asked ->
        Assert.Equal(Some "bass · place near", domeOf window)
        Assert.Equal("reach let bass = 1 |> Part.at (Place.at 211.0390625<degree> 7.3203125<metre>)", List.head !asked)
        let before = List.length !asked
        let from, _, _ = standing id
        let until, _, _ = standing (put (1.5, 0.0, 0.0))
        window.MouseMove(from, RawInputModifiers.None)
        window.MouseDown(from, MouseButton.Left, RawInputModifiers.None)
        pass 0.1
        Assert.Equal(before, List.length !asked)
        window.MouseMove(until, RawInputModifiers.LeftMouseButton)
        pass 0.1
        Assert.Equal("place 1.50 0.00 0.00", List.head !asked)
        Assert.Equal("let bass = 1 |> Part.at Place.near", editor.Text)
        window.MouseUp(until, MouseButton.Left, RawInputModifiers.None)
        pass 0.1
        Assert.Equal("let bass = 1 |> Part.at (Place.at 90.0<degree> 1.5<metre>)", editor.Text)
        let _, _, after = standing (put (1.5, 0.0, 1.0))
        let _, _, handle = standing (put (1.5, 0.0, 0.0))
        window.MouseMove(handle, RawInputModifiers.None)
        window.MouseDown(handle, MouseButton.Left, RawInputModifiers.None)
        window.MouseMove(after, RawInputModifiers.LeftMouseButton)
        pass 0.1
        Assert.Equal("place 1.50 0.00 1.00", List.head !asked)
        window.MouseUp(after, MouseButton.Left, RawInputModifiers.None)
        pass 0.1
        window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.Escape, null)
        pass 1.0
        Assert.Equal(None, domeOf window)
        Assert.Equal("let bass = 1 |> Part.at Place.near", editor.Text))

/// <summary>
/// In a way every other place stands on the dome with its number: it is taken with a touch, led like any other, and what was written before it stays.
/// </summary>
[<Fact>]
let ``the places of a path are led one after the other`` () =
    let text = "let bass = 1 |> Part.path (Path.line Place.far Place.near 4<bar>)"

    withScript text (text.IndexOf "Place.far") 9 (fun window editor pass number _ ->
        window |> clicked number.Center
        pass 1.0
        Assert.Equal(Some "bass · place far", domeOf window)
        let sheet = window.GetVisualDescendants().OfType<Image>().First(fun image -> (string (Avalonia.Automation.AutomationProperties.GetName image)).Contains " · place ").GetVisualAncestors().OfType<Panel>().First()
        let grounded, there = window |> scaled sheet
        let ground = grounded number

        let standing change =
            let sound, _, _ = Perch.at text (text.IndexOf "Place.near") |> Option.get |> change |> Domeplate.standing ground
            there sound

        let from, until = standing id, standing (put (1.5, 0.0, 0.0))
        window.MouseMove(from, RawInputModifiers.None)
        window.MouseDown(from, MouseButton.Left, RawInputModifiers.None)
        pass 0.1
        Assert.Equal(Some "bass · place near", domeOf window)
        window.MouseMove(until, RawInputModifiers.LeftMouseButton)
        window.MouseUp(until, MouseButton.Left, RawInputModifiers.None)
        pass 0.1
        Assert.Equal("let bass = 1 |> Part.path (Path.line Place.far (Place.at 90.0<degree> 1.5<metre>) 4<bar>)", editor.Text))

/// <summary>
/// The handle over the sound lifts it and leaves it over its place of the floor.
/// </summary>
[<Fact>]
let ``a place is lifted by the handle over it`` () =
    withPlace (fun window editor pass standing asked ->
        let _, _, from = standing id
        let _, _, until = standing (put (0.0, 1.0, 1.0))
        window.MouseMove(from, RawInputModifiers.None)
        window.MouseDown(from, MouseButton.Left, RawInputModifiers.None)
        window.MouseMove(until, RawInputModifiers.LeftMouseButton)
        pass 0.1
        Assert.Equal("place 0.00 1.00 1.00", List.head !asked)
        window.MouseUp(until, MouseButton.Left, RawInputModifiers.None)
        pass 0.1
        Assert.Equal("let bass = 1 |> Part.at (Place.near |> Place.raised 1.0<metre>)", editor.Text))

/// <summary>
/// The arrows lead a sound over the floor, the keys for a page lift it, Tab turns the room and moves nothing, and Enter writes.
/// </summary>
[<Fact>]
let ``a place is moved with the keys`` () =
    withPlace (fun window editor pass standing asked ->
        let press key =
            window.KeyPress(key, RawInputModifiers.None, PhysicalKey.None, null)
            pass 0.1

        press Key.F3
        press Key.PageUp
        Assert.Equal("place 0.00 1.00 0.10", List.head !asked)
        press Key.Down
        Assert.Equal("place 0.00 0.90 0.10", List.head !asked)
        let told = List.length !asked
        press Key.Tab
        pass 1.0
        Assert.True((domeOf window).IsSome)
        let above, _, _ = standing (Perch.turned >> put (-1.0, 0.0, 0.1))
        window.MouseMove(above, RawInputModifiers.None)
        Assert.Equal(told + 1, List.length !asked)
        press Key.Enter
        pass 1.0
        Assert.Equal(None, domeOf window)
        Assert.Equal("let bass = 1 |> Part.at (Place.at 0.0<degree> 0.9<metre> |> Place.raised 0.1<metre>)", editor.Text))

/// <summary>
/// The list called Notation changes how notes are shown, in the script and in the editors, and the script itself stays in English.
/// </summary>
[<Fact>]
let ``the script and the keyboard follow the list of notations`` () =
    withNotes (fun window editor pass note _ ->
        let text = "let a = \"c4 . cs4 e4\" |> Notes.on pad"
        editor.Text <- text
        pass 1.0
        let notations = window |> listOf true
        Assert.Equal<string list>(Notation.all |> List.map Notation.title, notations.ItemsSource.Cast<string>() |> List.ofSeq)
        Assert.Equal(0, notations.SelectedIndex)
        let wide () = (note (text.IndexOf "Notes.on")).X
        let before = wide ()

        for index, shown in [ 1, "do♯4"; 2, "re4"; 3, "嬰ハ4"; 4, "♯1"; 5, "دو\u200E♯4"; 0, "cs4" ] do
            notations.SelectedIndex <- index
            pass 1.0
            Assert.Equal(text, editor.Text)
            window |> clicked (note (text.IndexOf "Notes.on")).Center
            window |> clicked (note (text.IndexOf "cs4")).Center
            pass 1.0
            Assert.Equal(Some $"a · note 3 of 4 {shown}", keyboardOf window)
            window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.None, null)
            pass 1.0
            Assert.Equal(text, editor.Text)

            match index with
            | 1 -> Assert.True(wide () > before)
            | 0 -> Assert.Equal(before, wide ())
            | _ -> ()

        notations.SelectedIndex <- 1
        pass 1.0
        editor.CaretOffset <- text.IndexOf "cs4" + 3
        editor.TextArea.Focus() |> ignore
        window.KeyPress(Key.Back, RawInputModifiers.None, PhysicalKey.Backspace, null)
        pass 1.0
        Assert.Equal(text.Remove(text.IndexOf "cs4", 3), editor.Text))
