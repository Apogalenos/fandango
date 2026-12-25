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
      Carry = ignore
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
                |> Panels.desk { Ask = ask; Close = ignore } { Recall = (fun () -> Habits.none); Keep = ignore } shelf (fun _ -> dialogs) playerFor clock (fun tell -> tell 200)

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

        window.GetVisualDescendants().OfType<ComboBox>().First().SelectedIndex <- 1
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
/// Typing the beginning of a name and pressing Tab writes the name.
/// </summary>
[<Fact>]
let ``typing the start of a name and pressing Tab writes the name`` () =
    withDesk (fun _ -> async { return Offered [ "A0"; "Compare"; "Part"; "Song" ] }) (fun window ->
        let editor = window |> typed "Par"
        SpinWait.SpinUntil((fun () -> settle (); false), 200) |> ignore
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
        SpinWait.SpinUntil((fun () -> settle (); false), 300) |> ignore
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
        window.GetVisualDescendants().OfType<ComboBox>().First().SelectedIndex <- 1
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
        window.GetVisualDescendants().OfType<ComboBox>().First().SelectedIndex <- 1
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
        let songs = window.GetVisualDescendants().OfType<ComboBox>().First()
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
        let songs = window.GetVisualDescendants().OfType<ComboBox>().First()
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
        window.GetVisualDescendants().OfType<ComboBox>().First().SelectedIndex <- 1
        settle ()
        Assert.False(closing (fun () -> failwith "It closed."))
        settle ()
        Assert.Equal(-1, window.GetVisualDescendants().OfType<ComboBox>().First().SelectedIndex)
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
        window.GetVisualDescendants().OfType<ComboBox>().First().SelectedIndex <- 1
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
        let songs = window.GetVisualDescendants().OfType<ComboBox>().First()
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
/// While a song is made ready, the window shows a turning sign, a bar and the share that is done, and they go when it sounds.
/// </summary>
[<Fact>]
let ``the window shows how far a song is while it loads`` () =
    let shelf, _ = ShelfTests.inMemory []
    let telling = ref ignore

    let slow tell =
        telling := tell

        { Play = fun _ -> tell (Report.Ready(1, 2))
          Carry = ignore
          Stop = ignore
          Close = ignore }

    playedBy slow shelf (answering None Drop) nameless (fun window _ ->
        let bar = window.GetVisualDescendants().OfType<ProgressBar>().First()
        let sign = window.GetVisualDescendants().OfType<Avalonia.Controls.Shapes.Path>() |> Seq.find (fun path -> path.StrokeThickness = 2.5)
        Assert.Equal(0.0, bar.Opacity)
        Assert.False sign.IsVisible
        window.GetVisualDescendants().OfType<ComboBox>().First().SelectedIndex <- 1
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
/// Fonia is named with its logo in the middle of the bottom of the window.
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
        Assert.True(corner.Y > window.Bounds.Height - 50.0))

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
          Carry = ignore
          Stop = ignore
          Close = ignore }

    playedBy loud shelf (answering None Drop) nameless (fun window _ ->
        window.GetVisualDescendants().OfType<ComboBox>().First().SelectedIndex <- 1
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
        window.GetVisualDescendants().OfType<ComboBox>().First().SelectedIndex <- 1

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
