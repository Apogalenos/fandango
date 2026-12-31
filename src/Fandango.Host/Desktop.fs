namespace Fandango.Host

open System
open Avalonia
open Avalonia.Animation
open Avalonia.Animation.Easings
open Avalonia.Controls
open Avalonia.Controls.ApplicationLifetimes
open Avalonia.Controls.Primitives
open Avalonia.Controls.Shapes
open Avalonia.FuncUI
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Markup.Xaml
open Avalonia.Media
open Avalonia.Media.Transformation
open Avalonia.Platform
open Avalonia.Platform.Storage
open Avalonia.Styling
open Avalonia.Threading
open Avalonia.VisualTree
open AvaloniaEdit
open AvaloniaEdit.Document
open AvaloniaEdit.Editing
open AvaloniaEdit.Rendering
open AvaloniaEdit.TextMate
open Dock.Avalonia.Controls
open Dock.Model.Avalonia
open Dock.Model.Core
open TextMateSharp.Grammars
open Fandango.Scene

module private Walking =

    let steps = ref []

    /// <summary>
    /// Remembers the holes still to walk, as offsets in the document.
    /// </summary>
    /// <param name="rest">The holes, each a start and an end.</param>
    let remember rest = steps := rest

module Panels =

    /// <summary>
    /// A colour that lets some of what is behind it through.
    /// </summary>
    /// <param name="share">How much of the colour is left, from nought to one.</param>
    /// <param name="ink">The colour.</param>
    /// <returns>The brush.</returns>
    let private glazed share ink =
        SolidColorBrush(Color.Parse(string ink), share).ToImmutable() :> IBrush

    /// <summary>
    /// Whether the system lets what is behind the window show through it.
    /// </summary>
    /// <param name="inside">What the window holds.</param>
    /// <returns>Whether it does; false before the window is there.</returns>
    let private seeThrough inside =
        match TopLevel.GetTopLevel inside with
        | null -> false
        | top -> top.ActualTransparencyLevel <> WindowTransparencyLevel.None

    /// <summary>
    /// How dense a panel of glass must be for its words to be read.
    /// </summary>
    /// <param name="inside">What the window holds.</param>
    /// <returns>The share of its own colour, from nought to one.</returns>
    let private density inside =
        match seeThrough inside with
        | true -> 0.78
        | false -> 0.45

    /// <summary>
    /// Makes a panel of glass: what is drawn behind it in the window shows through it, blurred.
    /// </summary>
    /// <param name="tone">The colours.</param>
    /// <param name="density">How much of the panel's own colour is left, from nought to one.</param>
    /// <param name="panel">The panel.</param>
    /// <remarks>
    /// Over a window that is itself see-through the sharp letters stay under the blurred ones, so the panel is denser there.
    /// What is behind is read again at each drawing: a kept picture of it comes out flat on the graphics card of a Mac.
    /// </remarks>
    let private glass tone density panel =
        let panel = panel :> Border
        panel.Background <- glazed density tone.Panel
        panel.BackdropEffect <- BlurEffect(Radius = 9.0)
        panel.BackdropEffectCache <- VolatileBackdropEffectCache()
        panel.BorderBrush <- Page.paint tone.Line

    let private lettering =
        "avares://Fandango.Host/Assets#D2CodingLigature Nerd Font Mono, Menlo, Consolas, DejaVu Sans Mono, monospace"

    /// <summary>
    /// The list of what may be written next, one row under another.
    /// </summary>
    /// <param name="tone">The colours.</param>
    /// <param name="density">How dense the glass is, from nought to one.</param>
    /// <param name="take">Takes the row at a place, from nought.</param>
    /// <param name="menu">The menu.</param>
    /// <returns>The list.</returns>
    let private listed tone density take menu =
        let rows = StackPanel()

        let hint =
            match menu.Sure with
            | true -> "Tab or Enter takes it, Esc closes"
            | false -> "Tab takes it, Esc closes"

        let first = menu.Chosen - 7 |> max 0

        for index, (row, chosen) in menu |> Menu.seen 8 |> List.indexed do
            let words = TextBlock(Text = row.Shown, TextTrimming = TextTrimming.CharacterEllipsis, FontSize = 13.0)
            words.FontFamily <- FontFamily.Parse lettering
            words.Foreground <- Page.paint tone.Ink
            let line = Border(Child = words, Padding = Thickness(10.0, 4.0), CornerRadius = CornerRadius 5.0)

            line.Background <-
                match chosen with
                | true -> glazed 0.7 tone.Line
                | false -> Brushes.Transparent

            line.PointerPressed.Add(fun pressed ->
                pressed.Handled <- true
                take (first + index))

            rows.Children.Add line

        rows.Children.Add(TextBlock(Text = hint, FontSize = 11.0, Margin = Thickness(10.0, 4.0, 10.0, 3.0), Foreground = Page.paint tone.Quiet))
        let held = Border(Child = rows, Padding = Thickness 4.0, CornerRadius = CornerRadius 8.0, BorderThickness = Thickness 1.0)
        held |> glass tone density
        held.BoxShadow <- BoxShadows.Parse "0 6 18 0 #40000000"
        held.MaxWidth <- 460.0
        held

    /// <summary>
    /// The editor of the script.
    /// </summary>
    /// <param name="names">Where names come from.</param>
    /// <param name="busy">Whether something else is open over the script, so that the list stays closed.</param>
    /// <param name="opens">Tells the lines the song needs above it.</param>
    /// <param name="learnt">Tells what the guesses are made from.</param>
    /// <param name="tell">Shows a sentence in the window, or clears it.</param>
    /// <param name="notation">Tells by which names notes are shown.</param>
    /// <param name="text">The text the sheet opens with.</param>
    /// <returns>The editor, what it stands in with the list over it, and a way to close the list before the text is replaced.</returns>
    /// <remarks>The list opens by itself once the caret has rested for a quarter of a second, and at once after a letter.</remarks>
    let private editor names busy opens learnt tell notation text =
        let held = TextEditor()
        held.Text <- text
        held.ShowLineNumbers <- true
        held.FontFamily <- FontFamily.Parse lettering
        held.FontSize <- 14.0
        held.Padding <- Thickness(6.0, 10.0, 10.0, 0.0)
        held.Background <- Brushes.Transparent
        held.Options.LineHeightFactor <- 1.2
        held.TextArea.TextView.ElementGenerators.Add(held |> Engraving.names notation)
        held.TextArea.SelectionCornerRadius <- 4.0

        let fresh () =
            let chosen =
                match held.ActualThemeVariant = ThemeVariant.Light with
                | true -> ThemeName.LightPlus
                | false -> ThemeName.DarkPlus

            let options = RegistryOptions chosen
            let installed = held.InstallTextMate options
            installed.SetGrammar(options.GetScopeByLanguageId "fsharp")
            installed

        let colouring = ref (fresh ())

        held.ActualThemeVariantChanged.Add(fun _ ->
            (!colouring).Dispose()
            colouring := fresh ())

        let menu = ref None
        let found = ref None
        let lacking = ref false
        let over = Canvas(ClipToBounds = true)
        let host = Panel()
        host.Children.Add held
        host.Children.Add over
        let screen = Dispatcher.UIThread
        let resting = DispatcherTimer(Interval = TimeSpan.FromMilliseconds 250.0)
        let now () = { Moment.Text = held.Text; Caret = held.CaretOffset }

        let tone () =
            match held.ActualThemeVariant = ThemeVariant.Light with
            | true -> Page.light
            | false -> Page.dark

        let rec show () =
            over.Children.Clear()

            match !menu with
            | None -> ()
            | Some open' ->
                let view = held.TextArea.TextView
                view.EnsureVisualLines()
                let caret = held.TextArea.Caret.CalculateCaretRectangle()

                match view.TranslatePoint(Point(caret.X - view.ScrollOffset.X, caret.Y - view.ScrollOffset.Y), over) |> Option.ofNullable with
                | None -> ()
                | Some place ->
                    let ghost = TextBlock(Text = (open' |> Menu.ghost (now ()) |> Notation.told (notation ())), FontFamily = held.FontFamily, FontSize = held.FontSize)
                    ghost.Foreground <- Page.paint (tone ()).Quiet
                    ghost.Opacity <- 0.75
                    ghost.IsHitTestVisible <- false
                    ghost.LineHeight <- caret.Height
                    Canvas.SetLeft(ghost, place.X)
                    Canvas.SetTop(ghost, place.Y)
                    over.Children.Add ghost
                    let list = open' |> Menu.told (notation ()) |> listed (tone ()) (density held) (fun index -> take { open' with Chosen = index })
                    list.Measure(Size(460.0, 600.0))
                    let below = place.Y + caret.Height + 4.0

                    let top =
                        match below + list.DesiredSize.Height <= over.Bounds.Height with
                        | true -> below
                        | false -> place.Y - list.DesiredSize.Height - 4.0 |> max 0.0

                    Canvas.SetLeft(list, min place.X (over.Bounds.Width - list.DesiredSize.Width - 8.0) |> max 0.0)
                    Canvas.SetTop(list, top)
                    over.Children.Add list

        and dismiss () =
            resting.Stop()
            menu := None
            show ()

        and prompt wished =
            resting.Stop()
            let next = now () |> Menu.prompted (learnt ()) wished !found
            menu := next.Menu
            show ()

            match next.Asking with
            | None -> ()
            | Some start ->
                let question = { Opens = opens (); Text = held.Text; Offset = held.CaretOffset }

                async {
                    let! answer = names.Ask question

                    screen.Post(fun () ->
                        match answer with
                        | Overtaken -> ()
                        | Unavailable reason ->
                            lacking := true
                            tell reason
                        | Offered given ->
                            if !lacking then tell ""
                            lacking := false
                            found := Some { Start = start; Names = given }

                            match held.CaretOffset - Completion.typed held.Text held.CaretOffset = start && not (busy ()), !menu with
                            | true, Some { Sure = true }
                            | false, _ -> ()
                            | true, _ -> prompt wished)
                }
                |> Async.Start

        and take open' =
            let row = open'.Rows[open'.Chosen]
            let start = max 0 (held.CaretOffset - row.Dropped)
            let area = held.TextArea
            area.Document.Replace(start, held.CaretOffset - start + row.Past, row.Written)
            area.Caret.Offset <- start + String.length row.Written
            area.Focus() |> ignore

            match row.Holes with
            | hole :: rest ->
                let from = start + hole.At
                let until = from + String.length hole.Text
                area.Caret.Offset <- until
                area.Selection <- Selection.Create(area, from, until)

                Walking.remember (
                    rest
                    |> List.map (fun later -> start + later.At, start + later.At + String.length later.Text)
                )

                dismiss ()
            | [] ->
                Walking.remember []
                prompt false
                area.Caret.BringCaretToView()

        resting.Tick.Add(fun _ ->
            resting.Stop()

            match held.TextArea.IsKeyboardFocusWithin && held.TextArea.Selection.IsEmpty && not (busy ()) with
            | true -> prompt false
            | false -> ())

        let rest () =
            dismiss ()

            match held.TextArea.IsKeyboardFocusWithin with
            | true -> resting.Start()
            | false -> ()

        held.ActualThemeVariantChanged.Add(fun _ -> show ())
        held.TextArea.Caret.PositionChanged.Add(fun _ -> rest ())
        held.TextArea.GotFocus.Add(fun _ -> resting.Start())
        held.TextArea.LostFocus.Add(fun _ -> dismiss ())
        held.TextArea.TextView.ScrollOffsetChanged.Add(fun _ -> show ())

        held.TextArea.TextEntered.Add(fun entered ->
            match entered.Text with
            | null -> ()
            | _ ->
                match Completion.typed held.Text held.CaretOffset with
                | 0 -> found := None
                | _ -> ()

                prompt false)

        let pressed key =
            let key = key :> KeyEventArgs

            let act =
                match key.Key, !menu, !Walking.steps with
                | Key.F4, _, _ -> Some(fun () -> prompt true)
                | Key.Space, _, _ when
                    key.KeyModifiers = KeyModifiers.Control
                    || key.KeyModifiers = KeyModifiers.Alt
                    || key.KeyModifiers = KeyModifiers.Meta
                    ->
                    Some(fun () -> prompt true)
                | Key.Tab, Some open', _ when key.KeyModifiers = KeyModifiers.None -> Some(fun () -> take open')
                | Key.Enter, Some({ Sure = true } as open'), _ -> Some(fun () -> take open')
                | Key.Escape, Some _, _ -> Some dismiss
                | (Key.Down | Key.Up), Some({ Keyed = true } as open'), _ ->
                    let steps =
                        match key.Key with
                        | Key.Up -> -1
                        | _ -> 1

                    Some(fun () ->
                        menu := Some(open' |> Menu.step steps)
                        show ())
                | Key.Tab, None, (from, until) :: later ->
                    Some(fun () ->
                        held.TextArea.Caret.Offset <- until
                        held.TextArea.Selection <- Selection.Create(held.TextArea, from, until)
                        Walking.steps := later)
                | _ -> None

            act
            |> Option.iter (fun act ->
                key.Handled <- true
                act ())

        held.TextArea.AddHandler(InputElement.KeyDownEvent, EventHandler<KeyEventArgs>(fun _ key -> pressed key), Avalonia.Interactivity.RoutingStrategies.Tunnel)
        held, host, dismiss

    /// <summary>
    /// The script in a dock of its own, where a section can open beside it later.
    /// </summary>
    /// <param name="script">The editor of the script.</param>
    /// <returns>The dock.</returns>
    let private docked script =
        let factory = Factory()
        let sheet = Dock.Model.Avalonia.Controls.Document()
        sheet.Id <- "script"
        sheet.Title <- Desk.arrangementTitle
        sheet.CanClose <- false
        sheet.CanFloat <- false
        sheet.Content <- Func<IServiceProvider, obj>(fun _ -> box script)
        let sheets = factory.CreateDocumentDock()
        sheets.Id <- "sheets"
        sheets.VisibleDockables <- factory.CreateList<IDockable>(sheet :> IDockable)
        sheets.ActiveDockable <- sheet
        let root = factory.CreateRootDock()
        root.Id <- "root"
        root.VisibleDockables <- factory.CreateList<IDockable>(sheets :> IDockable)
        root.ActiveDockable <- sheets
        factory.InitLayout root
        let dock = DockControl()
        dock.Factory <- factory
        dock.Layout <- root
        dock.InitializeFactory <- true
        dock.InitializeLayout <- true
        dock

    /// <summary>
    /// Lets a control come into view: it rises a little and fades in.
    /// </summary>
    /// <param name="after">How long it waits, in milliseconds.</param>
    /// <param name="control">The control.</param>
    let private arrive after control =
        let control = control :> Control
        control.Transitions <- null
        control.Opacity <- 0.0
        control.RenderTransform <- TransformOperations.Parse "translateY(14px)"

        let easing = CubicEaseOut()
        let delay = TimeSpan.FromMilliseconds(float after)
        let lasting = TimeSpan.FromMilliseconds 420.0

        Dispatcher.UIThread.Post(
            (fun () ->
                let transitions = Transitions()
                transitions.Add(DoubleTransition(Property = Visual.OpacityProperty, Duration = lasting, Delay = delay, Easing = easing))

                transitions.Add(
                    TransformOperationsTransition(
                        Property = Visual.RenderTransformProperty,
                        Duration = lasting,
                        Delay = delay,
                        Easing = easing
                    )
                )

                control.Transitions <- transitions
                control.Opacity <- 1.0
                control.RenderTransform <- TransformOperations.Parse "translateY(0px)"),
            DispatcherPriority.Background
        )

    /// <summary>
    /// The change of a ground from one theme's colour to the other's.
    /// </summary>
    /// <param name="property">The property that holds the colour.</param>
    /// <returns>The transition.</returns>
    let private blending property =
        BrushTransition(Property = property, Duration = TimeSpan.FromMilliseconds 300.0)

    /// <summary>
    /// A panel with room round what it holds.
    /// </summary>
    /// <param name="padding">The room.</param>
    /// <param name="content">What it holds.</param>
    /// <returns>The panel.</returns>
    let private card padding content =
        let held = Border(CornerRadius = CornerRadius 12.0, BorderThickness = Thickness 1.0, ClipToBounds = true)
        held.Padding <- padding
        held.Child <- content
        held

    /// <summary>
    /// Scrolls an editor up or down.
    /// </summary>
    /// <param name="down">How far from the top, in points.</param>
    /// <param name="editor">The editor.</param>
    /// <remarks>The editor's own verbs for this do nothing in AvaloniaEdit 12.0.0, so its scroll area is told.</remarks>
    let private scrolled down editor =
        (editor :> TextEditor).GetVisualDescendants()
        |> Seq.choose (function
            | :? ScrollViewer as area -> Some area
            | _ -> None)
        |> Seq.tryHead
        |> Option.iter (fun area -> area.Offset <- area.Offset.WithY down)

    /// <summary>
    /// Where the letters of a piece of the script stand, as high as the letters are even in a line that a slider makes higher.
    /// </summary>
    /// <param name="segment">The piece.</param>
    /// <param name="view">The text as it is laid out.</param>
    /// <returns>One rectangle for each line it is on.</returns>
    let private lettersOf segment view =
        let view = view :> TextView

        [ for place in BackgroundGeometryBuilder.GetRectsForSegment(view, segment) do
              let middle = place.Center.Y + view.VerticalOffset

              match view.GetVisualLineFromVisualTop middle |> Option.ofObj with
              | None -> place
              | Some line ->
                  let top = line.GetTextLineVisualYPosition(line.GetTextLineByVisualYPosition middle, VisualYPosition.TextTop)
                  Rect(place.X, top - view.VerticalOffset, place.Width, view.DefaultLineHeight) ]

    /// <summary>
    /// What marks the script: a word that could not be read, and while it sounds a band behind the section that is playing, filled as far as the song is through
    /// it, and a soft shape of the part's colour behind each sign that sounds, that swells as the note is struck and fades as it ends.
    /// </summary>
    /// <param name="lit">The sections and the signs to mark, asked for whenever the text is drawn, with the colours of the theme.</param>
    /// <returns>The marker.</returns>
    let private marker lit =
        { new IBackgroundRenderer with
            /// <summary>
            /// Where the marks lie: behind the letters.
            /// </summary>
            /// <returns>The layer.</returns>
            member _.Layer = KnownLayer.Background

            /// <summary>
            /// Draws the marks.
            /// </summary>
            /// <param name="view">The text as it is laid out.</param>
            /// <param name="drawing">What is drawn on.</param>
            member _.Draw(view, drawing) =
                let tone, sections, signs, wrong, volume = lit ()
                let live = Color.Parse(string tone.Live)

                for section in sections do
                    let segment = TextSegment(StartOffset = section.FirstSign, Length = section.Signs)
                    let lines = view |> lettersOf segment
                    let reached = section.Gone * (lines |> List.sumBy _.Width)
                    let befores = lines |> List.scan (fun before line -> before + line.Width) 0.0
                    let brush strength = Avalonia.Media.Immutable.ImmutableSolidColorBrush(live, strength * section.Strength)

                    for before, line in List.zip (befores |> List.truncate (List.length lines)) lines do
                        let filled = reached - before |> max 0.0 |> min line.Width
                        drawing.DrawRectangle(brush 0.1, null, line.Inflate(Thickness(4.0, 1.0)), 5.0, 5.0)
                        drawing.DrawRectangle(brush 0.14, null, Rect(line.X, line.Y, filled, line.Height).Inflate(Thickness(4.0, 1.0)), 5.0, 5.0)
                        drawing.DrawRectangle(brush 0.9, null, Rect(line.X, line.Bottom - 1.0, filled, 2.0), 1.0, 1.0)

                for sign in signs do
                    let segment = TextSegment(StartOffset = sign.From, Length = sign.Count)
                    let colour = Color.Parse(string (Page.partly tone sign.Lane))

                    for place in view |> lettersOf segment do
                        let shape grown strength =
                            let brush = Avalonia.Media.Immutable.ImmutableSolidColorBrush(colour, strength)
                            drawing.DrawRectangle(brush, null, place.Inflate(Thickness(grown, grown - 1.5)), 4.0 + grown, 4.0 + grown)

                        shape (2.0 + 5.0 * sign.Shine) (0.16 * sign.Shine)
                        shape (1.0 + 2.0 * sign.Shine) (0.5 * sign.Shine)

                for from, count, strength in Option.toList volume do
                    for place in view |> lettersOf (TextSegment(StartOffset = from, Length = count)) do
                        let brush share = Avalonia.Media.Immutable.ImmutableSolidColorBrush(live, share * strength)
                        drawing.DrawRectangle(brush 0.2, Avalonia.Media.Immutable.ImmutablePen(brush 0.55, 1.0), place.Inflate(Thickness(3.0, 1.0)), 5.0, 5.0)

                for from, count in Option.toList wrong do
                    let hot = Color.Parse(string tone.Hot)

                    for place in view |> lettersOf (TextSegment(StartOffset = from, Length = count)) do
                        drawing.DrawRectangle(Avalonia.Media.Immutable.ImmutableSolidColorBrush(hot, 0.3), null, place.Inflate(Thickness(3.0, 1.0)), 4.0, 4.0)
                        drawing.DrawRectangle(Avalonia.Media.Immutable.ImmutableSolidColorBrush hot, null, Rect(place.X - 2.0, place.Bottom - 1.0, place.Width + 4.0, 2.0), 1.0, 1.0) }

    let private command =
        match OperatingSystem.IsMacOS() with
        | true -> "⌘"
        | false -> "Ctrl+"

    /// <summary>
    /// A button that shows a drawing and is named in words.
    /// </summary>
    /// <param name="name">What the button does.</param>
    /// <param name="drawing">The drawing, in a square of sixteen.</param>
    /// <param name="act">What a press does.</param>
    /// <returns>The button.</returns>
    let private button name drawing act =
        let shape = Path(Data = Geometry.Parse drawing, Width = 16.0, Height = 16.0)
        let held = Button(Content = shape, Width = 36.0, Height = 32.0, Padding = Thickness 0.0)
        shape.Bind(Shape.FillProperty, held.GetObservable TemplatedControl.ForegroundProperty) |> ignore
        held.HorizontalContentAlignment <- HorizontalAlignment.Center
        held.VerticalContentAlignment <- VerticalAlignment.Center
        held.Classes.Add "round"
        ToolTip.SetTip(held, name)
        Automation.AutomationProperties.SetName(held, name)
        held.Click.Add(fun _ -> act ())
        held

    /// <summary>
    /// Asks what becomes of a song that is not saved, in a window of its own.
    /// </summary>
    /// <param name="owner">The window it stands over.</param>
    /// <param name="title">The name of the song.</param>
    /// <returns>The answer. Closing it is staying.</returns>
    let private leaving owner title =
        async {
            let asking = Window(Title = "Fandango", SizeToContent = SizeToContent.WidthAndHeight, CanResize = false)
            asking.WindowStartupLocation <- WindowStartupLocation.CenterOwner
            asking.ShowInTaskbar <- false

            let answer name given =
                let held = Button(Content = name, MinWidth = 96.0, HorizontalContentAlignment = HorizontalAlignment.Center)
                held.Click.Add(fun _ -> asking.Close(box given))
                held

            let answers = StackPanel(Orientation = Avalonia.Layout.Orientation.Horizontal, Spacing = 8.0)
            answers.HorizontalAlignment <- HorizontalAlignment.Right
            let save = answer "Save" Save
            save.IsDefault <- true
            save.Classes.Add "accent"
            let stay = answer "Cancel" Stay
            stay.IsCancel <- true
            answers.Children.Add(answer "Don't save" Drop)
            answers.Children.Add stay
            answers.Children.Add save
            let all = StackPanel(Margin = Thickness 22.0, Spacing = 8.0, MaxWidth = 420.0)
            all.Children.Add(TextBlock(Text = $"Save “{title}”?", FontWeight = FontWeight.SemiBold, FontSize = 15.0, TextWrapping = TextWrapping.Wrap))
            all.Children.Add(TextBlock(Text = "What you changed is lost if you don't.", TextWrapping = TextWrapping.Wrap, Margin = Thickness(0.0, 0.0, 0.0, 10.0)))
            all.Children.Add answers
            asking.Content <- all
            let! given = asking.ShowDialog<obj> owner |> Async.AwaitTask

            return
                match given with
                | :? Leaving as given -> given
                | _ -> Stay
        }

    /// <summary>
    /// The system's own windows for opening and saving a file, over the window a control stands in.
    /// </summary>
    /// <param name="control">The control.</param>
    /// <returns>The dialogs. They answer nothing while the control stands in no window.</returns>
    /// <example><code>desk |> Panels.dialogs</code></example>
    let dialogs control =
        let songs = FilePickerFileType("Fandango song", Patterns = [| "*" + SongFile.ending |])

        let within nothing ask =
            match TopLevel.GetTopLevel control with
            | :? Window as window -> ask window
            | _ -> async { return nothing }

        { Open =
            fun () ->
                within None (fun window ->
                    async {
                        let options = FilePickerOpenOptions(Title = "Open a song", AllowMultiple = false, FileTypeFilter = [| songs |])
                        let! found = window.StorageProvider.OpenFilePickerAsync options |> Async.AwaitTask
                        return found |> Seq.tryHead |> Option.bind (fun file -> file.TryGetLocalPath() |> Option.ofObj)
                    })
          Destination =
            fun name ->
                within None (fun window ->
                    async {
                        let options = FilePickerSaveOptions(Title = "Save the song", SuggestedFileName = name, DefaultExtension = SongFile.ending.TrimStart '.')
                        options.FileTypeChoices <- [| songs |]
                        options.ShowOverwritePrompt <- true
                        let! found = window.StorageProvider.SaveFilePickerAsync options |> Async.AwaitTask
                        return found |> Option.ofObj |> Option.bind (fun file -> file.TryGetLocalPath() |> Option.ofObj)
                    })
          Leave = fun title -> within Stay (fun window -> leaving window title) }

    /// <summary>
    /// A picture that is part of the program.
    /// </summary>
    /// <param name="name">What it shows, for a person who hears the window read out.</param>
    /// <param name="file">The name of its file.</param>
    /// <param name="size">How high it is shown. It is as wide as it is drawn for that.</param>
    /// <returns>The picture.</returns>
    let private artwork name file size =
        use held = AssetLoader.Open(Uri $"avares://Fandango.Host/Assets/{file}")
        let picture = Image(Source = new Avalonia.Media.Imaging.Bitmap(held), Height = size)
        picture.VerticalAlignment <- VerticalAlignment.Center
        RenderOptions.SetBitmapInterpolationMode(picture, Avalonia.Media.Imaging.BitmapInterpolationMode.HighQuality)
        Automation.AutomationProperties.SetName(picture, name)
        picture

    /// <summary>
    /// The whole desk: the song and its place above, the script on the left, the parts and the room on the right, and
    /// what there is to say below.
    /// </summary>
    /// <param name="names">Where the editor gets its names.</param>
    /// <param name="memory">Where the habits the guesses learn from are kept.</param>
    /// <param name="shelf">Where songs are kept.</param>
    /// <param name="dialogsFor">Makes the questions about files, given the desk they are asked over.</param>
    /// <param name="playerFor">Makes the player, given what hears its reports.</param>
    /// <param name="clock">Tells the time in seconds, from any start.</param>
    /// <param name="weigh">Tells once how many voices this machine can sound, when that is found, and holds nothing up.</param>
    /// <param name="speakers">Tells what the sound goes to, at once and whenever that changes, and gives what stops the telling.</param>
    /// <returns>
    /// The desk, what the window asks before it closes, and what stops the sound and lets the names go once it has. The
    /// question is given what closes the window later, and answers whether it may close now.
    /// </returns>
    /// <remarks>
    /// While something moves, each frame of the display asks the studio for the board of that moment. When nothing moves,
    /// no frame is asked for.
    /// </remarks>
    /// <example><code>Loudspeakers.ofThisSystem |> Panels.desk (Names.fromCompiler ()) (Memory.ofThisPerson ()) (Shelf.onDisk ()) Panels.dialogs Player.inChildSession Panels.ticking Machine.weighed</code></example>
    let desk names memory shelf dialogsFor playerFor clock weigh speakers =
        let desk = DockPanel()
        let studio = ref Studio.opened
        let running = ref false

        let tone () =
            match desk.ActualThemeVariant = ThemeVariant.Light with
            | true -> Page.light
            | false -> Page.dark

        let notation = ref (memory.Reads())
        let board () = Studio.board (clock ()) !studio |> Notation.scene !notation
        let sight = new State<_>({ Board = board (); Tone = tone (); Width = 0.0; Height = 0.0 })
        let page = ContentControl()
        let said = TextBlock(TextTrimming = TextTrimming.CharacterEllipsis, VerticalAlignment = VerticalAlignment.Center, MinHeight = 18.0)
        let reason = TextBlock(TextWrapping = TextWrapping.Wrap, FontWeight = FontWeight.Medium)
        let refusal = Border(Child = reason, CornerRadius = CornerRadius 8.0, BorderThickness = Thickness 1.0, Padding = Thickness(12.0, 8.0), IsVisible = false)
        refusal.Margin <- Thickness(6.0, 0.0, 14.0, 14.0)
        refusal.VerticalAlignment <- VerticalAlignment.Bottom
        let state = TextBlock(VerticalAlignment = VerticalAlignment.Center, Margin = Thickness(6.0, 0.0))
        let turning = Avalonia.Controls.Shapes.Path(Data = Geometry.Parse "M8,1.5 A6.5,6.5 0 1 1 1.5,8", Width = 16.0, Height = 16.0, StrokeThickness = 2.5)
        turning.StrokeLineCap <- PenLineCap.Round
        turning.VerticalAlignment <- VerticalAlignment.Center
        turning.Margin <- Thickness(6.0, 0.0, 0.0, 0.0)
        turning.IsVisible <- false
        let share = TextBlock(VerticalAlignment = VerticalAlignment.Center, IsVisible = false)
        let loading = ProgressBar(Minimum = 0.0, Maximum = 1.0, Height = 4.0, MinHeight = 4.0, CornerRadius = CornerRadius 2.0, Opacity = 0.0)
        loading.Margin <- Thickness(16.0, 0.0, 16.0, 8.0)
        Automation.AutomationProperties.SetName(loading, "Loading the song")
        let notes = TextBlock(Text = "Notation", VerticalAlignment = VerticalAlignment.Center)
        let powered = TextBlock(Text = "Powered by", VerticalAlignment = VerticalAlignment.Center, FontSize = 12.0)
        let unsaved = TextBlock(Text = "Not saved", VerticalAlignment = VerticalAlignment.Center, IsVisible = false)
        let position = TextBlock(VerticalAlignment = VerticalAlignment.Center, FontWeight = FontWeight.Medium)

        let beats =
            [ for _ in 1 .. Board.beatsInBar ->
                  Border(Width = 9.0, Height = 9.0, CornerRadius = CornerRadius 4.5, VerticalAlignment = VerticalAlignment.Center) ]

        let written = ref None

        let lever = ref None
        let sliding = ref None

        let lit () =
            match !written with
            | None -> tone (), [], [], None, None
            | Some held ->
                let board, sent, now = board (), (!studio).Script, (held :> TextEditor).Text
                tone (), board.Passing |> Follow.passed sent now, board.Lit |> Follow.moved sent now, !studio |> Studio.wrong now, !lever |> Option.bind (fun open' -> open'.Marked())

        let grounds = ref []
        let sheets = ref []

        let paint () =
            let tone = tone ()

            for sheet in !sheets do
                sheet |> glass tone (density desk)

            let ground, sheer =
                match seeThrough desk with
                | true -> glazed 0.55 tone.Ground, glazed 0.5 tone.Panel
                | false -> Page.paint tone.Ground, Page.paint tone.Panel

            desk.Background <- ground
            said.Foreground <- Page.paint tone.Ink
            reason.Foreground <- Page.paint tone.Hot
            refusal.BorderBrush <- Page.paint tone.Hot
            refusal.Background <- Page.paint tone.Panel
            state.Foreground <- Page.paint tone.Quiet
            unsaved.Foreground <- Page.paint tone.Quiet
            share.Foreground <- Page.paint tone.Quiet
            powered.Foreground <- Page.paint tone.Quiet
            notes.Foreground <- Page.paint tone.Quiet
            turning.Stroke <- Page.paint tone.Live
            loading.Foreground <- Page.paint tone.Live
            loading.Background <- Page.paint tone.Line

            for panel in !grounds do
                (panel :> Border).Background <- sheer
                panel.BorderBrush <- Page.paint tone.Line

            for beat in beats do
                beat.Background <- Page.paint tone.Live

        let change text control =
            let control = control :> TextBlock

            match control.Text = text with
            | true -> ()
            | false ->
                control.Text <- text

                match text with
                | "" -> ()
                | _ -> arrive 0 control

        let gliding = ref None

        let glide () =
            match !gliding, !written with
            | Some(from, until, since), Some held ->
                let gone = clock () |> Motion.eased since 0.6
                held |> scrolled (from + gone * (until - from))

                match gone >= 1.0 with
                | true -> gliding := None
                | false -> ()
            | _, _ -> ()

        let seek () =
            !written
            |> Option.filter (fun _ -> !lever |> Option.forall (fun fader -> not (fader.Busy())))
            |> Option.iter (fun held ->
                let held = held :> TextEditor
                let line = held.TextArea.TextView.DefaultLineHeight
                let top = held.VerticalOffset / line |> ceil |> int

                held.ViewportHeight / line
                |> int
                |> Follow.towards (!studio).Script ((!studio).Sung @ (!studio).Cast) top
                |> Option.iter (fun target -> gliding := Some(held.VerticalOffset, float target * line, clock ())))

        let show () =
            glide ()
            let board = board ()
            state |> change (Board.state board)
            turning.IsVisible <- board.Loading.IsSome
            turning.RenderTransform <- RotateTransform(360.0 * board.Turn)
            share.IsVisible <- board.Loading.IsSome
            share.Text <- Board.loaded board
            loading.Value <- board.Loading |> Option.defaultValue 0.0

            loading.Opacity <-
                match board.Loading with
                | Some _ -> 1.0
                | None -> 0.0

            let about, why =
                match (!studio).Refused with
                | Some _ -> "", board.Said
                | None -> board.Said, ""

            said |> change about
            reason.Text <- why
            refusal.IsVisible <- why <> ""
            position.Text <- Board.position board
            ToolTip.SetTip(said, about)

            beats
            |> List.iteri (fun index beat ->
                let felt =
                    match index = board.Beat - 1 with
                    | true -> board.Pulse
                    | false -> 0.0

                beat.Opacity <- 0.22 + 0.78 * felt
                beat.RenderTransform <- ScaleTransform(1.0 + 0.5 * felt, 1.0 + 0.5 * felt))

            (sight :> IWritable<_>).Set { Board = board; Tone = tone (); Width = page.Bounds.Width; Height = page.Bounds.Height }
            !written |> Option.iter (fun held -> (held :> TextEditor).TextArea.TextView.InvalidateLayer KnownLayer.Background)
            !lever |> Option.iter (fun open' -> open'.Frame())

        let hearing = ref ignore

        let moving () =
            Studio.moving (clock ()) !studio || !lever |> Option.exists (fun open' -> open'.Moving())

        let rec run () =
            match TopLevel.GetTopLevel desk with
            | null -> running := false
            | top ->
                running := true

                top.RequestAnimationFrame(fun _ ->
                    !hearing ()
                    show ()

                    match moving () with
                    | true -> run ()
                    | false -> running := false)

        let wake () =
            show ()

            match !running, moving () with
            | false, true -> run ()
            | true, _
            | false, false -> ()

        let become change =
            studio := change !studio
            wake ()

        let pupil = ref (Pupil.taughtBy memory)
        let paper = ref Paper.blank
        let busy () = !lever |> Option.exists (fun open' -> open'.Busy())
        let script, sheet, dismiss = editor names busy (fun () -> (!paper).Kept.Opens) (fun () -> (!pupil).Learnt) (fun sentence -> become (Studio.says sentence)) (fun () -> !notation) ""
        written := Some script
        script.TextArea.TextView.BackgroundRenderers.Add(marker lit)

        let screen = Dispatcher.UIThread

        let player =
            playerFor (fun report ->
                screen.Post(fun () ->
                    match report with
                    | Report.Given _
                    | Report.Placed _
                    | Report.Note _
                    | Report.Hit _ -> studio := Studio.told (clock ()) report !studio
                    | Report.At _
                    | Report.Levels _ when !running -> studio := Studio.told (clock ()) report !studio
                    | Report.Began _ ->
                        let changed = Studio.sounding !studio
                        become (Studio.told (clock ()) report)
                        !lever |> Option.iter (fun open' -> open'.Hear report)
                        !sliding |> Option.iter (fun sliders -> sliders.Hear report)
                        if not changed then seek ()
                    | Report.At _
                    | Report.Levels _
                    | Report.Voices _
                    | Report.Ready _
                    | Report.Failed _
                    | Report.Misread _
                    | Report.Quiet -> become (Studio.told (clock ()) report)
                    | Report.Reached _
                    | Report.Ended ->
                        become (Studio.told (clock ()) report)
                        !lever |> Option.iter (fun open' -> open'.Hear report)
                        !sliding |> Option.iter (fun sliders -> sliders.Hear report)))

        let deaf = speakers (fun output -> screen.Post(fun () -> become (Studio.through output)))

        weigh (fun voices ->
            player.Carry voices
            screen.Post(fun () -> become (Studio.carrying (clock ()) voices)))

        let give () =
            become (Studio.sent script.Text)
            player.Play(!paper |> Paper.score script.Text)

        let part name =
            let studio = !studio
            let beat = Studio.beat (clock ()) studio
            let lane = studio.Parts |> List.tryFindIndex ((=) name)
            let tone = tone ()

            Color.Parse(lane |> Option.map (Page.partly tone) |> Option.defaultValue tone.Live),
            studio.Strikes
            |> List.filter (fun strike -> Studio.sounding studio && strike.Part = name && strike.Begins <= beat && beat - strike.Begins < 1.0)
            |> List.map (fun strike -> strike.Key, beat - strike.Begins)

        let pinned = ref []
        let known = ref (None, None)

        let named number =
            let { Fader.From = from } = number

            match fst !known = Some(from, script.Text) with
            | true -> ()
            | false -> known := Some(from, script.Text), number |> Rack.named script.Text

            snd !known

        let slider =
            script
            |> Slider.within
                { Tone = tone
                  Colour = part >> fst
                  Sounding = fun () -> Studio.sounding !studio
                  Kept = fun () -> !pinned
                  Reach = fun asked -> player.Reach(!paper |> Paper.score asked)
                  Move = player.Move
                  Give = give
                  Clear =
                    fun () ->
                        dismiss ()
                        !lever |> Option.iter (fun open' -> open'.Drop()) }

        sliding := Some slider

        let hold () =
            match Paper.known !paper with
            | "" -> ()
            | song -> memory.Hold song !pinned

        let fader =
            script
            |> Lever.over
                { Clock = clock
                  Tone = tone
                  Notation = fun () -> !notation
                  Sounding = fun () -> Studio.sounding !studio
                  Part = part
                  Reach = fun asked -> player.Reach(!paper |> Paper.score asked)
                  Move = player.Move
                  Board = board
                  Give = give
                  Clear = dismiss
                  Wake = wake
                  Pinned = fun number -> named number |> Option.map (fun name -> List.contains name !pinned)
                  Pin =
                    fun number ->
                        named number
                        |> Option.iter (fun name ->
                            pinned :=
                                match List.contains name !pinned with
                                | true -> !pinned |> List.except [ name ]
                                | false -> !pinned @ [ name ]

                            hold ()
                            slider.Look())
                  Spared = slider.Spared }

        lever := Some fader

        let hear () =
            match Studio.due (clock ()) !studio && not (String.IsNullOrWhiteSpace script.Text) with
            | true -> give ()
            | false -> ()

        hearing := hear

        let play () =
            match String.IsNullOrWhiteSpace script.Text with
            | true -> ()
            | false ->
                give ()
                let taught, fresh = !pupil |> Pupil.played script.Text
                pupil := taught
                memory.Keep fresh

        let stop () =
            player.Stop()
            become (Studio.told (clock ()) Report.Ended)
            fader.Hear Report.Ended
            slider.Hear Report.Ended

        let asked = dialogsFor desk
        let songs = ComboBox(PlaceholderText = "Choose a song", MinWidth = 190.0, CornerRadius = CornerRadius 8.0)
        let offered = Shelf.offered shelf
        songs.ItemsSource <- offered |> List.map fst
        let named = Style(fun every -> every.OfType<ComboBox>().Class("named").Template().OfType<TextBlock>().Name "PlaceholderTextBlock")
        named.Setters.Add(Setter(Visual.OpacityProperty, 1.0))
        songs.Styles.Add named

        songs.TemplateApplied.Add(fun applied ->
            applied.NameScope.Find<Popup> "PART_Popup" |> Option.ofObj |> Option.iter (fun opened -> opened.ShouldUseOverlayLayer <- true)
            applied.NameScope.Find<Border> "PopupBorder" |> Option.ofObj |> Option.iter (fun sheet -> sheets := sheet :: !sheets)
            paint ())

        let systems = ComboBox(MinWidth = 118.0, CornerRadius = CornerRadius 8.0)
        systems.ItemsSource <- Notation.all |> List.map Notation.title
        systems.SelectedIndex <- Notation.all |> List.findIndex ((=) !notation)
        Automation.AutomationProperties.SetName(systems, "Notation")

        systems.TemplateApplied.Add(fun applied ->
            applied.NameScope.Find<Popup> "PART_Popup" |> Option.ofObj |> Option.iter (fun opened -> opened.ShouldUseOverlayLayer <- true)
            applied.NameScope.Find<Border> "PopupBorder" |> Option.ofObj |> Option.iter (fun sheet -> sheets := sheet :: !sheets)
            paint ())

        systems.SelectionChanged.Add(fun _ ->
            Notation.all
            |> List.tryItem systems.SelectedIndex
            |> Option.filter ((<>) !notation)
            |> Option.iter (fun chosen ->
                notation := chosen
                memory.Choose chosen
                dismiss ()
                script.TextArea.TextView.Redraw()
                wake ()))

        let changed () = !paper |> Paper.changed script.Text

        let naming () =
            let held = !paper

            let listed =
                match held.Place with
                | None -> offered |> List.tryFindIndex (fun (title, _) -> title = held.Called)
                | Some _ -> None

            songs.PlaceholderText <-
                match held.Called with
                | "" -> "Choose a song"
                | title -> title

            songs.Classes.Set("named", held.Called <> "")
            songs.SelectedIndex <- listed |> Option.defaultValue -1
            unsaved.IsVisible <- changed ()

        let put next =
            let text = next.Kept.Body
            stop ()
            dismiss ()
            fader.Drop()
            paper := next
            pinned := memory.Kept(Paper.known next)
            script.Text <- text
            slider.Look()
            script.CaretOffset <- 0
            dismiss ()
            pupil := !pupil |> Pupil.opened text
            let seen = (!pupil).Seen
            async { seen.Force() |> ignore } |> Async.Start
            gliding := None
            script |> scrolled 0.0
            arrive 0 script
            become (Studio.shown (clock ()) { Title = next.Called; Text = text })
            naming ()
            next |> Shelf.ahead offered script.Text |> player.Prepare

        let store path next =
            let score = !paper |> Paper.score script.Text

            match shelf.Store path score with
            | Error fault -> become (Studio.says (Shelf.said path fault))
            | Ok() ->
                paper := Paper.filed path score
                hold ()
                studio := { !studio with Song = (!paper).Called }
                become (Studio.says $"Saved in {path}")
                naming ()
                next ()

        let save elsewhere next =
            match (!paper).Place, elsewhere with
            | Some path, false -> store path next
            | Some _, true
            | None, _ ->
                async {
                    match! asked.Destination(Paper.called !paper + SongFile.ending) with
                    | None -> ()
                    | Some path -> store path next
                }
                |> Async.StartImmediate

        let freely next =
            match changed () with
            | false -> next ()
            | true ->
                async {
                    match! asked.Leave(Paper.called !paper) with
                    | Save -> save false next
                    | Drop -> next ()
                    | Stay -> naming ()
                }
                |> Async.StartImmediate

        let load () =
            async {
                match! asked.Open() with
                | None -> ()
                | Some path ->
                    match shelf.Load path with
                    | Ok score -> put (Paper.filed path score)
                    | Error fault -> become (Studio.says (Shelf.said path fault))
            }
            |> Async.StartImmediate

        let anew () = freely (fun () -> put Paper.blank)
        let fetch () = freely load
        let keep () = save false ignore

        script.TextChanged.Add(fun _ ->
            studio := !studio |> Studio.touched (clock ())
            unsaved.IsVisible <- changed ())

        songs.SelectionChanged.Add(fun _ ->
            offered
            |> List.tryItem songs.SelectedIndex
            |> Option.filter (fun (title, _) -> (!paper).Place.IsSome || (!paper).Called <> title)
            |> Option.iter (fun (title, score) -> freely (fun () -> put (score |> Paper.unfiled title))))

        let left = StackPanel(Orientation = Avalonia.Layout.Orientation.Horizontal, Spacing = 8.0)
        let logo = artwork "Fandango" "fandango-128.png" 40.0
        logo.Margin <- Thickness(0.0, -4.0, 4.0, -4.0)
        logo.IsVisible <- not (OperatingSystem.IsWindows())
        left.Children.Add logo
        left.Children.Add songs
        left.Children.Add(button $"Open a song ({command}O)" "M1,3 H6 L7.5,4.5 H15 V13 H1 Z" fetch)
        left.Children.Add(button $"Save the song ({command}S)" "M7,1.5 H9 V7 H12 L8,11 L4,7 H7 Z M2,12.5 H14 V14.5 H2 Z" keep)
        left.Children.Add(button "Play (F5)" "M3,2 L14,8 L3,14 Z" play)
        left.Children.Add(button "Stop (F6)" "M3,3 H13 V13 H3 Z" stop)
        left.Children.Add turning
        left.Children.Add state
        left.Children.Add share
        left.Children.Add unsaved
        let right = StackPanel(Orientation = Avalonia.Layout.Orientation.Horizontal, Spacing = 8.0)

        for beat in beats do
            right.Children.Add beat

        position.Margin <- Thickness(10.0, 0.0, 14.0, 0.0)
        right.Children.Add position
        right.Children.Add notes
        right.Children.Add systems
        let above = DockPanel(Margin = Thickness(16.0, 14.0, 16.0, 12.0))
        DockPanel.SetDock(right, Avalonia.Controls.Dock.Right)
        above.Children.Add right
        above.Children.Add left

        page.Content <-
            Component(fun context ->
                let seen = context.usePassedRead sight
                Page.view seen.Current)

        page.SizeChanged.Add(fun _ -> show ())
        let written = Panel()
        written.Children.Add(docked sheet)
        written.Children.Add refusal
        let text = written |> card (Thickness(6.0, 6.0, 0.0, 0.0))
        let parts = page |> card (Thickness(18.0, 14.0, 18.0, 4.0))
        grounds := [ text; parts ]
        paint ()

        let middle = Grid(Margin = Thickness(16.0, 0.0, 16.0, 10.0))
        middle.ColumnDefinitions <- ColumnDefinitions "1.12*,12,1*"
        middle.ColumnDefinitions[0].MinWidth <- 320.0
        middle.ColumnDefinitions[2].MinWidth <- 320.0
        let bar = GridSplitter(ResizeDirection = Avalonia.Controls.GridResizeDirection.Columns, Background = Brushes.Transparent)
        Grid.SetColumn(bar, 1)
        Grid.SetColumn(parts, 2)
        middle.Children.Add text
        middle.Children.Add bar
        middle.Children.Add parts
        Grid.SetColumnSpan(fader.View, 3)
        middle.Children.Add fader.View
        DockPanel.SetDock(above, Avalonia.Controls.Dock.Top)
        let credit = StackPanel(Orientation = Avalonia.Layout.Orientation.Horizontal, Spacing = 8.0)
        credit.Children.Add powered
        credit.Children.Add(artwork "Fonia" "fonia-name-256.png" 56.0)
        Grid.SetColumn(credit, 1)
        let below = Grid(Margin = Thickness(20.0, 0.0, 20.0, 6.0), ColumnDefinitions = ColumnDefinitions "1*,Auto,1*", ColumnSpacing = 16.0)
        below.Children.Add said
        below.Children.Add credit
        DockPanel.SetDock(below, Avalonia.Controls.Dock.Bottom)
        DockPanel.SetDock(loading, Avalonia.Controls.Dock.Top)
        desk.Children.Add above
        desk.Children.Add loading
        desk.Children.Add below
        desk.Children.Add middle

        for index, control in List.indexed [ above :> Control; text; parts ] do
            control.Opacity <- 0.0
            control.Loaded.Add(fun _ -> control |> arrive (90 * index))

        desk.Loaded.Add(fun _ ->
            let ground = Transitions()
            ground.Add(blending Panel.BackgroundProperty)
            desk.Transitions <- ground)

        let pressing pressed =
            let pressed = pressed :> KeyEventArgs

            let commanded = (pressed.KeyModifiers &&& (KeyModifiers.Meta ||| KeyModifiers.Control)) <> KeyModifiers.None

            let act =
                match pressed.Key, commanded, pressed.KeyModifiers.HasFlag KeyModifiers.Shift with
                | Key.F2, _, _ -> Some(fun () -> songs.IsDropDownOpen <- true)
                | Key.F5, _, _ -> Some play
                | Key.F6, _, _ -> Some stop
                | Key.N, true, false -> Some anew
                | Key.O, true, false -> Some fetch
                | Key.S, true, false -> Some keep
                | Key.S, true, true -> Some(fun () -> save true ignore)
                | _ -> None

            act
            |> Option.iter (fun act ->
                pressed.Handled <- true
                act ())

        script.TextArea.Loaded.Add(fun _ -> script.TextArea.Focus() |> ignore)

        desk.Loaded.Add(fun _ ->
            match TopLevel.GetTopLevel desk with
            | null -> ()
            | top ->
                top.KeyDown.Add pressing

                top.PropertyChanged.Add(fun changed ->
                    match changed.Property = TopLevel.ActualTransparencyLevelProperty with
                    | true -> paint ()
                    | false -> ())

                paint ())

        desk.ActualThemeVariantChanged.Add(fun _ -> slider.Paint())

        desk.ActualThemeVariantChanged.Add(fun _ ->
            paint ()
            show ())

        async { Studio.rehearsed () } |> Async.Start
        names.Ask { Opens = []; Text = ""; Offset = 0 } |> Async.Ignore |> Async.Start
        show ()

        let closing close =
            match changed () with
            | false -> true
            | true ->
                freely close
                false

        desk,
        closing,
        fun () ->
            deaf ()
            player.Close()
            names.Close()

    /// <summary>
    /// The time of this computer's steady clock, in seconds.
    /// </summary>
    /// <returns>The time.</returns>
    /// <example><code>Panels.ticking ()</code></example>
    let ticking () =
        float (Diagnostics.Stopwatch.GetTimestamp()) / float Diagnostics.Stopwatch.Frequency

/// <summary>
/// The window the desk is shown in. Its light and dark, and its ground, are the theme's, which follows the system.
/// </summary>
type DeskWindow() as this =
    inherit Window()

    do
        use icon = AssetLoader.Open(Uri "avares://Fandango.Host/Assets/fandango-128.png")

        this.Title <- "Fandango"
        this.Icon <- new WindowIcon(icon)
        this.MinWidth <- 880.0
        this.MinHeight <- 520.0
        this.Width <- 1180.0
        this.Height <- 740.0
        this.TransparencyLevelHint <- [| WindowTransparencyLevel.AcrylicBlur; WindowTransparencyLevel.Blur |]
        this.Background <- Brushes.Transparent
        let sure = ref false
        let desk, closing, leave = Loudspeakers.ofThisSystem |> Panels.desk (Names.fromCompiler ()) (Memory.ofThisPerson ()) (Shelf.onDisk ()) Panels.dialogs Player.inChildSession Panels.ticking Machine.weighed
        this.Content <- desk
        this.Closing.Add(fun event ->
            event.Cancel <-
                not !sure
                && not (
                    closing (fun () ->
                        sure := true
                        this.Close())
                ))

        this.Closed.Add(fun _ -> leave ())

/// <summary>
/// The program Avalonia runs, in the Fluent theme, with the dock and the editor.
/// </summary>
type DeskApp() =
    inherit Application()

    /// <summary>
    /// Loads Fluent, the dock theme and the editor theme.
    /// </summary>
    override this.Initialize() =
        AvaloniaXamlLoader.Load(this)

    /// <summary>
    /// Opens the desk when the lifetime is a desktop window.
    /// </summary>
    override this.OnFrameworkInitializationCompleted() =
        match this.ApplicationLifetime with
        | :? IClassicDesktopStyleApplicationLifetime as desktop ->
            desktop.MainWindow <- new DeskWindow()
        | _ -> ()
        base.OnFrameworkInitializationCompleted()
