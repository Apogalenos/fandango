namespace Fandango.Host

open System
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Shapes
open Avalonia.FuncUI.Builder
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Media
open Avalonia.Media.Immutable
open Avalonia.Media.TextFormatting
open Fandango.Scene

/// <summary>
/// The colours of the page under one theme.
/// </summary>
type Tone =
    {
        /// The names and the playhead.
        Ink: string
        /// What is said quietly.
        Quiet: string
        /// The ground of the window.
        Ground: string
        /// The ground of a panel.
        Panel: string
        /// The ground of a lane.
        Lane: string
        /// The lines between regions.
        Line: string
        /// The loudspeakers.
        Live: string
        /// A level close to the most there may be.
        Warm: string
        /// A level at the most there may be.
        Hot: string
        /// The colours of the parts, one after another.
        Parts: string list
    }

/// <summary>
/// The board, the colours it is drawn in, and the room there is for it.
/// </summary>
type Sight =
    {
        /// The board.
        Board: Board
        /// The colours.
        Tone: Tone
        /// The width.
        Width: float
        /// The height.
        Height: float
    }

module Page =

    let light =
        { Ink = "#1F1F1F"
          Quiet = "#5E5E66"
          Ground = "#ECECF1"
          Panel = "#FBFBFD"
          Lane = "#EFEFF4"
          Line = "#D9D9E0"
          Live = "#185FA5"
          Warm = "#B86E00"
          Hot = "#C62F2F"
          Parts = [ "#185FA5"; "#854F0B"; "#993556"; "#0F6E56"; "#534AB7"; "#993C1D" ] }

    let dark =
        { Ink = "#F0F0F4"
          Quiet = "#A6A6B0"
          Ground = "#141417"
          Panel = "#1C1C20"
          Lane = "#26262B"
          Line = "#34343B"
          Live = "#85B7EB"
          Warm = "#EF9F27"
          Hot = "#F2605E"
          Parts = [ "#85B7EB"; "#EF9F27"; "#ED93B1"; "#5DCAA5"; "#AFA9EC"; "#F0997B" ] }

    let private names = 96.0

    let private scale = 22.0

    let private roomHigh = 150.0

    let private dialWide = 130.0

    let private gap = 10.0

    /// <summary>
    /// The brush of a colour written as text. Two brushes of one colour are equal, so a page drawn again changes little.
    /// </summary>
    /// <param name="hex">The colour.</param>
    /// <returns>The brush.</returns>
    let paint hex = ImmutableSolidColorBrush(Color.Parse(string hex))

    /// <summary>
    /// The colour of a part, by the place of its lane.
    /// </summary>
    /// <param name="tone">The colours of the theme.</param>
    /// <param name="index">The place, from nought.</param>
    /// <returns>The colour.</returns>
    /// <example><code>0 |> Page.partly Page.dark</code></example>
    let partly tone index = tone.Parts[index % List.length tone.Parts]

    /// <summary>
    /// A filled box.
    /// </summary>
    /// <param name="across">The left.</param>
    /// <param name="down">The top.</param>
    /// <param name="wide">The width.</param>
    /// <param name="high">The height.</param>
    /// <param name="round">How round the corners are.</param>
    /// <param name="colour">The colour.</param>
    /// <param name="strength">How strongly it is seen, from nought to one.</param>
    /// <returns>The box.</returns>
    let private box across down wide high round colour strength =
        Border.create [
            Border.width (max 0.0 wide)
            Border.height (max 0.0 high)
            Border.cornerRadius (float round)
            Border.background (paint colour)
            Border.opacity strength
            Border.left across
            Border.top down
        ]
        :> IView

    /// <summary>
    /// A line of text.
    /// </summary>
    /// <param name="across">The left.</param>
    /// <param name="down">The top.</param>
    /// <param name="wide">The width it may take.</param>
    /// <param name="size">The size of the letters.</param>
    /// <param name="colour">The colour.</param>
    /// <param name="strength">How strongly it is seen, from nought to one.</param>
    /// <param name="words">The text.</param>
    /// <returns>The text, cut with dots where it does not fit.</returns>
    let private words across down wide size colour strength words =
        TextBlock.create [
            TextBlock.text words
            TextBlock.fontSize size
            TextBlock.width (max 0.0 wide)
            TextBlock.textTrimming TextTrimming.CharacterEllipsis
            TextBlock.foreground (paint colour)
            TextBlock.opacity strength
            TextBlock.left across
            TextBlock.top down
        ]
        :> IView

    let private baseline = lazy ((new TextLayout("H", Typeface.Default, 100.0, null)).Baseline)

    /// <summary>
    /// A line of text whose capital letters have their middle at a given height, whatever the font, so that it stands level with a dot or a bar drawn round the same height.
    /// </summary>
    /// <param name="across">The left.</param>
    /// <param name="middle">The middle of the letters, from the top.</param>
    /// <param name="wide">The width it may take.</param>
    /// <param name="size">The size of the letters.</param>
    /// <param name="colour">The colour.</param>
    /// <param name="strength">How strongly it is seen, from nought to one.</param>
    /// <param name="told">The text.</param>
    /// <returns>The text, cut with dots where it does not fit.</returns>
    let private level across middle wide size colour strength told =
        words across (middle + size * (0.36 - baseline.Value / 100.0)) wide size colour strength told

    /// <summary>
    /// One bar of colour. As it is struck it swells and a soft edge of its colour stands round it.
    /// </summary>
    /// <param name="wide">The width of the lane.</param>
    /// <param name="top">The top of the lane.</param>
    /// <param name="high">The height of the lane.</param>
    /// <param name="colour">The colour of the part.</param>
    /// <param name="block">The bar.</param>
    /// <returns>What is drawn.</returns>
    let private bar wide top high colour block =
        let thick = high / 5.5 |> max 4.0 |> min 11.0
        let swollen = thick * (1.0 + 0.45 * block.Glow)
        let left = names + 3.0 + block.From * (wide - 6.0)
        let middle = top + 7.0 + thick / 2.0 + (1.0 - block.Height) * (high - thick - 14.0)
        let long = max 4.0 ((block.Until - block.From) * (wide - 6.0) - 3.0) * block.Seen
        let body = box left (middle - swollen / 2.0) long swollen (swollen / 2.5) colour (block.Seen * (0.5 + 0.5 * block.Glow))

        match block.Glow > 0.0 with
        | true ->
            let edge = 5.0 * block.Glow

            [ box (left - edge) (middle - swollen / 2.0 - edge) (long + 2.0 * edge) (swollen + 2.0 * edge) (swollen / 2.5 + edge) colour (0.22 * block.Glow)
              body ]
        | false -> [ body ]

    /// <summary>
    /// One part: its name, the ground of its lane, and what it strikes.
    /// </summary>
    /// <param name="sight">The board and its colours.</param>
    /// <param name="high">The height of a lane.</param>
    /// <param name="index">The place of the lane, from nought.</param>
    /// <returns>What is drawn.</returns>
    let private lane sight high index { Lane.Name = name; Blocks = blocks; Entered = entered } =
        let wide = sight.Width - names
        let top = scale + float index * (high + gap) + 14.0 * (1.0 - entered)
        let colour = partly sight.Tone index
        let shine = blocks |> List.fold (fun most block -> max most block.Glow) 0.0
        let dot = 7.0 + 3.0 * shine

        [ box (5.0 - dot / 2.0) (top + high / 2.0 - dot / 2.0) dot dot (dot / 2.0) colour (entered * (0.6 + 0.4 * shine))
          level 18.0 (top + high / 2.0) (names - 28.0) 13.0 sight.Tone.Ink entered name
          box names top wide high 8.0 sight.Tone.Lane entered ]
        @ (blocks |> List.collect (bar wide top high colour))

    /// <summary>
    /// A circle that is not filled.
    /// </summary>
    /// <param name="across">Its middle, from the left.</param>
    /// <param name="down">Its middle, from the top.</param>
    /// <param name="radius">Its radius.</param>
    /// <param name="thick">How thick the line is.</param>
    /// <param name="colour">The colour.</param>
    /// <param name="strength">How strongly it is seen, from nought to one.</param>
    /// <returns>The circle.</returns>
    let private circle across down radius thick colour strength =
        Ellipse.create [
            Ellipse.width (radius * 2.0)
            Ellipse.height (radius * 2.0)
            AttrBuilder<Ellipse>.CreateProperty(Shape.StrokeProperty, paint colour, ValueNone)
            AttrBuilder<Ellipse>.CreateProperty(Shape.StrokeThicknessProperty, thick, ValueNone)
            Ellipse.opacity strength
            Ellipse.left (across - radius)
            Ellipse.top (down - radius)
        ]
        :> IView

    /// <summary>
    /// A halo: strongest in its middle and gone at its edge.
    /// </summary>
    /// <param name="across">Its middle, from the left.</param>
    /// <param name="down">Its middle, from the top.</param>
    /// <param name="radius">Its radius.</param>
    /// <param name="colour">The colour.</param>
    /// <param name="strength">How strongly it is seen, from nought to one.</param>
    /// <returns>The halo.</returns>
    let private halo across down radius colour strength =
        let shade = Color.Parse(string colour)

        let fading =
            ImmutableRadialGradientBrush(
                gradientStops =
                    [| ImmutableGradientStop(0.0, shade)
                       ImmutableGradientStop(0.45, Color.FromArgb(110uy, shade.R, shade.G, shade.B))
                       ImmutableGradientStop(1.0, Color.FromArgb(0uy, shade.R, shade.G, shade.B)) |],
                radiusX = Nullable(RelativeScalar(0.5, RelativeUnit.Relative))
            )

        Ellipse.create [
            Ellipse.width (radius * 2.0)
            Ellipse.height (radius * 2.0)
            AttrBuilder<Ellipse>.CreateProperty(Shape.FillProperty, fading, ValueNone)
            Ellipse.opacity strength
            Ellipse.left (across - radius)
            Ellipse.top (down - radius)
        ]
        :> IView

    let private cell = 5.0

    /// <summary>
    /// A row of cells.
    /// </summary>
    /// <param name="thick">How thick the row is.</param>
    /// <param name="shine">How long each cell is.</param>
    /// <param name="dark">How much room is left after it.</param>
    /// <param name="start">Where the row begins.</param>
    /// <param name="finish">Where it ends.</param>
    /// <param name="colour">The colour.</param>
    /// <param name="strength">How strongly it is seen, from nought to one.</param>
    /// <returns>The row, drawn as one line.</returns>
    let private cells thick shine dark start finish colour strength =
        Line.create [
            Line.startPoint start
            Line.endPoint finish
            AttrBuilder<Line>.CreateProperty(Shape.StrokeProperty, paint colour, ValueNone)
            AttrBuilder<Line>.CreateProperty(Shape.StrokeThicknessProperty, thick, ValueNone)
            AttrBuilder<Line>.CreateProperty(Shape.StrokeDashArrayProperty, Avalonia.Collections.AvaloniaList<float>([ shine / thick; dark / thick ]), ValueNone)
            Line.opacity strength
        ]
        :> IView

    /// <summary>
    /// The colours of a bar of cells: quiet, near the most there may be, and at it.
    /// </summary>
    /// <param name="tone">The colours of the theme.</param>
    /// <param name="count">How many cells the bar has.</param>
    /// <returns>The first cell of each colour, the cell after its last, and the colour.</returns>
    let private shades tone count =
        let warm, hot = int (Board.warm * float count), int (Board.hot * float count)
        [ 0, warm, tone.Live; warm, hot, tone.Warm; hot, count, tone.Hot ]

    /// <summary>
    /// The level of a channel as a bar of cells, as an amplifier shows it: they change colour near the most there may be, and the highest level of late stands on a cell of its own until it falls.
    /// </summary>
    /// <param name="tone">The colours.</param>
    /// <param name="thick">How thick the bar is.</param>
    /// <param name="along">The point of the page at a distance from the quiet end of the bar.</param>
    /// <param name="count">How many cells the bar has.</param>
    /// <param name="loud">How loud the channel is, or nothing while it is not measured.</param>
    /// <returns>The cells that shine.</returns>
    let private meter tone thick along count loud =
        let reached, held = loud |> Option.map (Board.metered count) |> Option.defaultValue (0, None)

        let lit (first, past) =
            shades tone count
            |> List.map (fun (from, until, colour) -> max from first, min until past, colour)
            |> List.filter (fun (from, until, _) -> until > from)
            |> List.map (fun (from, until, colour) -> cells thick 3.5 1.5 (float from * cell |> along) (float until * cell - 1.5 |> along) colour 1.0)

        lit (0, reached) @ (held |> Option.map (fun at -> lit (max reached at, at + 1)) |> Option.defaultValue [])

    /// <summary>
    /// A thin line between two points of the page.
    /// </summary>
    /// <param name="start">Where it begins.</param>
    /// <param name="finish">Where it ends.</param>
    /// <param name="thick">How thick it is.</param>
    /// <param name="colour">The colour.</param>
    /// <param name="strength">How strongly it is seen, from nought to one.</param>
    /// <returns>The line.</returns>
    let private thread start finish thick colour strength =
        Line.create [
            Line.startPoint start
            Line.endPoint finish
            AttrBuilder<Line>.CreateProperty(Shape.StrokeProperty, paint colour, ValueNone)
            AttrBuilder<Line>.CreateProperty(Shape.StrokeThicknessProperty, thick, ValueNone)
            Line.opacity strength
        ]
        :> IView

    /// <summary>
    /// A flat shape with an edge.
    /// </summary>
    /// <param name="corners">Its corners, in order.</param>
    /// <param name="fill">The colour inside.</param>
    /// <param name="edge">The colour of the edge.</param>
    /// <param name="strength">How strongly it is seen, from nought to one.</param>
    /// <returns>The shape.</returns>
    let private sheet corners fill edge strength =
        Polygon.create [
            Polygon.points [ yield! corners ]
            AttrBuilder<Polygon>.CreateProperty(Shape.FillProperty, paint fill, ValueNone)
            AttrBuilder<Polygon>.CreateProperty(Shape.StrokeProperty, paint edge, ValueNone)
            AttrBuilder<Polygon>.CreateProperty(Shape.StrokeThicknessProperty, 1.25, ValueNone)
            Polygon.opacity strength
        ]
        :> IView

    /// <summary>
    /// The voices on a dial: a scale from nought to as many as this machine can sound, red at its end, the unit on its face, and a needle over it.
    /// </summary>
    /// <param name="left">Where its left side is.</param>
    /// <param name="top">How far down the top of its scale is.</param>
    /// <param name="foot">How far down the foot of its needle is.</param>
    /// <param name="sight">The board and its colours.</param>
    /// <returns>What is drawn.</returns>
    let private dial left top foot sight =
        let voices, tone = sight.Board.Voices, sight.Tone
        let knob = 5.0
        let across, down = left + dialWide / 2.0, foot - knob
        let reach = down - top

        let at share far =
            let angle = (share - 0.5) * Math.PI / 1.95
            Point(across + far * sin angle, down - far * cos angle)

        let arc from until thick colour strength =
            [ 0..15 ]
            |> List.map (fun step ->
                let along step = from + float step / 16.0 * (until - from)
                thread (at (along step) reach) (at (along (step + 1)) reach) thick colour strength)

        let mark (number, share) =
            let spot = at share (reach + 10.0)

            [ thread (at share (reach - 5.0)) (at share reach) 1.25 tone.Ink 0.8
              TextBlock.create [
                  TextBlock.text $"{number}"
                  TextBlock.fontSize 9.0
                  TextBlock.width 30.0
                  TextBlock.textAlignment TextAlignment.Center
                  TextBlock.foreground (paint tone.Quiet)
                  TextBlock.left (spot.X - 15.0)
                  TextBlock.top (spot.Y - 6.0)
              ] ]

        [ words left 10.0 62.0 12.0 tone.Ink 1.0 Board.polyphonyTitle
          words (left + 62.0) 10.0 (dialWide - 62.0) 12.0 tone.Quiet 1.0 (Board.voices voices)
          TextBlock.create [
              TextBlock.text Board.voicesUnit
              TextBlock.fontSize 11.0
              TextBlock.width dialWide
              TextBlock.textAlignment TextAlignment.Center
              TextBlock.foreground (paint tone.Ink)
              TextBlock.opacity 0.8
              TextBlock.left left
              TextBlock.top (down - 0.55 * reach - 7.0)
          ] ]
        @ arc 0.0 Board.strained 1.5 tone.Ink 0.75
        @ arc Board.strained 1.0 4.0 tone.Hot 0.9
        @ (Board.marks voices |> List.collect mark)
        @ [ thread (at voices.Swing 4.0 + Point(1.5, 2.0)) (at voices.Swing (reach - 3.0) + Point(1.5, 2.0)) 2.0 "#000000" 0.25
            thread (at voices.Swing 0.0) (at voices.Swing (reach - 2.0)) 1.75 tone.Hot 1.0
            box (across - knob) (down - knob) (2.0 * knob) (2.0 * knob) knob tone.Ink 1.0 ]

    /// <summary>
    /// A shape of glass: light where the light falls on it, up to the left, and nearly clear at its far side.
    /// </summary>
    /// <param name="corners">Its outline.</param>
    /// <param name="colour">Its colour.</param>
    /// <returns>The shape.</returns>
    let private glass corners colour =
        let shade = Color.Parse(string colour)
        let clear strength = Color.FromArgb(strength, shade.R, shade.G, shade.B)

        let shining =
            ImmutableRadialGradientBrush(
                gradientStops =
                    [| ImmutableGradientStop(0.0, clear 95uy)
                       ImmutableGradientStop(0.5, clear 40uy)
                       ImmutableGradientStop(1.0, clear 22uy) |],
                center = Nullable(RelativePoint(0.34, 0.24, RelativeUnit.Relative)),
                gradientOrigin = Nullable(RelativePoint(0.34, 0.24, RelativeUnit.Relative)),
                radiusX = Nullable(RelativeScalar(0.75, RelativeUnit.Relative)),
                radiusY = Nullable(RelativeScalar(0.75, RelativeUnit.Relative))
            )

        Polygon.create [
            Polygon.points [ yield! corners ]
            AttrBuilder<Polygon>.CreateProperty(Shape.FillProperty, shining, ValueNone)
            AttrBuilder<Polygon>.CreateProperty(Shape.StrokeProperty, ImmutableSolidColorBrush(clear 150uy), ValueNone)
            AttrBuilder<Polygon>.CreateProperty(Shape.StrokeThicknessProperty, 1.25, ValueNone)
        ]
        :> IView

    /// <summary>
    /// The room under its title, turned to the left and seen a little from above: the listener, who looks to the far left, in the middle of a ring at the height of the ears, a dome one can see through over them, and every
    /// channel of the output about them. Loudspeakers overhead stand on the dome, each with a line down to the ring. A
    /// loudspeaker swells with the level Fonia measures on its channel, a halo about it, and each strike sends a round out from it, as strong as that
    /// level. A part with a place of its own is a halo in the colour of its lane, with where it was a moment ago fading behind
    /// it, and a line to the ring while it is above or below; when no part has one, a wide halo stands where the sound is among the loudspeakers. Beside the room each channel has its bar;
    /// more channels than can be named stand as slim upright bars, numbered.
    /// </summary>
    /// <param name="sight">The board and its colours.</param>
    /// <returns>What is drawn.</returns>
    let private room sight =
        let apart = sight.Width * 0.28 |> max names |> min 148.0
        let radius = apart * 0.33
        let across, down = apart * 0.46, 100.0
        let far = sight.Width - dialWide

        let dialled, wide =
            match far - apart - 20.0 with
            | left when left >= 150.0 -> true, left
            | _ -> false, sight.Width - apart - 8.0

        let count = sight.Board.Output |> Option.map (_.Channels >> List.length) |> Option.defaultValue 0
        let columns = min ((count + 3) / 4) (int (wide / 150.0)) |> max 1
        let lines = (count + columns - 1) / columns |> max 1
        let broad = wide / float columns
        let pitch = 98.0 / float lines |> min 20.0
        let letters = pitch * 0.8 |> min 12.0
        let slight = 10.0 / float (max 10 count)

        let share mark =
            mark |> Board.loudness sight.Board |> Option.map _.Share |> Option.defaultValue 0.0

        let seen spot =
            let point = Board.seen spot
            across + point.Across * radius, down - point.Up * radius, point.Near

        let point spot =
            let x, y, _ = seen spot
            Point(x, y)

        let ring size above =
            [ 0..47 ]
            |> List.map (fun step -> float step * Math.PI / 24.0)
            |> List.map (fun turn -> point (size * sin turn, size * cos turn, above))

        let stem (right, front, above) colour strength =
            thread (point (right, front, 0.0)) (point (right, front, above)) 1.0 colour strength

        let marks = sight.Board.Output |> Option.map _.Channels |> Option.defaultValue []

        let ceiling =
            marks
            |> List.choose (fun mark ->
                match mark.Where with
                | At(right, front, above) when above > 0.2 -> Some(sqrt (right * right + front * front), above)
                | At _
                | Low
                | Unstated -> None)
            |> List.distinctBy (fun (size, above) -> round (size * 20.0), round (above * 20.0))
            |> List.filter (fun (size, _) -> size > 0.1)
            |> List.map (fun (size, above) -> sheet (ring size above) sight.Tone.Live sight.Tone.Live 0.14)

        let arch across' =
            [ -9 .. 8 ]
            |> List.map (fun step ->
                let along at = across' (sin (float at * Math.PI / 18.0)) (cos (float at * Math.PI / 18.0)) |> point
                thread (along step) (along (step + 1)) 1.0 sight.Tone.Live 0.28)

        let dome =
            glass (Board.dome |> List.map (fun spot -> Point(across + spot.Across * radius, down - spot.Up * radius))) sight.Tone.Live
            :: (arch (fun aside up -> aside, 0.0, up)) @ arch (fun aside up -> 0.0, aside, up)

        let ground =
            sheet (ring 1.0 0.0) sight.Tone.Lane sight.Tone.Quiet 0.7
            :: ([ (-1.0, 0.0, 0.0), (1.0, 0.0, 0.0); (0.0, -1.0, 0.0), (0.0, 1.0, 0.0) ]
                |> List.map (fun (start, finish) -> thread (point start) (point finish) 1.0 sight.Tone.Quiet 0.2))

        let speaker mark =
            match mark.Where with
            | At(right, front, above) ->
                let x, y, near = seen (right, front, above)
                let force = share mark
                let size = (8.0 + 7.0 * force) * slight * near

                let foot =
                    match above > 0.2 with
                    | true -> [ stem (right, front, above) sight.Tone.Live 0.45 ]
                    | false -> []

                foot
                @ halo x y ((10.0 + 15.0 * force) * slight * near) sight.Tone.Live (0.55 * force)
                  :: (sight.Board.Rounds
                      |> List.map (fun gone -> circle x y ((6.0 + 18.0 * gone) * slight * near) 1.5 sight.Tone.Live (0.8 * force * (1.0 - gone))))
                @ [ box (x - size / 2.0) (y - size / 2.0) size size 3.0 sight.Tone.Live (0.45 + 0.55 * force) ]
            | Low
            | Unstated -> []

        let mover { Mover.Lane = lane; Rightwards = right; Forwards = front; Upwards = height; Shine = shine; Trail = trail } =
            let colour = partly sight.Tone lane
            let x, y, near = seen (right, front, height)

            let foot =
                match abs height > 0.05 with
                | true ->
                    let under, below, _ = seen (right, front, 0.0)
                    [ stem (right, front, height) colour 0.7; box (under - 4.0) (below - 1.5) 8.0 3.0 1.5 colour 0.6 ]
                | false -> []

            (trail
             |> List.mapi (fun index spot ->
                 let x, y, near = seen spot
                 halo x y (near * (11.0 - 1.2 * float index)) colour (0.5 * shine * (1.0 - float index / 6.0))))
            @ foot
            @ [ halo x y (near * (13.0 + 9.0 * shine)) colour (0.75 * shine)
                circle x y (near * (5.0 + 4.0 * shine)) 1.25 colour (0.8 * shine)
                box (x - 3.5) (y - 3.5) 7.0 7.0 3.5 colour 1.0 ]

        let sound =
            match sight.Board.Movers, Board.gathered sight.Board with
            | _ :: _ as moving, _ -> moving |> List.sortBy (fun mover -> (Board.seen (mover.Rightwards, mover.Forwards, mover.Upwards)).Near) |> List.collect mover
            | [], None -> []
            | [], Some(spot, force) ->
                let x, y, _ = seen spot

                [ halo x y (18.0 + 20.0 * force + 5.0 * sight.Board.Pulse) sight.Tone.Warm (0.3 + 0.4 * force)
                  halo x y (7.0 + 5.0 * force) sight.Tone.Warm (0.4 + 0.5 * force) ]

        let label index mark =
            let left = apart + float (index / lines) * broad
            let middle = 93.0 + (float (index % lines) - float (lines - 1) / 2.0) * pitch
            let force = share mark
            let size = 6.0 + 7.0 * force
            let loud = mark |> Board.loudness sight.Board
            let told = loud |> Option.map Board.peak |> Option.defaultValue ""

            [ box (left + 7.0 - size / 2.0) (middle - size / 2.0) size size (size / 2.0) sight.Tone.Live (0.45 + 0.55 * force)
              level (left + 20.0) middle 74.0 letters sight.Tone.Ink 1.0 (Board.channel mark)
              level (left + broad - 50.0) middle 48.0 letters sight.Tone.Quiet 1.0 told ]
            @ (let count = int ((broad - 98.0 - 58.0) / cell) |> max 0
               let along at = Point(left + 98.0 + at, middle)

               (shades sight.Tone count
                |> List.filter (fun (from, until, _) -> until > from)
                |> List.map (fun (from, until, colour) -> cells 9.0 3.5 1.5 (float from * cell |> along) (float until * cell - 1.5 |> along) colour 0.16))
               @ meter sight.Tone 9.0 along count loud)

        let crowded () =
            let each, bars = sight.Board |> Board.crowded (int (wide / 6.0))
            let slot = wide / float (List.length bars) |> min 30.0
            let thick = slot * 0.7 |> min 12.0
            let foot = 118.0

            let ground =
                shades sight.Tone 10
                |> List.collect (fun (from, until, colour) ->
                    [ from .. until - 1 ]
                    |> List.map (fun row ->
                        let down = foot - float row * cell - 1.75
                        let left = apart + (slot - thick) / 2.0
                        cells 3.5 thick (slot - thick) (Point(left, down)) (Point(left + slot * float (List.length bars) - slot + thick, down)) colour 0.16))

            let told = [ 1; 2; 4; 8; 16; 32 ] |> List.find (fun every -> every = 32 || float every * slot >= 18.0)

            words apart 44.0 wide 12.0 sight.Tone.Ink 1.0 (Board.crowd each sight.Board)
            :: ground
            @ (bars
                |> List.mapi (fun index loud ->
                    let middle = apart + (float index + 0.5) * slot

                    let number =
                        match index % told with
                        | 0 -> [ level (middle - slot * 0.4 |> max apart) 125.0 (float told * slot) 9.0 sight.Tone.Quiet 1.0 $"{index * each + 1}" ]
                        | _ -> []

                    meter sight.Tone thick (fun at -> Point(middle, foot - at)) 10 loud @ number)
                |> List.concat)

        let channels =
            match sight.Board.Output with
            | None -> []
            | Some { Channels = [] } -> [ words apart 61.0 wide 13.0 sight.Tone.Quiet 1.0 Board.noOutput ]
            | Some output ->
                words apart 10.0 wide 12.0 sight.Tone.Ink 1.0 (Board.device output)
                :: words apart 27.0 wide 12.0 sight.Tone.Quiet 1.0 (Board.format output)
                :: (match lines <= 8 with
                   | true -> output.Channels |> List.mapi label |> List.concat
                   | false -> crowded ())

        let ears, overhead =
            marks
            |> List.sortBy (fun mark ->
                match mark.Where with
                | At(right, front, above) -> (Board.seen (right, front, above)).Near
                | Low
                | Unstated -> 0.0)
            |> List.partition (fun mark ->
                match mark.Where with
                | At(_, _, above) -> above <= 0.2
                | Low
                | Unstated -> true)

        let listener =
            let x, y, _ = seen (0.0, 0.16, 0.0)
            [ box (x - 2.0) (y - 2.0) 4.0 4.0 2.0 sight.Tone.Ink 1.0; box (across - 4.0) (down - 4.0) 8.0 8.0 4.0 sight.Tone.Ink 1.0 ]

        ground
        @ (ears |> List.collect speaker)
        @ listener
        @ dome
        @ ceiling
        @ (overhead |> List.collect speaker)
        @ sound
        @ words 0.0 10.0 apart 12.0 sight.Tone.Ink 1.0 Board.roomTitle
          :: channels
        @ (match dialled with
           | true ->
               let ups = Board.dome |> List.map _.Up
               sight |> dial far (down - List.max ups * radius) (down - List.min ups * radius)
           | false -> [])

    /// <summary>
    /// The parts and the room, in the width and the height there are.
    /// </summary>
    /// <param name="sight">The board, its colours and its size.</param>
    /// <returns>The page.</returns>
    /// <remarks>The page draws what it is given. It computes no note, no level and no bearing.</remarks>
    /// <example><code>{ Board = board; Tone = Page.dark; Width = 480.0; Height = 520.0 } |> Page.view</code></example>
    let view sight =
        let count = List.length sight.Board.Lanes
        let free = sight.Height - roomHigh - scale - 8.0

        let high =
            match count with
            | 0 -> 0.0
            | lanes -> free / float lanes - gap |> max 24.0 |> min 92.0

        let used = scale + float count * (high + gap)
        let wide = sight.Width - names

        let upright at thick strength =
            box (names + 3.0 + at * (wide - 6.0) - thick / 2.0) scale thick (used - gap - scale) 0.0 sight.Tone.Ink strength

        let parts =
            match sight.Board.Lanes with
            | [] -> [ words 0.0 4.0 sight.Width 14.0 sight.Tone.Quiet 1.0 Board.nothingPlayed ]
            | lanes ->
                let bars = [ 0 .. Board.barsShown - 1 ] |> List.map (fun bar -> bar, float bar / float Board.barsShown)

                (bars
                 |> List.map (fun (bar, at) ->
                     let across = names + 3.0 + at * (wide - 6.0)
                     words across 2.0 60.0 11.0 sight.Tone.Quiet 1.0 $"Bar {sight.Board.First + bar}"))
                @ (lanes |> List.mapi (lane sight high) |> List.concat)
                @ (bars |> List.tail |> List.map (fun (_, at) -> upright at 1.0 0.2))
                @ [ upright sight.Board.Head 8.0 (0.05 + 0.1 * sight.Board.Pulse)
                    upright sight.Board.Head 1.5 0.9 ]

        DockPanel.create [
            DockPanel.children [
                Canvas.create [
                    Canvas.dock Dock.Bottom
                    Canvas.height roomHigh
                    Canvas.children (box 0.0 0.0 sight.Width 1.0 0.0 sight.Tone.Line 1.0 :: room sight)
                ]
                ScrollViewer.create [
                    ScrollViewer.content (
                        Canvas.create [
                            Canvas.height used
                            Canvas.verticalAlignment Avalonia.Layout.VerticalAlignment.Top
                            Canvas.children parts
                        ]
                    )
                ]
            ]
        ]
