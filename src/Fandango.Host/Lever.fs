namespace Fandango.Host

open System
open Fandango.Scene
open Fandango.Stage
open Avalonia
open Avalonia.Controls
open Avalonia.Input
open Avalonia.Interactivity
open Avalonia.Media
open AvaloniaEdit
open AvaloniaEdit.Document
open AvaloniaEdit.Rendering

/// <summary>
/// What an editor over the script needs of the window it opens in.
/// </summary>
type LeverNeeds =
    {
        /// Tells the time, in seconds.
        Clock: unit -> float
        /// The colours of the theme.
        Tone: unit -> Tone
        /// The names by which notes are shown.
        Notation: unit -> Notation
        /// Whether a song sounds.
        Sounding: unit -> bool
        /// The colour of a part, by its name, and the notes it struck: the key of each, if it has one, and how long ago, in beats.
        Part: string -> Color * (int option * float) list
        /// Asks the player for the notes of a volume or a place, given the script to ask with.
        Reach: string -> unit
        /// Plays them at another volume or from another spot at once.
        Move: Held -> unit
        /// What is known of the sound now.
        Board: unit -> Board
        /// Gives the script to the player.
        Give: unit -> unit
        /// Closes whatever else is open over the script.
        Clear: unit -> unit
        /// Asks for frames to be drawn.
        Wake: unit -> unit
        /// Whether the slider of a number is kept on show, or nothing for a number that cannot be.
        Pinned: Fader -> bool option
        /// Keeps the slider of a number on show, or no longer.
        Pin: Fader -> unit
        /// Whether the finger that was just lifted held a slider in the script, which is no touch of the script itself. It is told once.
        Spared: unit -> bool
    }

/// <summary>
/// An editor over the script, a fader, a keyboard, a dome or the rows of a tracker page, as the window sees it.
/// </summary>
type Lever =
    {
        /// What it is drawn on. It is laid over the script and over what stands beside it, so that there is room for a finger.
        View: Control
        /// Whether one is open.
        Busy: unit -> bool
        /// Whether it is on its way, so that frames are needed.
        Moving: unit -> bool
        /// Draws the next frame.
        Frame: unit -> unit
        /// Hears what the player tells.
        Hear: Report -> unit
        /// Drops it, before another script is shown.
        Drop: unit -> unit
        /// The value to be lit in the script, and how strongly.
        Marked: unit -> (int * int * float) option
    }

module Lever =

    let private birth = 0.9

    let private leave = 0.24

    /// <summary>
    /// The fader that opens over the volumes of a script, the keyboard that opens over its notes, the dome that opens over its places, and the rows of its tracker pages.
    /// </summary>
    /// <param name="needs">What it needs of the window.</param>
    /// <param name="script">The editor of the script.</param>
    /// <returns>The editor, closed.</returns>
    /// <remarks>
    /// A click on a volume opens it, and F3 where the caret stands. The mouse moves it, and what it moves to is heard at once. The script is written when the hand lets go, as one step that can be undone.
    /// Opened with F3 it has the keys: the arrows move it, finely with Shift, Enter keeps and Escape puts back.
    /// A note is written as it is chosen, because it can only be heard from the script. With the keys an exclamation mark accents it, a tilde holds it for a step more and a full stop makes it a rest.
    /// A sound is led over the floor by its shadow, and lifted by the handle over it, by the scale beside the room or with the wheel. With the keys the arrows lead it, Page Up and Page Down lift it, and Tab turns the room to be seen from above.
    /// The border of the keyboard, or F3 once more, opens the whole row of a tracker page or all the steps of a text. A row opens as well with a click between the notes of a page. A finger pushes the rows up and down. After a click in it, or with F3, the letters of the computer are the keys of the piano, Delete empties, a full stop ends the note, and Tab goes to the next channel.
    /// </remarks>
    /// <example><code>script |> Lever.over needs</code></example>
    let over needs script =
        let script = script :> TextEditor
        let area = script.TextArea
        let view = area.TextView
        let image = Image(Stretch = Stretch.None)
        let ground = Panel(ClipToBounds = true)
        ground.Children.Add image
        let grip = ref None
        let closing = ref None
        let opened = ref 0.0
        let grown = ref Motion.resting
        let lean = ref Motion.resting
        let holding = ref false
        let keyed = ref false
        let writing = ref false
        let light = ref (Point(0.0, 0.0))
        let hinted = ref None
        let looking = ref Motion.resting
        let pointed = ref None
        let taken = ref None
        let haunt = ref (Motion.resting, Motion.resting, Motion.resting)
        let gliding = ref Motion.resting
        let sliding = ref Motion.resting
        let hovering = ref None
        let reached = ref None
        let grasped = ref None
        let beside = ref (0.0, 0.0)
        let turning = ref None
        let twisted = ref None
        let strewn = ref None
        let carried = ref None
        let shoved = ref None
        let dialled = ref None
        let handled = ref None
        let shaping = ref (None, None)
        let painting = ref None
        let lifted = ref None
        let pushing = ref None
        let origin = ref None
        let still place = { Motion.resting with Place = place; Aim = place }
        let near () = Slab.enlarged ground.Bounds.Size
        let page () = ground.Bounds.Size / near ()

        let where event =
            (event :> PointerEventArgs).GetPosition ground / near ()

        let rects held =
            let from, count = Hand.span held
            view.EnsureVisualLines()
            BackgroundGeometryBuilder.GetRectsForSegment(view, TextSegment(StartOffset = from, Length = count)) |> List.ofSeq

        let leaning held =
            match held with
            | Volume { Subject = fader }
            | Amount fader -> fader |> Fader.along fader.Stands
            | Note key -> Key.lamp key
            | Row roll -> roll |> Roll.key |> Key.lamp
            | Stepped grid -> float grid.Step
            | Shaped _ -> 0.0
            | Ringed ring -> float ring.Turn
            | Laid suite -> float suite.Held
            | Dialled rack ->
                let _, fader = Rack.held rack
                fader |> Fader.along fader.Stands
            | Place _ -> 0.0

        let seen held =
            match held with
            | Volume _
            | Shaped _
            | Ringed _
            | Dialled _
            | Laid _
            | Amount _ -> 0.0
            | Note key -> float key.Lowest
            | Row roll -> float roll.Lowest
            | Stepped grid -> float grid.Lowest
            | Place grip -> Perch.tilted grip.Subject

        let haunted change held =
            match held with
            | Place grip ->
                let right, front, above = Board.drawn grip.Subject.Stands
                let aside, away, height = !haunt
                haunt := aside |> change right, away |> change front, height |> change above
            | Volume _
            | Note _
            | Row _
            | Stepped _
            | Shaped _
            | Ringed _
            | Dialled _
            | Laid _
            | Amount _ -> ()

        let rolled change held =
            match held with
            | Row roll ->
                gliding := !gliding |> change (float roll.Row)
                sliding := !sliding |> change (float (Rollplate.leftmost (page ()) roll))
            | Place grip -> sliding := !sliding |> change (Domeplate.fitted grip.Subject)
            | Volume _
            | Note _
            | Stepped _
            | Shaped _
            | Ringed _
            | Dialled _
            | Laid _
            | Amount _ -> ()

        let placed held =
            let page, near = Rect(size = page ()), near ()

            match rects held, view.TranslatePoint(Point(0.0, 0.0), ground) |> Option.ofNullable with
            | first :: _, Some corner when first.Bottom > 0.0 && first.Top < view.Bounds.Height ->
                let wide =
                    match Hand.rowed held with
                    | true -> first.Width
                    | false -> min 90.0 first.Width

                let own = Rect((first.X + corner.X) / near, (first.Y + corner.Y) / near, wide / near, first.Height / near)

                match !origin, Hand.placed held with
                | Some first, true -> Some { Page = page.Size; Number = first }
                | _, _ -> Some { Page = page.Size; Number = own }
            | _, _ when Hand.whole held -> Some { Page = page.Size; Number = Rect(page.Width / 2.0 - 60.0, page.Height / 2.0 - 10.0, 120.0, 20.0) }
            | _, _ -> None

        let clear () =
            grip := None
            closing := None
            holding := false
            keyed := false
            origin := None
            strewn := None
            carried := None
            image.Source <- null
            view.InvalidateLayer KnownLayer.Background

        let ask () =
            match !grip, needs.Sounding() with
            | Some held, true ->
                held
                |> Hand.asking script.Text
                |> Option.iter (fun (asked, held) ->
                    grip := Some held
                    needs.Reach asked)
            | Some _, false
            | None, _ -> ()

        let keep () =
            match !grip |> Option.bind (Hand.kept script.Text) with
            | None -> ()
            | Some(put, held) ->
                writing := true
                area.Document.Replace(put.Start, put.Gone, put.Put)
                writing := false
                grip := Some held
                held |> rolled (Motion.drawn (needs.Clock()))

                match needs.Sounding() with
                | true -> needs.Give()
                | false -> ()

        let shut () =
            match !grip, !closing with
            | Some _, None ->
                keep ()
                holding := false
                keyed := false
                origin := None
                closing := Some(needs.Clock())
                needs.Wake()
            | Some _, Some _
            | None, _ -> ()

        let move sprung change =
            match !grip, !closing with
            | Some held, None ->
                let moved = change held

                match moved = held with
                | true -> ()
                | false ->
                    grip := Some moved

                    match held, moved with
                    | Laid before, Laid after when before.Things <> after.Things -> strewn := Some(before, needs.Clock())
                    | _, _ -> ()

                    let aim = leaning moved

                    let onward =
                        match held, moved with
                        | Dialled before, Dialled after -> before.Held = after.Held
                        | _, _ -> true

                    lean :=
                        match sprung && onward with
                        | true -> !lean |> Motion.drawn (needs.Clock()) aim
                        | false -> { Motion.resting with Place = aim; Aim = aim; Since = needs.Clock() }

                    looking := !looking |> Motion.drawn (needs.Clock()) (seen moved)
                    moved |> haunted (Motion.drawn (needs.Clock()))
                    moved |> rolled (Motion.drawn (needs.Clock()))
                    moved |> Hand.heard |> Option.iter needs.Move

                needs.Wake()
            | Some _, Some _
            | None, _ -> ()

        let follow () =
            match !grip with
            | Some held when Hand.rowed held -> script.ScrollToLine(area.Document.GetLineByOffset(fst (Hand.span held)).LineNumber)
            | Some _
            | None -> ()

        let widen withKeys =
            match !grip, !grip |> Option.bind placed with
            | Some(Note _ as held), Some there ->
                let wide = held |> Hand.widened script.Text

                match Hand.whole wide, held with
                | true, Note key ->
                    origin := Some(Keyplate.beside key there)
                    grip := Some wide
                    keyed := withKeys
                    holding := false
                    opened := needs.Clock()
                    grown := { Motion.resting with Place = 0.35; Aim = 0.35 } |> Motion.drawn (needs.Clock()) 1.0
                    lean := still (leaning wide)
                    looking := still (seen wide)
                    wide |> rolled (fun aim _ -> still aim)
                    hovering := None
                    needs.Wake()
                | _, _ -> ()
            | _, _ -> ()

        let openAt withKeys found =
            let wide = found |> Hand.widened script.Text

            match !grip, !closing with
            | Some held, None when (held |> Hand.joined found).IsSome || Hand.whole held && (held |> Hand.joined wide).IsSome ->
                let twice = withKeys && !keyed
                move true (fun held -> held |> Hand.joined found |> Option.orElse (held |> Hand.joined wide) |> Option.defaultValue held)
                keyed := withKeys || !keyed && Hand.whole held

                match twice with
                | true -> widen true
                | false -> ()

                true
            | _, _ ->
                keep ()
                clear ()

                match placed found with
                | None -> false
                | Some there ->
                    let share, lowest = leaning found, seen found
                    needs.Clear()
                    grip := Some found
                    keyed := withKeys
                    opened := needs.Clock()
                    grown := Motion.resting |> Motion.drawn (needs.Clock()) 1.0
                    lean := still share
                    looking := still lowest
                    found |> haunted (fun aim _ -> still aim)
                    found |> rolled (fun aim _ -> still aim)
                    pointed := None
                    hovering := None
                    light := there.Number.TopLeft + Vector(-40.0, -60.0)
                    ask ()
                    needs.Wake()
                    true

        let grooving held =
            let asked = Some(held, script.Text)

            match fst !shaping = asked with
            | true -> ()
            | false -> shaping := asked, held |> Hand.grooving script.Text

            snd !shaping

        let seated held there =
            match held with
            | Amount _ when Hand.timed held -> there, Dialplate.beside there
            | Amount _ when (grooving held).IsSome -> there, Faceplate.over there
            | Volume _
            | Amount _ -> there, Faceplate.beside there
            | Note key -> there, Keyplate.beside key there
            | Stepped grid -> { there with Number = !origin |> Option.defaultValue there.Number }, Gridplate.beside there grid
            | Place _ -> there, Domeplate.beside there
            | Shaped _ -> there, Curveplate.beside there
            | Ringed _ -> there, Ringplate.beside there
            | Laid suite -> there, Suiteplate.beside there suite
            | Dialled rack -> there, Rackplate.beside there rack
            | Row roll -> { there with Number = !origin |> Option.defaultValue there.Number }, Rollplate.beside there.Page roll

        let tacked held size =
            let before =
                match Hand.sharing held with
                | true -> 1
                | false -> 0

            held |> Hand.numbered |> Option.bind needs.Pinned |> Option.map (fun kept -> Slab.tack before size, kept)

        let pinning place =
            match !grip, !grip |> Option.bind placed with
            | Some held, Some there ->
                let _, until = seated held there

                match tacked held until.Size with
                | Some(rect, _) -> rect.Contains(Point.op_Subtraction (place, until.TopLeft))
                | None -> false
            | _, _ -> false

        let pin () =
            keep ()
            !grip |> Option.bind Hand.numbered |> Option.iter needs.Pin
            needs.Wake()

        let shutting place =
            match !grip, !grip |> Option.bind placed with
            | Some held, Some there ->
                let _, until = seated held there
                (until.Size |> Slab.shutting Slab.corner).Contains(Point.op_Subtraction (place, until.TopLeft))
            | _, _ -> false

        let growth now =
            match !closing with
            | None -> !grown |> Motion.sprung now |> fst
            | Some since -> 1.0 - Motion.eased since leave now

        let frame () =
            let now = needs.Clock()

            match !grip, !closing with
            | Some _, Some since when now - since >= leave -> clear ()
            | Some held, _ ->
                match placed held with
                | None ->
                    keep ()
                    clear ()
                | Some there ->
                    let colour, struck = held |> Hand.part |> needs.Part
                    let said = held |> Hand.said (needs.Sounding()) |> Notation.told (needs.Notation())

                    let beginning, until = seated held there

                    let slab =
                        { Tone = needs.Tone()
                          Notation = needs.Notation()
                          Colour = colour
                          Ground = beginning
                          Until = until
                          Grown = growth now
                          Light = !light
                          Struck = struck |> List.map snd
                          Tack = tacked held until.Size }

                    let ringing = struck |> List.choose (fun (key, age) -> key |> Option.map (fun key -> key, age))

                    let print =
                        match held with
                        | Amount fader when Hand.timed held ->
                            Dialplate.drawn
                                { Slab = slab
                                  Fader = fader
                                  Hand = !lean |> Motion.sprung now |> fst |> max 0.0 |> min 1.0
                                  Now = now }
                        | Volume { Subject = fader }
                        | Amount fader ->
                            Faceplate.drawn
                                { Slab = slab
                                  Fader = fader
                                  Said = said
                                  Thumb = !lean |> Motion.sprung now |> fst |> max 0.0 |> min 1.0
                                  Held = !holding
                                  Groove = grooving held }
                        | Note key ->
                            Keyplate.drawn
                                { Slab = slab
                                  Key = key
                                  Said = said
                                  Lamp = !lean |> Motion.sprung now |> fst
                                  View = !looking |> Motion.sprung now |> fst |> max 0.0
                                  Over = !pointed
                                  Edged = key |> Keyplate.edged (!light).X (!light).Y there
                                  Ringing = ringing }
                        | Stepped grid ->
                            Gridplate.drawn
                                { Slab = { slab with Ground = { slab.Ground with Page = there.Page } }
                                  Grid = grid
                                  Said = said
                                  Hand = !lean |> Motion.sprung now |> fst |> max 0.0 |> min (float (List.length (Grid.steps grid) - 1))
                                  View = !looking |> Motion.sprung now |> fst |> max 0.0
                                  Over = !grasped
                                  Ringing = ringing }
                        | Shaped curve ->
                            Curveplate.drawn
                                { Slab = slab
                                  Curve = curve
                                  Said = said
                                  Held = !holding }
                        | Ringed ring ->
                            Ringplate.drawn
                                { Slab = slab
                                  Ring = ring
                                  Turned = !lean |> Motion.sprung now |> fst
                                  Over = !twisted
                                  Held = !holding && (!turning).IsSome }
                        | Laid suite ->
                            let names = suite.Offers |> List.map fst

                            let paint says =
                                match suite.Of with
                                | Blocks.Parts -> (string says).Split(' ')[0] |> needs.Part |> fst
                                | Blocks.Sections
                                | Blocks.Bars -> names |> List.tryFindIndex ((=) says) |> Option.defaultValue 0 |> Page.partly (needs.Tone()) |> Color.Parse

                            Suiteplate.drawn
                                { Slab = { slab with Ground = { slab.Ground with Page = there.Page } }
                                  Suite = suite
                                  Before = !strewn |> Option.map (fun (before, since) -> before, Motion.eased since 0.28 now) |> Option.defaultValue (suite, 1.0)
                                  Carried = !carried |> Option.map fst
                                  Over = !shoved
                                  Paint = paint }
                        | Dialled rack ->
                            Rackplate.drawn
                                { Slab = slab
                                  Rack = rack
                                  Said = said
                                  Hand = !lean |> Motion.sprung now |> fst |> max 0.0 |> min 1.0
                                  Over = !handled
                                  Held = !holding }
                        | Row roll ->
                            let at spring = spring |> Motion.sprung now |> fst

                            let lane name =
                                let colour, struck = needs.Part name
                                colour, Slab.felt { slab with Struck = struck |> List.map snd }

                            Rollplate.drawn
                                { Slab = slab
                                  Roll = roll
                                  Middle = at !gliding |> max 0.0 |> min (float (Roll.rows roll - 1))
                                  Slid = at !sliding
                                  Lamp = at !lean
                                  View = at !looking |> max 0.0
                                  Lanes = roll.Parts |> List.map lane
                                  Over = !hovering
                                  Ringing = ringing }
                        | Place grip ->
                            let right, front, above = !haunt
                            let at spring = spring |> Motion.sprung now |> fst

                            Domeplate.drawn
                                { Slab = slab
                                  Perch = grip.Subject
                                  Said = said
                                  Board = needs.Board()
                                  Tilt = at !looking |> max 0.0 |> min 1.0
                                  Radius = at !sliding
                                  Haunt = at right, at front, at above
                                  Held = !holding
                                  Open = now - !opened }

                    Automation.AutomationProperties.SetName(image, $"{Hand.title held} {held |> Hand.shown |> Notation.told (needs.Notation())}")
                    let whole, near = ground.Bounds.Size, near ()

                    image.Source <-
                        { new IImage with
                            /// <summary>
                            /// As large as the page.
                            /// </summary>
                            member _.Size = whole

                            /// <summary>
                            /// Draws the editor.
                            /// </summary>
                            /// <param name="drawing">What is drawn on.</param>
                            /// <param name="_source">The part of it asked for.</param>
                            /// <param name="_target">Where it goes.</param>
                            member _.Draw(drawing, _source, _target) =
                                use _ = drawing.PushTransform(Matrix.CreateScale(near, near))
                                print drawing }
            | None, _ -> ()

        let under place =
            let away = Point(view.ScrollOffset.X, view.ScrollOffset.Y)

            view.GetPositionFloor(place + away)
            |> Option.ofNullable
            |> Option.bind (fun position -> area.Document.GetOffset position.Location |> Hand.at script.Text)
            |> Option.bind (fun found ->
                let on around held = rects held |> List.exists (fun rect -> rect.Inflate(Thickness(horizontal = 3.0, vertical = around)).Contains place)
                let wide = found |> Hand.widened script.Text

                let around =
                    match Hand.rowed wide with
                    | true -> view.DefaultLineHeight
                    | false -> 2.0

                match on 2.0 found, Hand.whole wide && on around wide with
                | true, _ -> Some found
                | false, true -> Some wide
                | false, false -> None)

        let doing reach =
            match reach with
            | Undoes ->
                move true Hand.putBack
                keep ()
            | Does poke ->
                move true (Hand.rolling (Roll.poked poke))
                follow ()

        let pulled fresh event =
            let event = event :> PointerEventArgs
            let place = where event

            let step =
                match event.KeyModifiers.HasFlag KeyModifiers.Shift with
                | true -> Fader.fine
                | false -> Fader.coarse

            match !grip, !grip |> Option.bind placed with
            | Some(Amount _ as held), Some there when Hand.timed held ->
                keyed := true

                match fresh, there |> Dialplate.tapping place with
                | true, true ->
                    holding := false
                    move true (Hand.fading (Fader.tapped (needs.Clock())))
                    keep ()
                | true, false
                | false, _ -> move fresh (Hand.fading (Fader.pulled step (there |> Dialplate.along place)))
            | Some(Volume { Subject = fader } | Amount fader), Some there ->
                keyed := !keyed || !grip |> Option.exists Hand.prompt
                move (fresh || Fader.stepping fader) (Hand.fading (Fader.pulled step (fader |> Faceplate.drawnTo place.X there)))
            | Some(Note key), Some there when fresh && key |> Keyplate.edged place.X place.Y there -> widen true
            | Some(Shaped curve), Some there ->
                keyed := true

                match fresh with
                | true ->
                    let point, apart = curve |> Curveplate.taken place there
                    beside := apart
                    move true (Hand.shaping (Curve.holding point))
                | false -> ()

                let across, up = there |> Curveplate.under place
                let aside, above = !beside
                move true (Hand.shaping (Curve.led step (across + aside, up + above)))
            | Some(Ringed ring), Some there ->
                keyed := true

                match ring |> Ringplate.touched place there, fresh, !turning with
                | Some(Twist.Rim step), true, _ -> turning := Some(ring, step)
                | Some(Twist.Rim step), false, Some(first, from) -> move true (Hand.spinning (fun _ -> first |> Ring.spun (Spin.Turn(int (round (step - from))))))
                | Some(Twist.Spins spin), true, _ ->
                    holding := false
                    move true (Hand.spinning (Ring.spun spin))
                    keep ()
                | Some Twist.Resets, true, _ ->
                    holding := false
                    move true Hand.putBack
                    keep ()
                | None, true, _ -> holding := false
                | _, false, _ -> ()
            | Some(Dialled rack), Some there when fresh ->
                keyed := true

                match rack |> Rackplate.touched place there with
                | Some(Turn.Dial index) ->
                    move true (Hand.dialling (Rack.holding index))
                    let _, fader = rack |> Rack.holding index |> Rack.held
                    dialled := Some(fader |> Fader.along fader.Stands, Point(place.X, place.Y))
                | Some(Turn.Leaf index) ->
                    holding := false
                    move true (Hand.dialling (Rack.holding index))
                | Some Turn.Resets ->
                    holding := false
                    move true Hand.putBack
                    keep ()
                | None -> holding := false
            | Some(Dialled _), Some _ ->
                !dialled
                |> Option.iter (fun (first, from) ->
                    let share = first |> Rackplate.turned (place.X - from.X, from.Y - place.Y)
                    move true (Hand.dialling (Rack.moved (Fader.pulled step share))))
            | Some(Laid suite), Some there when fresh ->
                keyed := true

                match suite |> Suiteplate.touched place there with
                | Some(Plank.Grabs index) ->
                    move true (Hand.suiting (Suite.shoved (Shove.Hold index)))

                    match suite.Of with
                    | Blocks.Parts -> ()
                    | Blocks.Sections
                    | Blocks.Bars ->
                        let from, wide = suite |> Suite.spans |> List.item index
                        let middle = from + wide / 2.0
                        carried := Some(middle, (suite |> Suiteplate.along place there) - middle)
                | Some(Plank.Shoves shove) ->
                    holding := false
                    move true (Hand.suiting (Suite.shoved shove))
                    keep ()
                | Some Plank.Resets ->
                    holding := false
                    move true Hand.putBack
                    keep ()
                | None -> holding := false
            | Some(Laid suite), Some there ->
                match !carried with
                | Some(_, apart) ->
                    let middle = (suite |> Suiteplate.along place there) - apart
                    carried := Some(middle, apart)
                    move true (Hand.suiting (Suite.shoved (Shove.To(suite |> Suite.nearest middle))))
                | None -> ()
            | Some(Stepped grid), Some there when fresh ->
                keyed := true
                painting := None
                lifted := None

                match grid |> Gridplate.touched place there with
                | Some(Dabs(Paint(step, value)) as grasp) ->
                    painting := Some(step, value)
                    grasped := Some grasp
                    move true (Hand.dabbing (Grid.dabbed (Paint(step, value))))
                | Some(Dabs(Dab.Key(step, number))) ->
                    let there = grid |> Grid.dabbed (Dab.Step step)
                    painting := Some(step, number)

                    match Grid.downs there |> List.exists (fun key -> key.Number = number) with
                    | true ->
                        lifted := Some(step, number)
                        move true (Hand.dabbing (fun _ -> { there with Pitch = number }))
                    | false -> move true (Hand.dabbing (Grid.dabbed (Dab.Key(step, number))))
                | Some(Dabs dab) ->
                    holding := false
                    move true (Hand.dabbing (Grid.dabbed dab))
                    keep ()
                | Some Returns ->
                    holding := false
                    move true Hand.putBack
                    keep ()
                | None -> holding := false
            | Some(Stepped grid), Some there ->
                let step, down = grid |> Gridplate.nearest place there

                match !painting, grid.Sort with
                | Some(from, number), Notes when step <> from || (!lifted).IsNone ->
                    lifted := None
                    painting := Some(from, number)

                    match step > from || (Grid.downs grid |> List.exists (fun key -> key.Held > 0)) with
                    | true -> move true (Hand.dabbing (Grid.dabbed (Dab.Hold(max 0 (step - from)))))
                    | false -> ()
                | Some(_, _), Notes -> ()
                | Some(_, _), Strengths -> move true (Hand.dabbing (Grid.dabbed (Paint(step, int (round (100.0 * (1.0 - down)))))))
                | Some(last, value), (Hits | Pedal) when last <> step ->
                    painting := Some(step, value)
                    move true (Hand.dabbing (Grid.dabbed (Paint(step, value))))
                | Some _, _
                | None, _ -> ()
            | Some(Row roll), Some there when fresh ->
                keyed := true
                let reach = roll |> Rollplate.touched place there.Page

                match roll |> Rollplate.pushed place there.Page with
                | true -> pushing := Some(place, roll, reach)
                | false ->
                    pushing := None
                    reached := reach
                    reach |> Option.iter doing
            | Some(Row roll), Some there ->
                match !pushing, roll |> Rollplate.touched place there.Page with
                | Some(from, first, reach), _ ->
                    let across, down = place.X - from.X, place.Y - from.Y

                    match reach.IsSome && abs across < 9.0 && abs down < 9.0 with
                    | true -> ()
                    | false ->
                        pushing := Some(from, first, None)
                        let row, channel = first.Row - int (round (down / Rollplate.each)), first.Channel - int (round (across / 90.0))
                        doing (Does(Poke.Go(row, channel, roll.Column)))
                | None, (Some(Does(Poke.Press _ | Poke.Volume _)) as reach) when reach <> !reached ->
                    reached := reach
                    reach |> Option.iter doing
                | None, _ -> ()
            | Some(Note key), Some there ->
                match key |> Keyplate.touched place.X place.Y there, fresh with
                | Some(Press number), true ->
                    reached := Some(Does(Poke.Press number))
                    move true (Hand.tapping number)
                | Some(Press number), false when !reached = Some(Does(Poke.Press number)) -> ()
                | Some(Press number), false ->
                    reached := None
                    move true (Hand.touching (Press number))
                | Some touch, true ->
                    holding := false
                    move true (Hand.touching touch)
                    keep ()
                | Some _, false
                | None, _ -> ()
            | Some(Place grip), Some there ->
                match fresh with
                | true -> taken := Some(grip.Subject |> Domeplate.taken place there)
                | false -> ()

                match !taken, fresh with
                | Some Side, true ->
                    holding := false
                    move true (Hand.placing Perch.turned)
                | Some(Hop number), true ->
                    keep ()
                    origin := Some there.Number
                    move true (Hand.hopping number script.Text)
                    ask ()
                    taken := Some(grip.Subject |> Perch.hopped number script.Text |> Domeplate.taken place there)
                    view.InvalidateLayer KnownLayer.Background
                | Some(Shadow apart), true when apart <> Vector(0.0, 0.0) -> ()
                | Some(Handle _), true -> ()
                | Some hold, _ -> move true (Hand.placing (Domeplate.pulled hold place there))
                | None, _ -> ()
            | _, _ -> ()

        image.PointerPressed.Add(fun event ->
            event.Handled <- true

            match event.GetCurrentPoint(image).Properties.IsLeftButtonPressed, !closing with
            | true, None when shutting (where event) -> shut ()
            | true, None when pinning (where event) -> pin ()
            | true, None ->
                holding := true
                event.Pointer.Capture image
                pulled true event
            | true, Some _
            | false, _ -> ())

        image.PointerMoved.Add(fun event ->
            light := where event

            pointed :=
                match !grip, !grip |> Option.bind placed with
                | Some(Note key), Some there -> key |> Keyplate.touched (!light).X (!light).Y there
                | _, _ -> None

            hovering :=
                match !grip, !grip |> Option.bind placed with
                | Some(Row roll), Some there -> roll |> Rollplate.touched !light there.Page
                | _, _ -> None

            grasped :=
                match !grip, !grip |> Option.bind placed with
                | Some(Stepped grid), Some there -> grid |> Gridplate.touched !light there
                | _, _ -> None

            shoved :=
                match !grip, !grip |> Option.bind placed with
                | Some(Laid suite), Some there -> suite |> Suiteplate.touched !light there
                | _, _ -> None

            twisted :=
                match !grip, !grip |> Option.bind placed with
                | Some(Ringed ring), Some there -> ring |> Ringplate.touched !light there
                | _, _ -> None

            handled :=
                match !grip, !grip |> Option.bind placed with
                | Some(Dialled rack), Some there -> rack |> Rackplate.touched !light there
                | _, _ -> None

            needs.Wake()

            match !holding with
            | true -> pulled false event
            | false -> ())

        image.PointerReleased.Add(fun event ->
            event.Handled <- true

            match !holding with
            | true ->
                holding := false
                let tapped = !pushing |> Option.bind (fun (_, _, reach) -> reach)
                pushing := None
                tapped |> Option.iter doing
                let risen = !lifted
                lifted := None
                risen |> Option.iter (fun touch -> move true (Hand.dabbing (Grid.dabbed (Dab.Key touch))))
                turning := None
                carried := None
                dialled := None
                keep ()
                needs.Wake()
            | false -> ())

        image.PointerWheelChanged.Add(fun event ->
            event.Handled <- true
            let turned = sign event.Delta.Y
            let place = where event

            move true (fun held ->
                match held, turned with
                | Row roll, _ when roll |> Rollplate.pushed place (page ()) -> held |> Hand.nudged false 0 turned
                | Row _, 0 -> held
                | Row _, _ -> held |> Hand.leapt false turned
                | (Volume _ | Amount _), 0 -> held
                | (Volume _ | Amount _), _ -> held |> Hand.fading (Fader.stepped Fader.fine (turned * 5))
                | Place _, _ -> held |> Hand.leapt false turned
                | Dialled rack, _ ->
                    match !grip |> Option.bind placed |> Option.bind (fun there -> rack |> Rackplate.touched place there) with
                    | Some(Turn.Dial index) -> held |> Hand.dialling (Rack.holding index) |> Hand.nudged true (5 * turned) 0
                    | Some(Turn.Leaf _ | Turn.Resets)
                    | None -> held
                | (Shaped _ | Ringed _ | Laid _), _ -> held |> Hand.nudged false 0 turned
                | Stepped grid, _ when grid.Sort = Notes -> held |> Hand.dabbing (Grid.dabbed (Dab.Octave turned))
                | Stepped _, _ -> held |> Hand.nudged false 0 turned
                | Note _, 1 -> held |> Hand.touching Higher
                | Note _, -1 -> held |> Hand.touching Lower
                | Note _, _ -> held)

            follow ()
            keep ())

        view.PointerMoved.Add(fun event ->
            let found = under (event.GetPosition view) |> Option.map Hand.span

            match found = !hinted with
            | true -> ()
            | false ->
                hinted := found

                view.Cursor <-
                    match found with
                    | Some _ -> new Cursor(StandardCursorType.Hand)
                    | None -> null

                view.InvalidateLayer KnownLayer.Background)

        view.PointerExited.Add(fun _ ->
            hinted := None
            view.InvalidateLayer KnownLayer.Background)

        let released event =
            let event = event :> PointerReleasedEventArgs

            match event.InitialPressMouseButton, event.KeyModifiers, area.Selection.IsEmpty with
            | _, _, _ when needs.Spared() -> ()
            | MouseButton.Left, KeyModifiers.None, true ->
                match under (event.GetPosition view) with
                | Some found when openAt false found -> ()
                | Some _
                | None -> shut ()
            | _, _, _ -> shut ()

        area.AddHandler(InputElement.PointerReleasedEvent, EventHandler<PointerReleasedEventArgs>(fun _ event -> released event), RoutingStrategies.Bubble, true)

        let pressed key =
            let key = key :> KeyEventArgs

            let finely = key.KeyModifiers.HasFlag KeyModifiers.Shift

            let acts act =
                key.Handled <- true
                act ()

            let turn change =
                acts (fun () ->
                    move true change
                    follow ()

                    match !grip |> Option.exists Hand.prompt with
                    | true -> keep ()
                    | false -> ())

            match key.Key, (!grip).IsSome && (!closing).IsNone, !keyed with
            | Key.F3, _, _ ->
                match script.CaretOffset |> Hand.at script.Text |> Option.map (openAt true) with
                | Some true -> key.Handled <- true
                | Some false
                | None -> ()
            | Key.Escape, true, _ ->
                acts (fun () ->
                    move true Hand.putBack
                    shut ())
            | Key.Right, true, true -> turn (Hand.nudged finely 1 0)
            | Key.Left, true, true -> turn (Hand.nudged finely -1 0)
            | Key.Up, true, true -> turn (Hand.nudged finely 0 1)
            | Key.Down, true, true -> turn (Hand.nudged finely 0 -1)
            | Key.PageUp, true, true -> turn (Hand.leapt finely 1)
            | Key.PageDown, true, true -> turn (Hand.leapt finely -1)
            | Key.Enter, true, true -> acts shut
            | Key.Tab, true, true when !grip |> Option.exists Hand.turns -> turn Hand.turning
            | Key.Tab, true, true when !grip |> Option.exists Hand.rowed ->
                match finely with
                | true -> turn (Hand.rolling (Roll.beyond -1))
                | false -> turn (Hand.rolling (Roll.beyond 1))
            | (Key.Delete | Key.Back), true, true when !grip |> Option.exists Hand.clearing ->
                match finely, !grip |> Option.exists Hand.rowed with
                | true, true -> turn (Hand.rolling (Roll.poked Poke.Wipe))
                | true, false
                | false, _ -> turn (Hand.touching Clear)
            | (Key.LeftShift | Key.RightShift | Key.LeftCtrl | Key.RightCtrl | Key.LeftAlt | Key.RightAlt | Key.LWin | Key.RWin | Key.F5 | Key.F6), _, _ -> ()
            | Key.Space, true, true when !grip |> Option.exists Hand.sets -> turn Hand.setting
            | _, true, true when key.KeyModifiers = KeyModifiers.None && !grip |> Option.exists Hand.rowed ->
                key.PhysicalKey.ToQwertyKeySymbol()
                |> Option.ofObj
                |> Option.bind Seq.tryHead
                |> Option.bind Roll.lettered
                |> Option.iter (fun letter -> turn (Hand.rolling (Roll.played letter)))
            | Key.K, true, true when !grip |> Option.exists (Hand.numbered >> Option.isSome) -> acts pin
            | Key.T, true, true when !grip |> Option.exists Hand.timed -> turn (Hand.fading (Fader.tapped (needs.Clock())))
            | _, true, true when !grip |> Option.exists Hand.spelt && key.KeyModifiers &&& (KeyModifiers.Control ||| KeyModifiers.Meta) = KeyModifiers.None -> ()
            | _, true, _ -> shut ()
            | _, false, _ -> ()

        let signed letters =
            let letters = letters :> TextInputEventArgs

            let touch =
                match letters.Text with
                | "!" -> Some Accent
                | "~" -> Some Longer
                | "." -> Some Rest
                | _ -> None

            match !keyed && !grip |> Option.exists (fun held -> Hand.whole held || Hand.sets held || (Hand.numbered held).IsSome) with
            | true -> letters.Handled <- true
            | false -> ()

            match touch, !grip |> Option.exists Hand.spelt && !keyed with
            | Some touch, true ->
                letters.Handled <- true
                move true (Hand.touching touch)
                keep ()
            | Some _, false
            | None, _ -> ()

        area.AddHandler(InputElement.TextInputEvent, EventHandler<TextInputEventArgs>(fun _ letters -> signed letters), RoutingStrategies.Tunnel)

        area.AddHandler(InputElement.KeyDownEvent, EventHandler<KeyEventArgs>(fun _ key -> pressed key), RoutingStrategies.Tunnel)

        script.TextChanged.Add(fun _ ->
            match !writing, !grip with
            | false, Some _ -> clear ()
            | _, _ -> ())

        view.ScrollOffsetChanged.Add(fun _ ->
            match !grip with
            | Some _ -> frame ()
            | None -> ())

        { View = ground
          Busy = fun () -> (!grip).IsSome
          Moving = fun () -> (!closing).IsSome || !grip |> Option.exists Hand.travelling || (!grip).IsSome && (needs.Clock() - (List.max [ !opened; (!lean).Since; (!looking).Since; (!gliding).Since; (!sliding).Since; !strewn |> Option.map snd |> Option.defaultValue 0.0 ]) < birth || !holding)
          Frame = frame
          Hear =
            fun report ->
                !grip
                |> Option.iter (fun held ->
                    let known, heard = held |> Hand.told report
                    grip := Some known
                    heard |> Option.iter needs.Move

                    match report with
                    | Report.Began _ -> ask ()
                    | _ -> needs.Wake())
          Drop = clear
          Marked =
            fun () ->
                match !grip, !hinted with
                | Some held, _ ->
                    let from, count = Hand.span held
                    Some(from, count, 1.0)
                | None, Some(from, count) -> Some(from, count, 0.55)
                | None, None -> None }
