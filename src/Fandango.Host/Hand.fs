namespace Fandango.Host

open Fonia
open Fandango.Scene
open Fandango.Stage

/// <summary>
/// What is open over the script, under the hand.
/// </summary>
type Hand =
    | Volume of Grip<Fader>
    | Note of Key
    | Place of Grip<Perch>
    | Row of Roll
    | Amount of Fader
    | Stepped of Grid
    | Shaped of Curve
    | Ringed of Ring
    | Laid of Suite
    | Dialled of Rack

module Hand =

    /// <summary>
    /// What can be opened at a character of a script.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="character">The character, from nought.</param>
    /// <returns>The volume, the place, the note, the row of a tracker page, the steps of a text, the number, or all the numbers of the sound whose name stands there, or nothing.</returns>
    /// <example><code>12 |> Hand.at "let bass = \"a1 . c2 e2\""</code></example>
    let at text character =
        character
        |> Fader.at text
        |> Option.map (Grip.on >> Volume)
        |> Option.orElseWith (fun () -> character |> Perch.at text |> Option.map (Grip.on >> Place))
        |> Option.orElseWith (fun () -> character |> Key.at text |> Option.map Note)
        |> Option.orElseWith (fun () -> character |> Roll.at text |> Option.map Row)
        |> Option.orElseWith (fun () -> character |> Grid.at text |> Option.map Stepped)
        |> Option.orElseWith (fun () -> character |> Curve.at text |> Option.map Shaped)
        |> Option.orElseWith (fun () -> character |> Ring.at text |> Option.map Ringed)
        |> Option.orElseWith (fun () -> character |> Suite.at text |> Option.filter (fun suite -> suite.Of = Blocks.Bars) |> Option.map Laid)
        |> Option.orElseWith (fun () -> character |> Fader.measured text |> Option.map Amount)
        |> Option.orElseWith (fun () -> character |> Suite.at text |> Option.map Laid)
        |> Option.orElseWith (fun () -> character |> Rack.at text |> Option.map Dialled)

    /// <summary>
    /// The whole row that a note of a tracker page stands in, or all the steps of the text of any other note.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>The row or the steps, open at the note. Anything else stays as it is.</returns>
    /// <example><code>hand |> Hand.widened "[ (a_2, ba, ___, ___), (hit, ki, ___, ___) ]"</code></example>
    let widened text hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> hand
        | Note({ Stave = InCell _ } as key) -> key.From |> Roll.at text |> Option.map Row |> Option.defaultValue hand
        | Note key -> key.From |> Grid.at text |> Option.map Stepped |> Option.defaultValue hand
        | Volume _
        | Place _
        | Row _
        | Amount _
        | Stepped _ -> hand

    /// <summary>
    /// Where it stands in the script.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>Its first character, and how many there are.</returns>
    /// <example><code>hand |> Hand.span</code></example>
    let span hand =
        match hand with
        | Shaped curve -> curve.From, curve.Long
        | Ringed ring -> ring.From, String.length ring.Written
        | Dialled rack -> rack.From, String.length rack.Part
        | Laid suite -> suite.From, String.length suite.Written
        | Volume grip -> grip.Subject.From, Fader.length grip.Subject
        | Place grip -> grip.Subject.From, Perch.length grip.Subject
        | Note key -> key.From, Key.length key
        | Row roll -> Roll.span roll
        | Amount fader -> fader.From, Fader.length fader
        | Stepped grid -> grid.From, String.length grid.Written

    /// <summary>
    /// What it is called.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>The words.</returns>
    /// <example><code>hand |> Hand.title</code></example>
    let title hand =
        match hand with
        | Shaped curve -> curve.Title
        | Ringed ring -> ring.Title
        | Dialled rack -> rack.Part + " · all its numbers"
        | Laid suite -> suite.Title
        | Volume grip -> grip.Subject.Title
        | Place grip -> grip.Subject.Title
        | Note key -> key.Title
        | Row roll -> Roll.title roll
        | Amount fader -> fader.Title
        | Stepped grid -> grid.Title

    /// <summary>
    /// The part it belongs to.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>The name, or an empty text.</returns>
    /// <example><code>hand |> Hand.part</code></example>
    let part hand =
        match hand with
        | Shaped curve -> curve.Part
        | Ringed ring -> ring.Part
        | Dialled rack -> rack.Part
        | Laid suite -> suite.Part
        | Volume grip -> grip.Subject.Part
        | Place grip -> grip.Subject.Part
        | Note key -> key.Part
        | Row roll -> Roll.part roll
        | Amount fader -> fader.Part
        | Stepped grid -> grid.Part

    /// <summary>
    /// What it stands at.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>The words.</returns>
    /// <example><code>hand |> Hand.shown</code></example>
    let shown hand =
        match hand with
        | Shaped curve -> Curve.shown curve
        | Ringed ring -> Ring.shown ring
        | Dialled rack -> Rack.shown rack
        | Laid suite -> Suite.shown suite
        | Volume grip -> Fader.shown grip.Subject
        | Place grip -> Perch.shown grip.Subject
        | Note key -> Key.shown key
        | Row roll -> Roll.shown roll
        | Amount fader -> Fader.shown fader
        | Stepped grid -> Grid.shown grid

    /// <summary>
    /// What is said beside it.
    /// </summary>
    /// <param name="sounding">Whether a song sounds.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>The words, or an empty text.</returns>
    /// <example><code>hand |> Hand.said true</code></example>
    let said sounding hand =
        match hand with
        | Volume grip -> grip |> Grip.said sounding
        | Place grip -> grip |> Grip.said sounding
        | Note key -> Key.told key
        | Row _ -> ""
        | Stepped grid -> Grid.told grid
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _
        | Amount _ ->
            match sounding with
            | true -> "Heard from the next bar"
            | false -> ""

    /// <summary>
    /// Whether every step of the keys is written at once. A volume or a place is heard as it moves and is written when it is kept.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>True for a note and for a row, which can only be heard from the script.</returns>
    /// <example><code>hand |> Hand.prompt</code></example>
    let prompt hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> true
        | Volume _
        | Place _ -> false
        | Note _
        | Row _
        | Amount _
        | Stepped _ -> true

    /// <summary>
    /// Whether letters that are typed mean something in it.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>True for a note and for a row.</returns>
    /// <example><code>hand |> Hand.spelt</code></example>
    let spelt hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> false
        | Note _
        | Row _ -> true
        | Volume _
        | Place _
        | Amount _
        | Stepped _ -> false

    /// <summary>
    /// Whether it is a tempo, whose beat can be tapped.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>True for a tempo.</returns>
    /// <example><code>hand |> Hand.timed</code></example>
    let timed hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> false
        | Amount fader -> fader.Gauge.Unit = "bpm"
        | Volume _
        | Place _
        | Note _
        | Row _
        | Stepped _ -> false

    /// <summary>
    /// Whether it is a place, which can be looked at from two sides.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>True for a place.</returns>
    /// <example><code>hand |> Hand.placed</code></example>
    let placed hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> false
        | Place _ -> true
        | Volume _
        | Note _
        | Row _
        | Amount _
        | Stepped _ -> false

    /// <summary>
    /// Whether it is a row of a tracker page.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>True for a row.</returns>
    /// <example><code>hand |> Hand.rowed</code></example>
    let rowed hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> false
        | Row _ -> true
        | Volume _
        | Place _
        | Note _
        | Amount _
        | Stepped _ -> false

    /// <summary>
    /// The number that is held.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>Its fader, or nothing when something else than a number is open.</returns>
    /// <example><code>hand |> Hand.numbered</code></example>
    let numbered hand =
        match hand with
        | Volume grip -> Some grip.Subject
        | Amount fader -> Some fader
        | Dialled rack -> Some(snd (Rack.held rack))
        | Ringed _
        | Laid _
        | Shaped _
        | Place _
        | Note _
        | Row _
        | Stepped _ -> None

    /// <summary>
    /// Whether the held number shares its slab with others.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>True for all the numbers of a sound.</returns>
    /// <example><code>hand |> Hand.sharing</code></example>
    let sharing hand =
        match hand with
        | Dialled _ -> true
        | Volume _
        | Amount _
        | Ringed _
        | Laid _
        | Shaped _
        | Place _
        | Note _
        | Row _
        | Stepped _ -> false

    /// <summary>
    /// A number taken into the hand by itself.
    /// </summary>
    /// <param name="fader">Its fader.</param>
    /// <returns>The volume, which is heard as it moves, or any other number.</returns>
    /// <example><code>fader |> Hand.taking</code></example>
    let taking fader =
        match fader.Gauge.Unit with
        | "dB" -> Volume(Grip.on fader)
        | _ -> Amount fader

    /// <summary>
    /// A volume that has moved. Anything else stays as it is.
    /// </summary>
    /// <param name="change">What becomes of the fader.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.fading (Fader.stepped Fader.fine 1)</code></example>
    let fading change hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> hand
        | Volume grip -> Volume { grip with Subject = change grip.Subject }
        | Amount fader -> Amount(change fader)
        | Place _
        | Note _
        | Row _
        | Stepped _ -> hand

    /// <summary>
    /// A place that has moved, or is looked at from another side. Anything else stays as it is.
    /// </summary>
    /// <param name="change">What becomes of the place.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.placing Perch.turned</code></example>
    let placing change hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> hand
        | Place grip -> Place { grip with Subject = change grip.Subject }
        | Volume _
        | Note _
        | Row _
        | Amount _
        | Stepped _ -> hand

    /// <summary>
    /// A row of a tracker page that is touched, or another one. Anything else stays as it is.
    /// </summary>
    /// <param name="change">What becomes of the page.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.rolling (Roll.poked Poke.Off)</code></example>
    let rolling change hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> hand
        | Row roll -> Row(change roll)
        | Volume _
        | Place _
        | Note _
        | Amount _
        | Stepped _ -> hand

    /// <summary>
    /// Whether something in it moves for as long as it is open.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>True for a place of a way, along which a sound is seen to travel.</returns>
    /// <example><code>hand |> Hand.travelling</code></example>
    let travelling hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> false
        | Place grip -> grip.Subject.Route.IsSome
        | Volume _
        | Note _
        | Row _
        | Amount _
        | Stepped _ -> false

    /// <summary>
    /// Another place of the way that is open, taken into the hand. Anything else stays as it is.
    /// </summary>
    /// <param name="number">Its number in the way.</param>
    /// <param name="text">The script.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.hopping 2 text</code></example>
    let hopping number text hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> hand
        | Place grip -> grip.Subject |> Perch.hopped number text |> Grip.on |> Place
        | Volume _
        | Note _
        | Row _
        | Amount _
        | Stepped _ -> hand

    /// <summary>
    /// The steps of a text that are touched. Anything else stays as it is.
    /// </summary>
    /// <param name="change">What becomes of the steps.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.dabbing (Grid.dabbed Finer)</code></example>
    let dabbing change hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> hand
        | Stepped grid -> Stepped(change grid)
        | Volume _
        | Place _
        | Note _
        | Row _
        | Amount _ -> hand

    /// <summary>
    /// A curve that is changed. Anything else stays as it is.
    /// </summary>
    /// <param name="change">What becomes of the curve.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.shaping (Curve.holding 1)</code></example>
    let shaping change hand =
        match hand with
        | Shaped curve -> Shaped(change curve)
        | Dialled _
        | Ringed _
        | Laid _
        | Volume _
        | Place _
        | Note _
        | Row _
        | Amount _
        | Stepped _ -> hand

    /// <summary>
    /// A ring that is changed. Anything else stays as it is.
    /// </summary>
    /// <param name="change">What becomes of the ring.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.spinning (Ring.spun (Spin.Turn 1))</code></example>
    let spinning change hand =
        match hand with
        | Ringed ring -> Ringed(change ring)
        | Dialled _
        | Laid _
        | Volume _
        | Place _
        | Note _
        | Row _
        | Amount _
        | Stepped _
        | Shaped _ -> hand

    /// <summary>
    /// The numbers of a sound that are changed. Anything else stays as it is.
    /// </summary>
    /// <param name="change">What becomes of the numbers.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.dialling (Rack.holding 1)</code></example>
    let dialling change hand =
        match hand with
        | Dialled rack -> Dialled(change rack)
        | Laid _
        | Volume _
        | Place _
        | Note _
        | Row _
        | Amount _
        | Stepped _
        | Shaped _
        | Ringed _ -> hand

    /// <summary>
    /// The blocks of a list that are changed. Anything else stays as it is.
    /// </summary>
    /// <param name="change">What becomes of the blocks.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.suiting (Suite.shoved Shove.Twice)</code></example>
    let suiting change hand =
        match hand with
        | Laid suite -> Laid(change suite)
        | Volume _
        | Place _
        | Note _
        | Row _
        | Amount _
        | Stepped _
        | Shaped _
        | Dialled _
        | Ringed _ -> hand

    /// <summary>
    /// Whether the space bar means something in it.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>True for the steps of a text and for blocks.</returns>
    /// <example><code>hand |> Hand.sets</code></example>
    let sets hand =
        match hand with
        | Stepped _
        | Laid _ -> true
        | Volume _
        | Place _
        | Note _
        | Row _
        | Amount _
        | Shaped _
        | Dialled _
        | Ringed _ -> false

    /// <summary>
    /// What the space bar does: it sets a step or takes it off, and plays a block twice.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.setting</code></example>
    let setting hand =
        hand |> dabbing Grid.tapped |> suiting (Suite.shoved Shove.Twice)

    /// <summary>
    /// The bar that a number of groove shapes, with the number where the hand holds it.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>The bar, or nothing when what is open belongs to no groove.</returns>
    /// <example><code>hand |> Hand.grooving text</code></example>
    let grooving text hand =
        match hand with
        | Amount fader -> fader |> Groove.under text
        | Volume _
        | Place _
        | Note _
        | Row _
        | Stepped _
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> None

    /// <summary>
    /// Another point of what is open, taken into the hand: the other side of a room, the next point of a curve, or the next number of a sound.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.turning</code></example>
    let turning hand =
        hand
        |> placing Perch.turned
        |> shaping (fun curve -> Curve.holding (curve.Held + 1) curve)
        |> dialling (fun rack -> Rack.holding (rack.Held + 1) rack)

    /// <summary>
    /// Whether the Tab key means something in it.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>True for a room, for a curve and for the numbers of a sound.</returns>
    /// <example><code>hand |> Hand.turns</code></example>
    let turns hand =
        match hand with
        | Place _
        | Shaped _
        | Dialled _ -> true
        | Ringed _
        | Laid _
        | Volume _
        | Note _
        | Row _
        | Amount _
        | Stepped _ -> false

    /// <summary>
    /// Whether it is a whole page or a whole text, in which the hand goes from place to place.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>True for a row of a tracker page and for the steps of a text.</returns>
    /// <example><code>hand |> Hand.whole</code></example>
    let whole hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> false
        | Row _
        | Stepped _ -> true
        | Volume _
        | Place _
        | Note _
        | Amount _ -> false

    /// <summary>
    /// A keyboard that is touched. Anything else stays as it is.
    /// </summary>
    /// <param name="touch">What is touched.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.touching (Press 45)</code></example>
    let touching touch hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _ -> hand
        | Laid _ when touch = Clear -> hand |> suiting (Suite.shoved Shove.Away)
        | Laid _ -> hand
        | Volume _
        | Amount _
        | Place _ -> hand
        | Note key -> key |> Key.touched touch |> Note
        | Stepped _ when touch = Clear || touch = Rest -> hand |> dabbing Grid.emptied
        | Stepped _ -> hand
        | Row _ ->
            match touch with
            | Press number -> hand |> rolling (Roll.poked (Poke.Press number))
            | Rest -> hand |> rolling (Roll.poked Poke.Off)
            | Clear -> hand |> rolling Roll.erased
            | Lower -> hand |> rolling (Roll.poked (Poke.Octave -1))
            | Higher -> hand |> rolling (Roll.poked (Poke.Octave 1))
            | Accent
            | Chord
            | Single
            | Longer
            | Shorter -> hand

    /// <summary>
    /// Whether what is open can be emptied, and not only silenced.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>True in a tracker page.</returns>
    /// <example><code>hand |> Hand.clearing</code></example>
    let clearing hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _ -> false
        | Laid _
        | Row _
        | Stepped _ -> true
        | Note key -> key |> Key.takes Clear
        | Volume _
        | Place _
        | Amount _ -> false

    /// <summary>
    /// What is open, once the hand comes to a place that belongs to it as well.
    /// </summary>
    /// <param name="found">What stands where the hand comes.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>The same thing, in a tracker page at the cell of the hand. Nothing when the place belongs to something else.</returns>
    /// <example><code>hand |> Hand.joined found</code></example>
    let joined found hand =
        match found, hand with
        | Ringed there, Ringed ring when there.From = ring.From -> Some hand
        | Dialled there, Dialled rack when there.From = rack.From -> Some hand
        | Laid there, Laid suite when there.From = suite.From -> Some(hand |> suiting (Suite.shoved (Shove.Hold there.Held)))
        | Shaped there, Shaped curve when there.From = curve.From -> Some(Shaped { curve with Held = there.Held })
        | Row there, Row roll when there.From = roll.From -> Some(hand |> rolling (Roll.poked (Poke.Go(there.Row, there.Channel, there.Column))))
        | Stepped there, Stepped grid when there.From = grid.From -> Some(hand |> dabbing (Grid.dabbed (Dab.Bar there.Bar) >> Grid.dabbed (Dab.Step there.Step)))
        | _, _ when whole found = whole hand && fst (span found) = fst (span hand) -> Some hand
        | _, _ -> None

    /// <summary>
    /// A keyboard on which a finger comes down. Anything else stays as it is.
    /// </summary>
    /// <param name="number">The number of the key.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.tapping 45</code></example>
    let tapping number hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> hand
        | Volume _
        | Place _
        | Row _
        | Amount _
        | Stepped _ -> hand
        | Note key -> key |> Key.tapped number |> Note

    /// <summary>
    /// What an arrow key does: a volume goes up and down by its step, a note goes to the next key across and to the next octave up and down, a place goes over the floor to the sides, to the front and to the back, a tracker page goes from column to column and from row to row, and of the numbers of a sound the held one is moved across and another is taken up and down.
    /// </summary>
    /// <param name="finely">Whether a volume or a place goes by its fine step.</param>
    /// <param name="across">How many steps to the right, or to the left when it is below nought.</param>
    /// <param name="up">How many steps up, or down when it is below nought.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.nudged false 1 0</code></example>
    let nudged finely across up hand =
        let step =
            match finely with
            | true -> Fader.fine
            | false -> Fader.coarse

        match hand with
        | Shaped _ -> hand |> shaping (Curve.stepped step across up)
        | Dialled _ -> hand |> dialling (Rack.moved (Fader.stepped step across)) |> dialling (fun rack -> rack |> Rack.holding (rack.Held - up))
        | Ringed _ -> hand |> spinning (Ring.spun (Spin.Turn across) >> Ring.spun (Spin.Hits up))
        | Laid suite when finely -> hand |> suiting (Suite.shoved (Shove.To(suite.Held + across)))
        | Laid suite -> hand |> suiting (Suite.shoved (Shove.Hold(suite.Held + across)) >> Suite.shoved (Shove.Turn up))
        | Volume _
        | Amount _ -> hand |> fading (Fader.stepped step (across + up))
        | Place _ -> hand |> placing (Perch.stepped finely across up 0)
        | Note key -> key |> Key.stepped (across + 12 * up) |> Note
        | Row _ -> hand |> rolling (Roll.stepped across -up)
        | Stepped _ -> hand |> dabbing (Grid.stepped finely across up)

    /// <summary>
    /// What the keys for a page do: a volume goes six steps, a note goes an octave, a place is lifted or lowered, and a column of a tracker page gets its next word.
    /// </summary>
    /// <param name="finely">Whether a place goes by its fine step.</param>
    /// <param name="up">One for up, and minus one for down.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.leapt false 1</code></example>
    let leapt finely up hand =
        match hand, up with
        | Shaped _, _ -> hand |> shaping (Curve.stepped Fader.coarse 0 (6 * up))
        | Dialled _, _ -> hand |> dialling (Rack.moved (Fader.stepped Fader.coarse (6 * up)))
        | Ringed _, _ -> hand |> spinning (Ring.spun (Spin.Steps up))
        | Laid suite, _ -> hand |> suiting (Suite.shoved (Shove.To(suite.Held - up)))
        | Volume _, _
        | Amount _, _ -> hand |> fading (Fader.stepped Fader.coarse (6 * up))
        | Place _, _ -> hand |> placing (Perch.stepped finely 0 0 up)
        | Note _, 1 -> hand |> touching Higher
        | Note _, _ -> hand |> touching Lower
        | Row _, _ -> hand |> rolling (Roll.turned finely up)
        | Stepped { Sort = Notes }, _ -> hand |> dabbing (Grid.stepped false 0 (12 * up))
        | Stepped grid, _ -> hand |> dabbing (Grid.dabbed (Dab.Bar(grid.Bar - up)))

    /// <summary>
    /// What it was when it was opened.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then.</returns>
    /// <example><code>hand |> Hand.putBack</code></example>
    let putBack hand =
        match hand with
        | Shaped _ -> hand |> shaping Curve.putBack
        | Dialled _ -> hand |> dialling Rack.putBack
        | Ringed _ -> hand |> spinning Ring.putBack
        | Laid _ -> hand |> suiting Suite.putBack
        | Volume _
        | Amount _ -> hand |> fading Fader.putBack
        | Place _ -> hand |> placing Perch.putBack
        | Note key -> key |> Key.putBack |> Note
        | Row _ -> hand |> rolling Roll.putBack
        | Stepped _ -> hand |> dabbing Grid.putBack

    /// <summary>
    /// What is to be written for it.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>The replacement, and what is open once it is made. Nothing, when there is nothing to write.</returns>
    /// <example><code>hand |> Hand.kept "let bass = \"a1 . c2 e2\""</code></example>
    let kept text hand =
        match hand with
        | Shaped curve -> curve |> Curve.kept text |> Option.map (fun (put, curve) -> put, Shaped curve)
        | Ringed ring -> ring |> Ring.kept text |> Option.map (fun (put, ring) -> put, Ringed ring)
        | Dialled rack -> rack |> Rack.kept text |> Option.map (fun (put, rack) -> put, Dialled rack)
        | Laid suite -> suite |> Suite.kept text |> Option.map (fun (put, suite) -> put, Laid suite)
        | Volume grip -> grip.Subject |> Fader.kept text |> Option.map (fun (put, fader) -> put, Volume { grip with Subject = fader })
        | Place grip -> grip.Subject |> Perch.kept text |> Option.map (fun (put, perch) -> put, Place { grip with Subject = perch })
        | Note key -> key |> Key.kept text |> Option.map (fun (put, key) -> put, Note key)
        | Row roll -> roll |> Roll.kept text |> Option.map (fun (put, roll) -> put, Row roll)
        | Stepped grid -> grid |> Grid.kept text |> Option.map (fun (put, grid) -> put, Stepped grid)
        | Amount fader -> fader |> Fader.kept text |> Option.map (fun (put, fader) -> put, Amount fader)

    /// <summary>
    /// What the player is to be asked before it can be heard as it moves.
    /// </summary>
    /// <param name="text">The script that sounds.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>The script to ask with, and what is open then. Nothing, when there is nothing to ask.</returns>
    /// <example><code>hand |> Hand.asking "let bass = sound |> Part.volume -7.0&lt;dB&gt;"</code></example>
    let asking text hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> None
        | Volume grip -> grip |> Grip.asking (grip.Subject |> Fader.asking (float Stage.sought) text) |> Option.map (fun (asked, grip) -> asked, Volume grip)
        | Place grip ->
            let turn, metres = Stage.elsewhere
            grip |> Grip.asking (grip.Subject |> Perch.asking (float turn) (float metres) text) |> Option.map (fun (asked, grip) -> asked, Place grip)
        | Note _
        | Row _
        | Stepped _
        | Amount _ -> None

    /// <summary>
    /// The volume or the spot to be heard at once.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>What is held, or nothing.</returns>
    /// <example><code>hand |> Hand.heard</code></example>
    let heard hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> None
        | Volume grip -> Grip.heard grip |> Option.map (fun fader -> Loudness(fader.Stands * 1.0<dB>))
        | Place grip -> Grip.heard grip |> Option.map (fun perch -> Whereabouts perch.Stands)
        | Note _
        | Row _
        | Stepped _
        | Amount _ -> None

    /// <summary>
    /// Whether it stands elsewhere than the script says.
    /// </summary>
    /// <param name="hand">What is open.</param>
    /// <returns>True when it was moved since it was written.</returns>
    let private moved hand =
        match hand with
        | Shaped _
        | Dialled _
        | Ringed _
        | Laid _ -> false
        | Volume grip -> grip.Subject.Stands <> float grip.Subject.Written
        | Place grip -> Perch.moved grip.Subject
        | Note _
        | Row _
        | Stepped _
        | Amount _ -> false

    /// <summary>
    /// What is open once the player has told something.
    /// </summary>
    /// <param name="report">What the player told.</param>
    /// <param name="hand">What is open.</param>
    /// <returns>What is open then, and what is to be heard now, when the hand has moved while its notes were looked for.</returns>
    /// <example><code>hand |> Hand.told (Report.Reached 256)</code></example>
    let told report hand =
        let known =
            match report, hand with
            | Report.Reached notes, Volume grip -> Volume { grip with Notes = Some notes }
            | Report.Reached notes, Place grip -> Place { grip with Notes = Some notes }
            | Report.Began _, Volume grip -> Volume(Grip.renewed grip)
            | Report.Began _, Place grip -> Place(Grip.renewed grip)
            | Report.Ended, Volume grip -> Volume(Grip.silenced grip)
            | Report.Ended, Place grip -> Place(Grip.silenced grip)
            | _, _ -> hand

        match report, moved known with
        | Report.Reached _, true -> known, heard known
        | _, _ -> known, None
