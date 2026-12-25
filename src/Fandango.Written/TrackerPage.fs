namespace Fandango

open Fonia
open Fonia.Music
open Fandango.Kernel

/// <summary>
/// What the note column of a tracker page says: a note, a hit of an instrument that takes no pitch, a release, or a stop at once.
/// </summary>
[<RequireQualifiedAccess>]
type NoteColumn =
    | Play of Note
    | Hit
    | Off
    | Cut

/// <summary>
/// What plays a channel: a sound made by hand, or an instrument of Fonia's.
/// </summary>
type internal Player =
    | Made of Sound
    | Ready of Musician

/// <summary>
/// What the instrument column of a tracker page says.
/// </summary>
type TrackerVoice = internal TrackerVoice of Player

/// <summary>
/// What the instrument column takes: a type with one overload for each kind it can be given.
/// </summary>
type Voicing =

    /// <summary>
    /// A sound made by hand for the instrument column.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>What to write in the column.</returns>
    static member Of(sound: Fonia.Sound) = TrackerVoice(Made sound)

    /// <summary>
    /// An instrument of Fonia's for the instrument column.
    /// </summary>
    /// <param name="instrument">The instrument.</param>
    /// <returns>What to write in the column.</returns>
    static member Of(instrument: Fonia.Instrument) = TrackerVoice(Ready { Plays = instrument })

/// <summary>
/// What the volume column of a tracker page says, from nought to sixty-four, which is the instrument's own.
/// </summary>
type Loudness = internal Loudness of int

/// <summary>
/// What the effect column of a tracker page says.
/// </summary>
[<RequireQualifiedAccess>]
type Effect =
    internal
    | Arp of semitones: int
    | Vib of depth: float<cent>
    | Por

/// <summary>
/// One cell of a tracker page: note, instrument, volume and effect, each of which may say nothing new.
/// </summary>
type Cell = NoteColumn option * TrackerVoice option * Loudness option * Effect option

/// <summary>
/// What a channel sounds: a note, or a hit that rings as long as its sound says.
/// </summary>
type private Sort =
    | Pitched of Note
    | Percussive

/// <summary>
/// What an effect does to the pitch of a note that sounds.
/// </summary>
type private Move =
    | Shaken of around: Note * other: Note
    | Wavering of depth: float<cent>
    | Slid of from: Note * towards: Note

/// <summary>
/// A note under way in a channel.
/// </summary>
type private Held =
    {
        /// The row it began at, counted from nought.
        Since: int
        /// What plays it.
        Player: Player
        /// The volume written, when one was.
        Volume: int option
        /// What it is.
        Sort: Sort
        /// The note it began on.
        Began: Note
        /// The note it is on, which a slide changes.
        On: Note
        /// What moves it, each during a row, the latest first.
        Moves: (int * Move) list
    }

/// <summary>
/// Why a note stops: another takes its place or the page ends, it is released, or it is cut.
/// </summary>
type private Ending =
    | Followed
    | Released
    | Stopped

/// <summary>
/// A channel read down to a row.
/// </summary>
type private Reading =
    {
        /// The instrument last named.
        Instrument: Player option
        /// The volume in force.
        Volume: int option
        /// The note that sounds.
        Under: Held option
        /// The notes that are over, each with the row it stopped at and why, the latest first.
        Over: (Held * int * Ending) list
        /// The faults, the latest first.
        Faults: PartFault list
    }

module TrackerPage =

    let private fullVolume = 64

    let private ticks = 6

    let private cutRelease = 0.002<s>

    let private waverSpeed = 6.0<Hz>

    let private deepestWaver = 1200.0<cent>

    let private waver = Layer.named "tracker vibrato"

    /// <summary>
    /// The note that sounds, if there is one, ended at a row.
    /// </summary>
    /// <param name="at">The row.</param>
    /// <param name="ending">Why it ends.</param>
    /// <param name="reading">The channel.</param>
    /// <returns>The channel with nothing sounding.</returns>
    let private ended at ending reading =
        let over = reading.Under |> Option.map (fun held -> held, at, ending) |> Option.toList
        { reading with Under = None; Over = over @ reading.Over }

    /// <summary>
    /// A channel with one more fault.
    /// </summary>
    /// <param name="fault">The fault.</param>
    /// <param name="reading">The channel.</param>
    /// <returns>The channel.</returns>
    let private faulted fault reading =
        { reading with Faults = fault :: reading.Faults }

    /// <summary>
    /// The instrument and the volume that a cell puts in force: a named instrument comes with its own volume unless the cell says another.
    /// </summary>
    /// <param name="instrument">The instrument column.</param>
    /// <param name="volume">The volume column.</param>
    /// <param name="reading">The channel.</param>
    /// <returns>The channel.</returns>
    let private equipped instrument volume reading =
        match instrument, volume with
        | Some(TrackerVoice player), Some(Loudness level) -> { reading with Instrument = Some player; Volume = Some level }
        | Some(TrackerVoice player), None -> { reading with Instrument = Some player; Volume = None }
        | None, Some(Loudness level) -> { reading with Volume = Some level }
        | None, None -> reading

    /// <summary>
    /// A note moved during a row.
    /// </summary>
    /// <param name="at">The row.</param>
    /// <param name="move">What moves it.</param>
    /// <param name="held">The note.</param>
    /// <returns>The note with the move.</returns>
    let private moved at move held =
        { held with Moves = (at, move) :: held.Moves }

    /// <summary>
    /// The effect of a cell put on the note that sounds.
    /// </summary>
    /// <param name="channel">The channel, counted from nought.</param>
    /// <param name="at">The row.</param>
    /// <param name="effect">The effect column.</param>
    /// <param name="reading">The channel, its cell's note already read.</param>
    /// <returns>The channel, with a fault when nothing sounds, or when the effect cannot do what it says.</returns>
    let private shaken channel at effect reading =
        match effect, reading.Under with
        | None, _ -> reading
        | Some _, None -> reading |> faulted (EffectWithoutNote(at + 1, channel + 1))
        | Some(Effect.Arp semitones), Some held ->
            match Note.transpose semitones held.On with
            | Ok other -> { reading with Under = Some(held |> moved at (Shaken(held.On, other))) }
            | Error _ -> reading |> faulted (ArpOutOfRange(at + 1, channel + 1, semitones))
        | Some(Effect.Vib depth), Some held ->
            match depth > 0.0<cent> && depth <= deepestWaver with
            | true -> { reading with Under = Some(held |> moved at (Wavering depth)) }
            | false -> reading |> faulted (VibratoNotUsable(at + 1, channel + 1, float depth))
        | Some Effect.Por, Some _ -> reading |> faulted (SlideWithoutTarget(at + 1, channel + 1))

    /// <summary>
    /// The note that sounds sent to another over a row, without being struck again.
    /// </summary>
    /// <param name="channel">The channel, counted from nought.</param>
    /// <param name="at">The row.</param>
    /// <param name="note">The note it goes to.</param>
    /// <param name="reading">The channel read so far.</param>
    /// <returns>The channel, with a fault when no pitched note sounds.</returns>
    let private slid channel at note reading =
        match reading.Under with
        | Some({ Sort = Pitched _ } as held) -> { reading with Under = Some { (held |> moved at (Slid(held.On, note))) with On = note } }
        | Some { Sort = Percussive }
        | None -> reading |> faulted (EffectWithoutNote(at + 1, channel + 1))

    /// <summary>
    /// A note or a hit begun at a row on the instrument and at the volume in force.
    /// </summary>
    /// <param name="channel">The channel, counted from nought.</param>
    /// <param name="at">The row.</param>
    /// <param name="effect">The effect column.</param>
    /// <param name="sort">What begins.</param>
    /// <param name="reading">The channel read so far.</param>
    /// <returns>The channel with the note sounding, or with a fault when no instrument was named.</returns>
    let private begun channel at effect sort reading =
        let before = ended at Followed reading

        match before.Instrument with
        | None -> before |> faulted (InstrumentMissing(at + 1, channel + 1))
        | Some player ->
            let on =
                match sort with
                | Pitched note -> note
                | Percussive -> Strikes.hitPitch

            { before with Under = Some { Since = at; Player = player; Volume = before.Volume; Sort = sort; Began = on; On = on; Moves = [] } }
            |> shaken channel at effect

    /// <summary>
    /// A channel read one row further.
    /// </summary>
    /// <param name="channel">The channel, counted from nought.</param>
    /// <param name="reading">The channel read so far.</param>
    /// <param name="at">The row.</param>
    /// <param name="cell">The cell of the row.</param>
    /// <returns>The channel read to the end of the row.</returns>
    let private readRow channel reading (at, cell) =
        let entry, instrument, volume, effect = cell
        let ready = equipped instrument volume reading

        let unheard =
            match volume with
            | Some _ -> faulted (VolumeWithoutNote(at + 1, channel + 1))
            | None -> id

        match entry with
        | Some(NoteColumn.Play note) when effect = Some Effect.Por -> ready |> unheard |> slid channel at note
        | Some(NoteColumn.Play note) -> ready |> begun channel at effect (Pitched note)
        | Some NoteColumn.Hit -> ready |> begun channel at effect Percussive
        | Some NoteColumn.Off -> ready |> ended at Released |> unheard |> shaken channel at effect
        | Some NoteColumn.Cut -> ready |> ended at Stopped |> unheard |> shaken channel at effect
        | None -> ready |> unheard |> shaken channel at effect

    /// <summary>
    /// A sound that stops as soon as its note does.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound with next to no release.</returns>
    let private stoppingAtOnce sound =
        Sound.stages sound
        |> List.map (fun stage ->
            match stage with
            | Stage.Enveloped envelope -> Stage.Enveloped { envelope with Release = cutRelease }
            | Stage.Detuned _
            | Stage.LowPassed _
            | Stage.Levelled _
            | Stage.Shelved _
            | Stage.Echoed _
            | Stage.Hall _ -> stage)
        |> List.fold (fun built stage -> Sound.followedBy stage built) (sound |> Sound.origin |> Sound.starting)

    /// <summary>
    /// The acts of the moves of a note, begun with the pitch it is struck at so that nothing is heard of them before their rows.
    /// </summary>
    /// <param name="row">The beats of a row.</param>
    /// <param name="lasting">The same beats as Fonia takes the length of a slide.</param>
    /// <param name="note">The note it is struck at.</param>
    /// <param name="moves">The moves in order, their rows counted from the row the note began at.</param>
    /// <returns>The acts, each at its beats after the note began; none when there are no moves.</returns>
    /// <remarks>A waver in the row after another takes up where that one was, since Fonia counts it from the start of the note.</remarks>
    let private acts row lasting note moves =
        let pitch wanted = Note.frequency Tuning.standard wanted
        let tuned wanted = Steer.set Port.pitch (pitch wanted)
        let after rows = Rational.multiply row (Time.ofInt rows)

        let during (from, move) =
            match move with
            | Shaken(around, other) ->
                List.init (ticks + 1) (fun tick ->
                    Rational.add (after from) (Rational.multiply row (Units.sharing (Time.ofInt tick) ticks)),
                    (match tick % 2 with
                     | 0 -> tuned around
                     | _ -> tuned other))
            | Wavering depth ->
                [ after from, Steer.bend Port.pitch waver (Fonia.Flow.sine waverSpeed |> Fonia.Flow.scale depth)
                  after (from + 1), Steer.unmodulate Port.pitch waver ]
            | Slid(start, target) ->
                [ after from, Steer.towards Port.pitch (Fonia.Flow.between (pitch start) (pitch target) |> Fonia.Flow.lastingBeats (lasting * 1.0<beat>)) ]

        match moves with
        | [] -> []
        | _ :: _ -> (Rational.zero, tuned note) :: List.collect during moves |> List.distinct

    /// <summary>
    /// A sound at the volume written for it.
    /// </summary>
    /// <param name="volume">The volume, when one was written.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound.</returns>
    let private levelled volume sound =
        match volume with
        | Some level when level <> fullVolume -> sound |> Synth.level (float level / float fullVolume)
        | Some _
        | None -> sound

    /// <summary>
    /// A note of an instrument played as strongly as the volume written for it.
    /// </summary>
    /// <param name="volume">The volume, when one was written.</param>
    /// <param name="whole">How long the note lasts.</param>
    /// <param name="strike">The note.</param>
    /// <returns>The pattern. Silence, at no volume.</returns>
    let private touched volume whole strike =
        match volume with
        | None -> Pattern.value strike whole
        | Some 0 -> Pattern.rest whole
        | Some level ->
            let share = float (100 * level) / float fullVolume |> round |> int |> max 1
            Pattern.value strike whole |> Pattern.mannered (Strengths(whole, [ Rational.zero, Some share ]))

    /// <summary>
    /// A note that is over as a pattern as long as the rows it takes.
    /// </summary>
    /// <param name="row">The length of a row.</param>
    /// <param name="held">The note.</param>
    /// <param name="until">The row it stops at.</param>
    /// <param name="ending">Why it stops.</param>
    /// <returns>The pattern: a hit left to ring takes one row and silent rows after it, anything else sounds for all its rows.</returns>
    let private sounding row (held, until, ending) =
        let (Length.Duration beats) = row
        let count = until - held.Since

        let lasting played =
            let moves =
                held.Moves |> List.rev |> List.map (fun (at, move) -> at - held.Since, move)

            Time.toFloat beats
            |> Result.bind (fun lasting ->
                Length.make (Rational.multiply beats (Time.ofInt count))
                |> Result.map (fun whole -> [ played whole |> Pattern.steered (acts beats lasting held.Began moves) ]))

        let once strike =
            strike :: List.replicate (count - 1) (Pattern.rest row)

        match held.Player, held.Sort, ending, held.Moves with
        | Ready musician, Pitched note, _, _ -> lasting (touched held.Volume >> (|>) (Strike.Performed(musician, note, Even)))
        | Ready musician, Percussive, _, [] -> Strike.Beaten(musician, Normal) |> touched held.Volume row |> once |> Ok
        | Ready musician, Percussive, _, _ -> lasting (touched held.Volume >> (|>) (Strike.Beaten(musician, Normal)))
        | Made sound, Percussive, Followed, [] -> Pattern.value (Strike.Struck(sound |> levelled held.Volume, Normal)) row |> once |> Ok
        | Made sound, _, _, _ ->
            let whole = sound |> levelled held.Volume

            let sound =
                match ending with
                | Stopped -> stoppingAtOnce whole
                | Followed
                | Released -> whole

            lasting (Pattern.value (Strike.Sounded(sound, held.Began)))

    /// <summary>
    /// A channel as a pattern: its notes where they are and silent rows between them.
    /// </summary>
    /// <param name="row">The length of a row.</param>
    /// <param name="rows">The rows of the page.</param>
    /// <param name="notes">The notes, in order.</param>
    /// <returns>The pattern, as long as the page.</returns>
    let private lined row rows notes =
        let silent count = List.replicate count (Pattern.rest row)

        notes
        |> List.fold
            (fun written note ->
                let held, until, _ = note

                match written, sounding row note with
                | Ok(patterns, at), Ok played -> Ok(patterns @ silent (held.Since - at) @ played, until)
                | Error fault, _
                | _, Error fault -> Error fault)
            (Ok([], 0))
        |> Result.map (fun (patterns, at) -> patterns @ silent (rows - at) |> Pattern.inOrder)

    /// <summary>
    /// The rows of a tracker page as a part that repeats.
    /// </summary>
    /// <param name="speed">The rows to a beat.</param>
    /// <param name="page">The rows, each a list of cells with one for every channel.</param>
    /// <returns>The part, or every fault of the page, channel by channel.</returns>
    /// <example><code>[ [ None, None, None, None ] ] |> TrackerPage.played 4&lt;row/beat&gt;</code></example>
    let played speed page =
        let count = Units.rowsOf speed

        let own =
            (match count < 1 with
             | true -> [ RowsBelowOne("Tracker.rows", count) ]
             | false -> [])
            @ (match page with
               | [] -> [ PageEmpty "Tracker.rows" ]
               | _ :: _ -> [])

        let untouched = { Instrument = None; Volume = None; Under = None; Over = []; Faults = [] }

        let channels =
            page
            |> List.transpose
            |> List.mapi (fun channel cells ->
                cells |> List.indexed |> List.fold (readRow channel) untouched |> ended (List.length cells) Followed)

        match own @ (channels |> List.collect (fun channel -> List.rev channel.Faults)) with
        | [] ->
            Length.make (Units.sharing (Time.ofInt 1) count)
            |> Result.bind (fun row ->
                channels
                |> List.map (fun channel -> List.rev channel.Over |> lined row (List.length page))
                |> List.fold
                    (fun joined line ->
                        match joined, line with
                        | Ok lines, Ok one -> Ok(lines @ [ one ])
                        | Error fault, _
                        | _, Error fault -> Error fault)
                    (Ok []))
            |> Result.bind (Pattern.together >> Pattern.forever)
            |> Part.refused "Tracker.rows"
            |> Part.ofResult
        | faults -> Part.failed faults

    /// <summary>
    /// The text of an empty page, to paste into a script and type over.
    /// </summary>
    /// <param name="rows">How many rows.</param>
    /// <param name="channels">How many channels.</param>
    /// <returns>The F# list, one line to a row; never less than one row, nor other than two to eight channels, so that what is printed always builds.</returns>
    let internal blank rows channels =
        let row = List.replicate (channels |> max 2 |> min 8) "(___, __, ___, ___)" |> String.concat ", "
        "[ " + (List.replicate (max 1 rows) row |> String.concat "\n  ") + " ]"
