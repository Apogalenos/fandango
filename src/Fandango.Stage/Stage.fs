namespace Fandango.Stage

open System
open System.Collections.Concurrent
open System.Threading
open System.Threading.Tasks
open Fonia
open Fonia.Device
open Fonia.Engine
open Fonia.Music
open Fonia.Output
open Fonia.Place
open Fonia.Primitives
open Fandango
open Fandango.Kernel

/// <summary>
/// What a hand holds of the notes that were found, and what it stands at.
/// </summary>
type Held =
    | Loudness of decibels: float<dB>
    | Whereabouts of Spot

/// <summary>
/// A place where songs are played and changed while they play.
/// </summary>
type Stage =
    {
        /// Sounds a song, given the names of the parts of each of its sections: from its beginning when nothing sounds, otherwise from the next bar line at which it is ready, in place of what is sounding.
        Hear: string list list -> Song -> unit
        /// Prepares a song at so many samples a second while nothing sounds, without sounding it. A song foreseen before it is dropped.
        Foresee: int -> string list list -> Song -> unit
        /// Sounds the song that was foreseen last, as if it were given now.
        Begin: unit -> unit
        /// Drops the song that was foreseen.
        Forget: unit -> unit
        /// Numbers the songs given from now on. The number is told when one of them begins to be heard.
        Call: int -> unit
        /// Tells how many voices this machine can sound, so that there is room for as many from the next time a song begins.
        Carry: int -> unit
        /// Finds the notes a written volume or place belongs to: it is given the same song with Stage.sought in place of that volume, or what Stage.elsewhere says in place of that place, and tells how many there are. None, when the song strikes other notes than the one that sounds.
        Reach: string list list -> Song -> unit
        /// Plays the notes that were found at another volume or from another spot at once, those that sound already and those to come, until a song given later is heard.
        Move: Held -> unit
        /// Stops the sound at once.
        Hush: unit -> unit
        /// Asks to be told when nothing sounds and nothing is going to.
        Settle: unit -> unit
    }

/// <summary>
/// What the stage is asked.
/// </summary>
type private Request =
    | Hear of song: Result<Cutting, SongFault list>
    | Foresee of rate: int * song: Result<Cutting, SongFault list>
    | Begin
    | Forget
    | Call of int
    | Carry of int
    | Reach of song: Result<Cutting, SongFault list>
    | Move of Held
    | Hush
    | Settle

/// <summary>
/// What has to be told once a sample is heard.
/// </summary>
type private Cue =
    {
        /// The sample.
        Heard: int64
        /// The sample at which the song that is then heard started.
        Since: int64
        /// What is said then.
        Lines: string list
    }

/// <summary>
/// The notes of a passage that the engine holds.
/// </summary>
type private Living =
    {
        /// The passage.
        Entry: Entry
        /// The engine's number of each note, its first sample and the one after its last.
        Notes: (InstanceId * int64 * int64) list
        /// The notes that have a place, by the engine's numbers.
        Callers: (InstanceId * Call) list
    }

/// <summary>
/// A volume or a place that is held in the hand while the song sounds.
/// </summary>
type private Hand =
    {
        /// The strikes it belongs to.
        Reached: Set<int>
        /// Where it stands, once it was moved.
        Stands: Held option
        /// Whether it was moved after the last song was given, so that it goes on when that song is heard.
        Later: bool
    }

/// <summary>
/// The device while something sounds on it, with all that its engine was sent.
/// </summary>
type private House =
    {
        /// The device.
        Room: Room
        /// The player.
        Player: Player
        /// The most voices it sounds at once.
        Most: int
        /// The numbers given so far.
        Numbering: Numbering
        /// The sample after which nothing sounds any more.
        Ends: int64
        /// The sample at which the song that is heard started.
        Since: int64
        /// What is still to be told, in order.
        Cues: Cue list
        /// The first sample of each voice that is not gone yet, and the one after its last.
        Voices: (int64 * int64) list
        /// The passages whose notes are not all gone yet.
        Living: Living list
    }

/// <summary>
/// A passage with the work of preparing it.
/// </summary>
type private Rehearsal =
    {
        /// The passage.
        Passage: Passage
        /// The work, which gives the passage prepared or every fault in words.
        Work: Task<Result<Making, string list>>
    }

/// <summary>
/// All that the stage holds between two moments.
/// </summary>
type private Hall =
    {
        /// How the device is opened.
        Backend: PlacedBackend
        /// Where the lines go.
        Say: string -> unit
        /// What is on the stage.
        Show: Show
        /// The device, opened from the moment a song is waited for until nothing sounds.
        Output: Room option
        /// The player, while something sounds.
        House: House option
        /// The most voices the next player is to sound at once.
        Able: int
        /// The song given last.
        Latest: Cutting option
        /// The song that may be asked for next, or its faults.
        Foreseen: Result<Cutting, SongFault list> option
        /// The same song, timed for the output.
        Ahead: Track option
        /// The samples a second the passages kept were prepared for, as the system granted them.
        Granted: int
        /// The passages prepared or being prepared, by their marks.
        Kept: Map<int, Rehearsal list>
        /// Drops the preparing that was not begun.
        Leave: CancellationTokenSource
        /// The number of the track given last.
        Number: int
        /// The number of the next song to be given.
        Called: int
        /// What is held, if something is, and after it those let go that are still to be heard in a song.
        Hands: Hand list
    }

module Stage =

    let sought = -1.3203125<dB>

    let elsewhere = 211.0390625<degree>, 7.3203125<metre>

    let private rest = 40L

    let private swiftly = 0.02

    let private usual = 256

    let private buses = 64

    let private admissible = 65536

    /// <summary>
    /// A hall in which nothing sounds.
    /// </summary>
    /// <param name="backend">How the device is opened.</param>
    /// <param name="say">Where the lines go.</param>
    /// <returns>The hall.</returns>
    let private quietHall backend say =
        { Backend = backend
          Say = say
          Show = Quiet
          Output = None
          House = None
          Able = usual
          Latest = None
          Foreseen = None
          Ahead = None
          Granted = 0
          Kept = Map.empty
          Leave = new CancellationTokenSource()
          Number = 0
          Called = 0
          Hands = [] }

    /// <summary>
    /// A number of beats in millionths, so that no line depends on a decimal mark.
    /// </summary>
    /// <param name="value">The beats.</param>
    /// <returns>The millionths.</returns>
    let private micro value = int64 (round (value * 1000000.0))

    /// <summary>
    /// The line that tells of a strike.
    /// </summary>
    /// <param name="voice">The number of the part.</param>
    /// <param name="event">The strike.</param>
    /// <returns>The line, or nothing for a beat no number of the window's can hold.</returns>
    let private strikeLine (voice, event) =
        let (Span.Bounds(beat, finish)) = event.Whole

        match Time.toFloat beat, Time.toFloat (Rational.subtract finish beat) with
        | Error _, _
        | _, Error _ -> None
        | Ok from, Ok lasts ->
            let told = $"{voice} {micro from} {micro lasts}"

            match event.Value with
            | Strike.Sounded(_, Note.Number key)
            | Strike.Accented(_, Note.Number key)
            | Strike.Performed(_, Note.Number key, _) -> Some $"NOTE {told} {key}"
            | Strike.Struck _
            | Strike.Beaten _ -> Some $"HIT {told}"

    /// <summary>
    /// The lines that tell which parts have a place, and how they move.
    /// </summary>
    /// <param name="track">The track.</param>
    /// <returns>A line for each way: the part, the beats it is heard between, and the way.</returns>
    let private wayLines track =
        track.Travels
        |> Map.values
        |> List.ofSeq
        |> List.collect Travel.legs
        |> List.map (fun leg ->
            let way = leg.Along |> Way.written |> String.concat " "
            $"WAY {leg.Part} {micro leg.From} {micro leg.Until} {way}")

    /// <summary>
    /// All that is told of the track given last when it begins to be heard.
    /// </summary>
    /// <param name="hall">The hall.</param>
    /// <param name="track">The track.</param>
    /// <returns>The lines.</returns>
    let private announced hall track =
        [ $"SONG {hall.Number}" ]
        @ (track.Strikes |> List.choose strikeLine)
        @ wayLines track
        @ [ $"PLAY {micro track.Pace} {track.Hertz} {Array.last track.Starts}" ]

    /// <summary>
    /// The preparing of a passage, if it was begun.
    /// </summary>
    /// <param name="kept">The passages known.</param>
    /// <param name="passage">The passage.</param>
    /// <returns>The work, or nothing.</returns>
    let private workOn kept passage =
        kept
        |> Map.tryFind passage.Mark
        |> Option.bind (List.tryFind (_.Passage >> (=) passage))

    /// <summary>
    /// What came of the preparing of a passage that has ended.
    /// </summary>
    /// <param name="rehearsal">The passage, whose work has ended.</param>
    /// <returns>The passage prepared, or every fault in words, that of a defect among them.</returns>
    let private outcome rehearsal =
        match rehearsal.Work.Exception with
        | null -> rehearsal.Work.Result
        | broken -> Error [ broken.GetBaseException().Message ]

    /// <summary>
    /// How ready a bar of a track is.
    /// </summary>
    /// <param name="kept">The passages known.</param>
    /// <param name="track">The track.</param>
    /// <param name="bar">The bar.</param>
    /// <returns>Preparing while one of its passages is, unfit when one was refused, otherwise fit.</returns>
    let private readiness kept track bar =
        let ended = track |> Track.passages bar |> List.map (workOn kept >> Option.filter _.Work.IsCompleted)

        match List.contains None (ended |> List.map (Option.map ignore)) with
        | true -> Preparing
        | false ->
            match ended |> List.choose id |> List.forall (outcome >> Result.isOk) with
            | true -> Fit
            | false -> Unfit

    /// <summary>
    /// The passages that are still wanted.
    /// </summary>
    /// <param name="marks">The marks of those wanted.</param>
    /// <param name="kept">The passages known.</param>
    /// <returns>Those wanted.</returns>
    let private wantedOf marks kept =
        kept |> Map.filter (fun mark _ -> Set.contains mark marks)

    /// <summary>
    /// Prepares passages in the background at a low priority, in their order, as many at once as there are processors.
    /// </summary>
    /// <param name="leave">Drops the passages that were not begun.</param>
    /// <param name="rehearsals">The passages.</param>
    /// <returns>The work of all of them.</returns>
    /// <remarks>Without that bound .NET adds threads while the instruments wait for one another, and the bar that sounds next is one of dozens. A thread of the pool gets its usual priority back from .NET when it is done.</remarks>
    let private inBackground leave rehearsals =
        let softly rehearsal =
            Thread.CurrentThread.Priority <- ThreadPriority.BelowNormal
            rehearsal.Work.RunSynchronously()

        task {
            do! Task.Yield()
            let inOrder = Partitioner.Create(Seq.ofList rehearsals, EnumerablePartitionerOptions.NoBuffering)
            return Parallel.ForEach(inOrder, ParallelOptions(CancellationToken = leave, MaxDegreeOfParallelism = Environment.ProcessorCount), softly)
        }

    /// <summary>
    /// The hall with every passage that is still to be heard being prepared, those of the nearest bar first. While nothing sounds, they are those of the song that is foreseen.
    /// </summary>
    /// <param name="hall">The hall.</param>
    /// <returns>The hall. What it was preparing before is dropped where it was not begun, and otherwise finished.</returns>
    let private rehearsed hall =
        hall.Leave.Cancel()

        let show =
            match hall.Show, hall.Ahead with
            | Quiet, Some track when track.Hertz = hall.Granted -> Opening track
            | (Quiet | Opening _ | Running _), _ -> hall.Show

        let begun = hall.Kept |> Map.map (fun _ -> List.filter (fun rehearsal -> rehearsal.Work.Status <> TaskStatus.Created))

        let planned (kept, rehearsals) (track, passage) =
            match workOn kept passage with
            | Some _ -> kept, rehearsals
            | None ->
                let rehearsal =
                    { Passage = passage
                      Work = new Task<_>(fun () -> passage |> Making.ofPassage track.Hertz (Track.bar track)) }

                let others = kept |> Map.tryFind passage.Mark |> Option.defaultValue []
                kept |> Map.add passage.Mark (rehearsal :: others), rehearsal :: rehearsals

        let kept, rehearsals =
            show
            |> Conductor.urgent (readiness begun)
            |> Seq.collect (fun (track, bar) -> track |> Track.passages bar |> List.map (fun passage -> track, passage))
            |> Seq.fold planned (begun, [])

        let leave = new CancellationTokenSource()
        rehearsals |> List.rev |> inBackground leave.Token |> ignore
        { hall with Kept = kept; Leave = leave }

    /// <summary>
    /// How much louder than it is written a passage is to be played.
    /// </summary>
    /// <param name="hands">What is held.</param>
    /// <param name="entry">The passage.</param>
    /// <returns>The decibels, or nothing when no hand holds it, or one holds only some of its notes.</returns>
    let private moved hands entry =
        hands
        |> List.filter (fun held -> entry.Numbers |> List.forall held.Reached.Contains)
        |> List.tryPick (fun held ->
            match held.Stands with
            | Some(Loudness decibels) -> Some(float decibels - entry.Volume)
            | Some(Whereabouts _)
            | None -> None)

    /// <summary>
    /// Where a note is to be heard from in place of where it is written.
    /// </summary>
    /// <param name="hands">What is held.</param>
    /// <param name="call">The note.</param>
    /// <returns>The spot, or nothing when no hand holds it.</returns>
    let private led hands call =
        hands
        |> List.tryPick (fun held ->
            match held.Stands, held.Reached |> Set.contains call.Rank with
            | Some(Whereabouts spot), true -> Some spot
            | Some(Whereabouts _), false
            | Some(Loudness _), _
            | None, _ -> None)

    /// <summary>
    /// The way a note goes while a hand may hold it.
    /// </summary>
    /// <param name="hands">What is held.</param>
    /// <param name="call">The note.</param>
    /// <returns>The way that is written, or one that stays where the hand is.</returns>
    let private wayOf hands call =
        match led hands call with
        | Some spot -> { call.Way with Voyage = Staying spot }
        | None -> call.Way

    /// <summary>
    /// The notes of a passage by the engine's numbers.
    /// </summary>
    /// <param name="at">The sample its bar starts at.</param>
    /// <param name="before">How many notes were numbered before it.</param>
    /// <param name="making">The passage.</param>
    /// <returns>Each note, its first sample and the one after its last.</returns>
    let private numbered at before making =
        let spans = making |> Voices.spans at

        let notes =
            making.Events
            |> List.choose (fun event ->
                match event.Event with
                | StartInstance(_, InstanceId note, _)
                | StartPlaced(_, InstanceId note, _, _) -> Some(InstanceId(before + note))
                | _ -> None)

        List.map2 (fun note (from, until) -> note, from, until) notes spans

    /// <summary>
    /// Everything a bar needs, joined to what the engine was sent.
    /// </summary>
    /// <param name="hall">The hall.</param>
    /// <param name="course">The course.</param>
    /// <param name="numbering">The numbers given so far.</param>
    /// <param name="ends">The last sample that sounds.</param>
    /// <param name="sounds">The new sounds.</param>
    /// <param name="events">The events.</param>
    /// <param name="bar">The bar.</param>
    /// <param name="living">The passages whose notes are not gone yet.</param>
    /// <returns>The same with those of the bar.</returns>
    let private joined hall course (numbering, ends, sounds, events, living) bar =
        let at = course.Begins + Track.start bar course.Track
        let beat = float (Track.bar course.Track) / 4.0
        let loudspeakers = hall.Output |> Option.map _.Loudspeakers |> Option.defaultValue 1

        course.Track
        |> Track.entries bar
        |> List.choose (fun entry ->
            entry.Passage
            |> workOn hall.Kept
            |> Option.map (
                outcome
                >> Result.map (fun making ->
                    let calls = course.Track |> Track.calls bar entry
                    let placed = making |> Placing.placed loudspeakers beat (Track.beatOf bar) (calls |> List.map (fun call -> call.Struck, wayOf hall.Hands call))
                    entry, calls, moved hall.Hands entry |> Option.fold (fun held decibels -> held |> Placing.louder loudspeakers decibels) placed)
            ))
        |> List.fold
            (fun (numbering, ends, sounds, events, living) made ->
                match made with
                | Error faults ->
                    faults |> List.iter (fun fault -> hall.Say(Refusal.plain fault))
                    numbering, ends, sounds, events, living
                | Ok(entry, calls, making) ->
                    let after, fresh, sent = numbering |> Bridge.joined at making

                    let held =
                        { Entry = entry
                          Notes = making |> numbered at numbering.Notes
                          Callers =
                            making
                            |> Placing.callers beat (Track.beatOf bar) (calls |> List.map (fun call -> call.Struck, call))
                            |> List.map (fun (note, call) -> InstanceId(numbering.Notes + note), call) }

                    after, max ends (at + making.Lasts), sounds @ fresh, events @ sent, held :: living)
            (numbering, ends, sounds, events, living)

    /// <summary>
    /// When each voice begins and is gone.
    /// </summary>
    /// <param name="living">The passages whose notes are not gone yet.</param>
    /// <returns>The first sample of each voice and the one after its last.</returns>
    let private spansOf living =
        living |> List.collect (_.Notes >> List.map (fun (_, from, until) -> from, until))

    /// <summary>
    /// The hall once a song given later begins to be heard: a hand that did not move since then lets go of its notes, for the song says itself how loud they are and where they stand.
    /// </summary>
    /// <param name="hall">The hall.</param>
    /// <returns>The hall.</returns>
    let private released hall =
        { hall with
            Hands =
                hall.Hands
                |> List.indexed
                |> List.choose (fun (index, hand) ->
                    match hand.Later, index with
                    | true, _ -> Some hand
                    | false, 0 -> Some { hand with Stands = None }
                    | false, _ -> None) }

    /// <summary>
    /// The hall with every note in the hand on its way to where the hand stands: those that sound at once, those to come from their first sample.
    /// </summary>
    /// <param name="hall">The hall.</param>
    /// <returns>The hall.</returns>
    let private carriedOut hall =
        match hall.House with
        | None -> hall
        | Some house ->
            let now = int64 (Player.clock house.Player).ClockRendered
            let loudspeakers = house.Room.Loudspeakers
            let lasting = float hall.Granted * swiftly |> int64

            let louder living =
                match moved hall.Hands living.Entry with
                | None -> []
                | Some decibels ->
                    let level = Placing.level loudspeakers decibels

                    living.Notes
                    |> List.filter (fun (_, _, until) -> until > now)
                    |> List.map (fun (note, from, _) ->
                        match from <= now with
                        | true -> now, RampLevel(TargetInstance note, level, lasting * 1L<sample>)
                        | false -> from, SetLevel(TargetInstance note, level))

            let elsewhere living =
                living.Callers
                |> List.choose (fun (note, call) -> call |> led hall.Hands |> Option.map (fun spot -> note, Placing.pointOf spot))
                |> List.collect (fun (note, point) ->
                    living.Notes
                    |> List.filter (fun (found, _, until) -> found = note && until > now)
                    |> List.map (fun (_, from, _) ->
                        match from <= now with
                        | true -> now, RampPlace(note, point, lasting * 1L<sample>)
                        | false -> from, SetPlace(note, point)))

            let events =
                house.Living
                |> List.collect (fun living -> louder living @ elsewhere living)
                |> List.sortBy fst
                |> List.mapi (fun index (at, event) -> { At = at * 1L<sample>; Sequence = house.Numbering.Sent + int64 index + 1L; Event = event })

            match house.Player |> Player.send events with
            | Ok() -> ()
            | Error fault -> hall.Say(Refusal.plain (string fault))

            let numbering = { house.Numbering with Sent = house.Numbering.Sent + int64 (List.length events) }
            { hall with House = Some { house with Numbering = numbering } }

    /// <summary>
    /// A player started on an engine that holds the first bars.
    /// </summary>
    /// <param name="rate">The samples a second the device was granted.</param>
    /// <param name="most">The most voices it is to sound at once.</param>
    /// <param name="room">The device.</param>
    /// <param name="sounds">The sounds of the first bars.</param>
    /// <param name="events">The events of the first bars.</param>
    /// <returns>The player, or the fault in words.</returns>
    let private started rate most room sounds events =
        let held =
            sounds
            |> List.fold (fun table sound -> table |> Result.bind (Definitions.register sound >> Result.mapError string)) (Ok Definitions.empty)

        let engine =
            held
            |> Result.bind (Engine.createDelivering WithVoices rate most 0.005 >> Result.mapError string)
            |> Result.bind (Engine.withBusCapacity buses >> Result.mapError string)
            |> Result.map (Engine.enter events)

        engine |> Result.bind (fun ready -> room |> Room.played admissible ready)

    /// <summary>
    /// The hall with the player stopped and the device let go.
    /// </summary>
    /// <param name="hall">The hall.</param>
    /// <returns>The hall, in which nothing sounds.</returns>
    let private emptied hall =
        hall.House |> Option.iter (fun house -> house.Player |> Player.stop |> ignore)
        hall.Output |> Option.iter (fun room -> room.Free())

        { hall with
            Output = None
            House = None
            Show = Quiet }

    /// <summary>
    /// The first bars of a track sounding on the device that was opened for it.
    /// </summary>
    /// <param name="hall">The hall.</param>
    /// <param name="course">The course.</param>
    /// <param name="bars">The first bars.</param>
    /// <param name="room">The device.</param>
    /// <returns>The device with its player, or the fault in words.</returns>
    let private raised hall course bars room =
        let numbering, ends, sounds, events, living = bars |> List.fold (joined hall course) (Bridge.unnumbered, 0L, [], [], [])

        started course.Track.Hertz hall.Able room sounds events
        |> Result.map (fun player ->
            { Room = room
              Player = player
              Most = hall.Able
              Numbering = numbering
              Ends = ends
              Since = course.Begins
              Voices = living |> spansOf
              Living = living
              Cues =
                [ { Heard = 0L
                    Since = course.Begins
                    Lines = announced hall course.Track } ] })

    /// <summary>
    /// A bar sent to the player that is running.
    /// </summary>
    /// <param name="hall">The hall.</param>
    /// <param name="course">The course.</param>
    /// <param name="bar">The bar.</param>
    /// <param name="lines">What is told when the bar is heard.</param>
    /// <param name="house">The device and its player.</param>
    /// <returns>The device and its player.</returns>
    let private sent hall course bar lines house =
        let numbering, ends, sounds, events, living = joined hall course (house.Numbering, house.Ends, [], [], house.Living) bar

        let admitted =
            match sounds with
            | [] -> Ok()
            | _ -> house.Player |> Player.admit sounds

        match admitted |> Result.bind (fun () -> house.Player |> Player.send events) with
        | Ok() -> ()
        | Error fault -> hall.Say(Refusal.plain fault)

        { house with
            Numbering = numbering
            Ends = ends
            Voices = living |> spansOf
            Living = living
            Cues = house.Cues @ [ { Heard = course.Begins + Track.start bar course.Track; Since = course.Begins; Lines = lines } ] }

    /// <summary>
    /// The hall after something was done.
    /// </summary>
    /// <param name="deed">What is to be done.</param>
    /// <param name="hall">The hall.</param>
    /// <returns>The hall.</returns>
    let private done' deed hall =
        match deed with
        | Start(course, bars) ->
            let hall = released hall

            match hall.Output |> Option.map (raised hall course bars) with
            | Some(Ok house) -> { hall with House = Some house }
            | Some(Error fault) ->
                hall.Say(Refusal.plain fault)
                hall.Say "END"
                emptied hall
            | None -> emptied hall
        | Send(course, bar) -> { hall with House = hall.House |> Option.map (sent hall course bar []) }
        | Land(course, bar) ->
            let landed = released hall
            { landed with House = landed.House |> Option.map (sent landed course bar (announced landed course.Track)) }
        | Refuse(track, bars) ->
            bars
            |> List.collect (fun bar -> track |> Track.passages bar)
            |> List.choose (workOn hall.Kept)
            |> List.collect (fun work ->
                match outcome work with
                | Ok _ -> []
                | Error faults -> faults)
            |> List.distinct
            |> List.iter (fun fault -> hall.Say(Refusal.plain fault))

            match hall.Show with
            | Quiet ->
                hall.Say "END"
                emptied hall
            | Opening _
            | Running _ -> hall

    /// <summary>
    /// The first sample that was not heard yet.
    /// </summary>
    /// <param name="house">The device and its player.</param>
    /// <returns>The sample.</returns>
    let private heard house = int64 (Player.heard house.Player)

    /// <summary>
    /// Tells how far the sound was heard, how loud each loudspeaker is, and what was waiting for that moment.
    /// </summary>
    /// <param name="say">Where the lines go.</param>
    /// <param name="house">The device and its player.</param>
    /// <returns>The device and its player, with what is still to be told.</returns>
    let private reported say house =
        let place = heard house
        let due, later = house.Cues |> List.partition (fun cue -> cue.Heard <= place)
        let since = due |> List.tryLast |> Option.map _.Since |> Option.defaultValue house.Since
        due |> List.collect _.Lines |> List.iter say
        house.Player |> Player.takeJournal |> ignore
        say $"HEARD {max 0L (place - since)}"

        house.Room.Levels().ChannelLevels
        |> List.map (fun level -> level.PeakLevel |> min 99.0<dB> |> float |> (*) 100.0 |> round |> int |> string)
        |> String.concat " "
        |> fun peaks -> say $"LEVELS {peaks}"

        let left = house.Voices |> List.filter (fun (_, until) -> until > place)
        say $"VOICES {left |> Voices.sounding place |> min house.Most}"
        { house with
            Cues = later
            Since = since
            Voices = left
            Living = house.Living |> List.filter (_.Notes >> List.exists (fun (_, _, until) -> until > place)) }

    /// <summary>
    /// Tells how much of the first bars is ready, while nothing sounds yet.
    /// </summary>
    /// <param name="hall">The hall.</param>
    let private counted hall =
        match hall.Show with
        | Opening track ->
            let works = Conductor.first track |> List.collect (fun bar -> track |> Track.passages bar) |> List.choose (workOn hall.Kept)
            hall.Say $"READY {works |> List.filter _.Work.IsCompleted |> List.length} {List.length works}"
        | Quiet
        | Running _ -> ()

    /// <summary>
    /// The hall with a device open, and how many samples a second the system grants on it.
    /// </summary>
    /// <param name="hall">The hall.</param>
    /// <returns>The hall, or the fault in words. What was prepared for another rate is forgotten.</returns>
    let private lit hall =
        match hall.Output with
        | Some _ -> Ok hall
        | None ->
            Room.entered hall.Backend
            |> Result.map (fun room ->
                let granted = room.Device.Granted.GrantedRate

                { hall with
                    Output = Some room
                    Granted = granted
                    Kept =
                        match granted = hall.Granted with
                        | true -> hall.Kept
                        | false -> hall.Kept |> wantedOf Set.empty })

    /// <summary>
    /// The hall once a song is given to it.
    /// </summary>
    /// <param name="number">The number of the song.</param>
    /// <param name="cutting">The song, cut into bars.</param>
    /// <param name="hall">The hall.</param>
    /// <returns>The hall, with the first bars being prepared at the rate of the device. The same one, when the device or the song is refused.</returns>
    /// <remarks>A song that was foreseen is being prepared already, and goes on being so: begun anew, its later bars would crowd out those begun before.</remarks>
    let private given number cutting hall =
        let ready =
            lit hall
            |> Result.bind (fun open' ->
                cutting
                |> Track.timed open'.Granted
                |> Result.mapError (List.map Refusal.sentence >> String.concat " ")
                |> Result.map (fun track -> open', track))

        match ready with
        | Error fault ->
            hall.Say(Refusal.plain fault)
            hall
        | Ok(open', track) ->
            let show = open'.Show |> Conductor.given track

            let marks =
                Conductor.wanted show
                |> List.collect (fst >> _.Passages >> Map.values >> Seq.concat >> Seq.map _.Passage.Mark >> List.ofSeq)
                |> Set.ofList

            { open' with
                Show = show
                Number = number
                Latest = Some cutting
                Hands =
                    match open'.Latest |> Option.exists (fun before -> cutting.Onsets |> Track.alike before.Onsets) with
                    | true -> open'.Hands |> List.map (fun hand -> { hand with Later = false })
                    | false -> []
                Kept = open'.Kept |> wantedOf marks }
            |> match open'.Show, open'.Ahead with
               | Quiet, Some ahead when ahead.Hertz = open'.Granted -> id
               | (Quiet | Opening _ | Running _), _ -> rehearsed

    /// <summary>
    /// The hall one moment later.
    /// </summary>
    /// <param name="hall">The hall.</param>
    /// <returns>The hall, with what was due sent and told.</returns>
    let private onward hall =
        let told = { hall with House = hall.House |> Option.map (reported hall.Say) }
        counted told

        let rendered =
            told.House
            |> Option.map (fun house -> int64 (Player.clock house.Player).ClockRendered)
            |> Option.defaultValue 0L

        match told.House with
        | Some house when Conductor.spent told.Show && heard house >= house.Ends + int64 (told.Granted / 4) ->
            match Conductor.over told.Show, told.Latest with
            | Opening _, Some cutting -> emptied told |> given told.Number cutting
            | (Quiet | Opening _ | Running _), _ ->
                hall.Say "END"
                emptied told
        | Some _
        | None ->
            match told.Show |> Conductor.next rendered (readiness told.Kept) with
            | show, None -> { told with Show = show }
            | show, Some deed ->
                let after = { told with Show = show } |> done' deed

                match deed with
                | Start _
                | Send _ -> after
                | Land _
                | Refuse _ -> rehearsed after

    /// <summary>
    /// The marks of every passage of a track.
    /// </summary>
    /// <param name="track">The track.</param>
    /// <returns>The marks.</returns>
    let private marksOf track = track.Passages |> Map.values |> Seq.concat |> Seq.map _.Passage.Mark |> Set.ofSeq

    /// <summary>
    /// The hall once a song that may be asked for is given to it.
    /// </summary>
    /// <param name="rate">The samples a second it is likely to be heard at.</param>
    /// <param name="song">The song, cut into bars, or its faults, which nobody is told until it is asked for.</param>
    /// <param name="hall">The hall.</param>
    /// <returns>The hall, with the song being prepared when nothing sounds.</returns>
    let private foreseeing rate song hall =
        let ahead = song |> Result.toOption |> Option.bind (Track.timed rate >> Result.toOption)
        let next = { hall with Foreseen = Some song; Ahead = ahead }

        match hall.Show with
        | Opening _
        | Running _ -> next
        | Quiet ->
            let marks =
                match rate = hall.Granted with
                | true -> ahead |> Option.map marksOf |> Option.defaultValue Set.empty
                | false -> Set.empty

            { next with Granted = rate; Kept = hall.Kept |> wantedOf marks } |> rehearsed

    /// <summary>
    /// The hall once a song is to be heard.
    /// </summary>
    /// <param name="song">The song, cut into bars, or its faults, which are told.</param>
    /// <param name="hall">The hall.</param>
    /// <returns>The hall.</returns>
    let private wished song hall =
        match song with
        | Error faults ->
            faults |> Refusal.line |> Option.iter hall.Say
            hall
        | Ok cutting -> hall |> given hall.Called cutting

    /// <summary>
    /// The hall after it was asked something.
    /// </summary>
    /// <param name="request">What it was asked.</param>
    /// <param name="hall">The hall.</param>
    /// <returns>The hall.</returns>
    let private asked request hall =
        match request with
        | Hush ->
            let quiet = emptied hall
            hall.Say "HUSHED"
            rehearsed quiet
        | Settle ->
            match hall.Show with
            | Quiet -> hall.Say "END"
            | Opening _
            | Running _ -> ()

            hall
        | Call number -> { hall with Called = number }
        | Carry number -> { hall with Able = max usual number }
        | Reach song ->
            let sounding =
                match hall.Show with
                | Running(course, _) -> Some course.Track.Strikes
                | Opening track -> Some track.Strikes
                | Quiet -> None

            let reached =
                match song, hall.Latest with
                | Ok asked, Some latest when sounding |> Option.exists (Track.alike asked.Onsets) && asked.Onsets |> Track.alike latest.Onsets ->
                    let turn, metres = elsewhere
                    (asked |> Track.playedAt (float sought)) + (asked |> Track.standingAt (Place.at turn metres))
                | (Ok _ | Error _), _ -> Set.empty

            hall.Say $"REACH {Set.count reached}"
            { hall with Hands = { Reached = reached; Stands = None; Later = false } :: (hall.Hands |> List.filter _.Stands.IsSome) }
        | Move held ->
            match hall.Hands with
            | [] -> hall
            | hand :: before -> { hall with Hands = { hand with Stands = Some held; Later = true } :: before } |> carriedOut
        | Hear song -> { hall with Foreseen = None; Ahead = None } |> wished song
        | Foresee(rate, song) -> hall |> foreseeing rate song
        | Begin -> hall.Foreseen |> Option.fold (fun hall song -> hall |> wished song) hall
        | Forget -> { hall with Foreseen = None; Ahead = None } |> rehearsed

    /// <summary>
    /// A stage of its own on a device.
    /// </summary>
    /// <param name="backend">How the device is opened, each time something is to sound.</param>
    /// <param name="say">Hears every line there is to tell. It is called from another thread.</param>
    /// <returns>The stage. What it is asked returns at once, and what is sounding goes on when a song has a fault.</returns>
    /// <remarks>
    /// It has a thread of its own: the threads of the common pool are busy preparing bars, and a stage that waited for one would send a bar late. A song is cut by the caller for the same reason. The bars are looked after by the clock, however many requests come between two looks.
    /// </remarks>
    /// <example><code>Stage.on (Backends.placedForThisSystem ()) ignore</code></example>
    let on backend say =
        let requests = ConcurrentQueue<Request>()
        let called = new AutoResetEvent false

        let overtaken request =
            match request, requests.TryPeek() with
            | Move _, (true, Move _) -> true
            | _, _ -> false

        let rec keep due hall =
            let patience =
                match hall.Show with
                | Quiet -> Timeout.Infinite
                | Opening _
                | Running _ -> due - Environment.TickCount64 |> max 0L |> int

            match patience with
            | 0 -> keep (Environment.TickCount64 + rest) (onward hall)
            | _ ->
                match requests.TryDequeue() with
                | true, request when overtaken request -> keep due hall
                | true, request -> keep due (asked request hall)
                | false, _ ->
                    called.WaitOne patience |> ignore
                    keep due hall

        let post request =
            requests.Enqueue request
            called.Set() |> ignore

        Thread((fun () -> keep 0L (quietHall backend say)), IsBackground = true, Name = "Fandango stage").Start()

        { Hear = fun names song -> post (Hear(song |> Track.cut names))
          Foresee = fun rate names song -> post (Foresee(rate, song |> Track.cut names))
          Begin = fun () -> post Begin
          Forget = fun () -> post Forget
          Call = fun number -> post (Call number)
          Carry = fun number -> post (Carry number)
          Reach = fun names song -> post (Reach(song |> Track.cut names))
          Move = fun held -> post (Move held)
          Hush = fun () -> post Hush
          Settle = fun () -> post Settle }

    /// <summary>
    /// Prints a line for the window that opened this session.
    /// </summary>
    /// <param name="line">The line.</param>
    let private printed line =
        Console.Out.WriteLine $"@@ {line}"
        Console.Out.Flush()

    let private home = lazy (on (Backends.placedForThisSystem ()) printed)

    /// <summary>
    /// Sounds a song on the one stage of this session, whose lines are printed for the window that opened it.
    /// </summary>
    /// <param name="names">The names of the parts of each section of the song, by which a part is known again in another section and after an edit.</param>
    /// <param name="song">The song.</param>
    /// <example><code>song |> Stage.hear [ [ "drums"; "bass" ]; [ "drums" ] ]</code></example>
    let hear names song = home.Value.Hear names song

    /// <summary>
    /// Prepares a song on the one stage of this session while nothing sounds, for the rate the system states for its output. When it states none, for 48000 samples a second.
    /// </summary>
    /// <param name="names">The names of the parts of each section of the song.</param>
    /// <param name="song">The song.</param>
    /// <example><code>song |> Stage.foresee [ [ "drums"; "bass" ] ]</code></example>
    let foresee names song =
        match Fonia.Output.describe () |> Result.map _.Program with
        | Ok(Some program) -> home.Value.Foresee (program.ProgramFrequency / 1<Hz>) names song
        | Ok None
        | Error _ -> home.Value.Foresee 48000 names song

    /// <summary>
    /// Sounds the song that was foreseen last on the one stage of this session.
    /// </summary>
    /// <example><code>Stage.start ()</code></example>
    let start () = home.Value.Begin()

    /// <summary>
    /// Drops the song that was foreseen on the one stage of this session.
    /// </summary>
    /// <example><code>Stage.forget ()</code></example>
    let forget () = home.Value.Forget()

    /// <summary>
    /// Numbers the songs this session sounds from now on, so that the window knows which of the scripts it sent is heard.
    /// </summary>
    /// <param name="number">The number.</param>
    /// <example><code>Stage.call 1</code></example>
    let call number = home.Value.Call number

    /// <summary>
    /// Gives the one stage of this session room for as many voices as this machine can sound, from the next time a song begins.
    /// </summary>
    /// <param name="number">The number. There is always room for the usual one, which a song without places can reach on a slower machine.</param>
    /// <example><code>Stage.carry 420</code></example>
    let carry number = home.Value.Carry number

    /// <summary>
    /// Finds the notes that a written volume or place belongs to on the one stage of this session.
    /// </summary>
    /// <remarks>Stage.sought is a volume that nobody writes, and no sum of two written ones makes it. Stage.elsewhere is a direction and a distance that nobody writes.</remarks>
    /// <param name="names">The names of the parts of each section of the song.</param>
    /// <param name="song">The song that sounds, with Stage.sought in place of that volume, or what Stage.elsewhere says in place of that place.</param>
    /// <example><code>song |> Stage.reach [ [ "drums"; "bass" ] ]</code></example>
    let reach names song = home.Value.Reach names song

    /// <summary>
    /// Plays the notes that were found on the one stage of this session at another volume or from another spot at once.
    /// </summary>
    /// <param name="held">The volume or the spot.</param>
    /// <example><code>Loudness -9.0&lt;dB&gt; |> Stage.move</code></example>
    let move held = home.Value.Move held

    /// <summary>
    /// Stops the sound of the one stage of this session.
    /// </summary>
    /// <example><code>Stage.hush ()</code></example>
    let hush () = home.Value.Hush()

    /// <summary>
    /// Asks the one stage of this session to tell when nothing sounds and nothing is going to, which the window cannot know after a script with a mistake.
    /// </summary>
    /// <example><code>Stage.settle ()</code></example>
    let settle () = home.Value.Settle()

    /// <summary>
    /// A small song with a sound and three instruments, all but one of the parts heard from a place of their own, one for each kind of movement.
    /// </summary>
    /// <returns>The song.</returns>
    let private exercise () =
        let sound =
            Synth.saw Port.pitch
            |> Filter.lowPassAt 2000.0<Hz> (Q 1.0)
            |> Synth.envelope Envelope.pluck

        [ [ [ A3; E4 ] |> Notes.on sound |> Part.circle 1<bar>
            [ A1; E2 ] |> Notes.on Synths.tightBass |> Part.at Place.left
            [ C4; G4 ] |> Notes.on Synths.darkPad |> Part.path (Path.line Place.far Place.near 2<bar>)
            [ C5; E5; G5; E5 ] |> Notes.on sound |> Part.placeEach [ Place.left; Place.right ] |> Part.glide 0.5<beat>
            [ C6; G5 ] |> Notes.on sound |> Part.launch Place.near Place.far 0.5<beat>
            [ C4; G4 ] |> Notes.on Acoustic.acousticGrandPiano ]
          |> Bars.together 2<bar> ]
        |> Song.inOrder 240.0<bpm>

    /// <summary>
    /// Plays a small song on a simulated device, unheard, so that the code is warm when the first real one is asked for.
    /// </summary>
    /// <remarks>The simulated device has the rate the system states for its output. When it states none, nothing is played.</remarks>
    /// <example><code>Stage.rehearse ()</code></example>
    let rehearse () =
        match Fonia.Output.describe () |> Result.map _.Program with
        | Ok(Some program) -> (on (Backends.placedSimulatedAt (program.ProgramFrequency / 1<Hz>) 2) ignore).Hear [ [ "lead"; "bass"; "pad"; "hats"; "bells"; "piano" ] ] (exercise ())
        | Ok None
        | Error _ -> ()

    /// <summary>
    /// How many voices this machine can sound in time, every one with a place and moving.
    /// </summary>
    /// <returns>The number. Nothing, when Fonia refuses the trial.</returns>
    /// <remarks>
    /// It takes a few seconds in a program that has just started, so it is meant for a process of its own. The voices are tried at the rate and on the channels the system states for its output, or at 48000 samples a second on two channels when it states none.
    /// </remarks>
    /// <example><code>Stage.possible ()</code></example>
    let possible () =
        let ticking () = float (Diagnostics.Stopwatch.GetTimestamp()) / float Diagnostics.Stopwatch.Frequency

        let rate, channels =
            Fonia.Output.describe ()
            |> Result.toOption
            |> Option.bind _.Program
            |> Option.map (fun program -> program.ProgramFrequency / 1<Hz>, program.ProgramChannels)
            |> Option.defaultValue (48000, 2)

        Room.assumed channels
        |> Result.toOption
        |> Option.bind (fun layout -> rate |> Voices.possible ticking layout)
