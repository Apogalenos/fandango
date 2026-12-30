namespace Fandango.Stage

open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel

/// <summary>
/// What one instrument, or one part that is not an instrument, strikes in one bar, written as if that bar were the song's second.
/// </summary>
/// <remarks>Two bars that sound alike are equal passages wherever they stand, so that a passage is prepared once.</remarks>
type Passage =
    {
        /// The tempo in beats a minute.
        Tempo: float
        /// What is struck, the first beat of the bar being beat four.
        Struck: Event<Strike> list
        /// A number that equal passages share, to find one quickly.
        Mark: int
    }

/// <summary>
/// A passage and which part it is of. Where it is heard from does not change what has to be prepared.
/// </summary>
type Entry =
    {
        /// The passage.
        Passage: Passage
        /// The name of the part and where its line says it stands, or nothing when it comes from every loudspeaker alike.
        Placed: (string * (Stand * Rational)) option
        /// The volume its notes are played at, in decibels.
        Volume: float
        /// Which of the strikes of the song these are, counted from nought.
        Numbers: int list
    }

/// <summary>
/// A song cut into bars, before it is known how many samples a second the output takes.
/// </summary>
type Cutting =
    {
        /// The tempo in beats a minute.
        Speed: float
        /// How many bars it has.
        Count: int
        /// The passages of each bar that has any.
        Pieces: Map<int, Entry list>
        /// Everything that is struck, where it stands in the song, with the number of its part.
        Onsets: (int * Event<Strike>) list
        /// The notes that have a place, by the name of their part.
        Calls: Map<string, Call list>
    }

/// <summary>
/// A song cut into bars, each at its sample.
/// </summary>
type Track =
    {
        /// The samples a second of the output it is timed for.
        Hertz: int
        /// The tempo in beats a minute.
        Pace: float
        /// How many bars it has.
        Bars: int
        /// The sample each bar starts at, counted from the start of the song, and after them the sample the song ends at.
        Starts: int64 array
        /// The passages of each bar that has any.
        Passages: Map<int, Entry list>
        /// Everything that is struck, where it stands in the song, with the number of its part.
        Strikes: (int * Event<Strike>) list
        /// The notes that have a place, by the name of their part.
        Travels: Map<string, Call list>
    }

module Track =

    /// <summary>
    /// The beat a strike begins at.
    /// </summary>
    /// <param name="event">The strike.</param>
    /// <returns>The beat.</returns>
    let private onsetOf event =
        let (Span.Bounds(start, _)) = event.Whole
        start

    /// <summary>
    /// The bar a beat stands in, and whether it stands exactly on the bar's first beat.
    /// </summary>
    /// <param name="beat">The beat, not below nought.</param>
    /// <returns>The bar, the first being nought, and whether the beat is its first.</returns>
    let private barOf beat =
        let (Rational.Fraction(over, under)) = beat
        let (Rational.Fraction(beats, _)) = Time.beatsPerBar
        int (over / (beats * under)), over % (beats * under) = 0I

    /// <summary>
    /// A stretch of time moved by some beats.
    /// </summary>
    /// <param name="distance">The beats, forwards when above nought.</param>
    /// <param name="span">The stretch.</param>
    /// <returns>The stretch moved, which is never backwards because the one given is not.</returns>
    let private movedSpan distance span =
        let (Span.Bounds(start, stop)) = span
        Span.make (Rational.add start distance) (Rational.add stop distance) |> Result.defaultValue span

    /// <summary>
    /// The round of a figure that a strike belongs to, by which an instrument's phrases are told apart.
    /// </summary>
    /// <param name="event">The strike.</param>
    /// <returns>The steps in the data down to the innermost round, that one first.</returns>
    let private roundOf event =
        event.Identity.Path
        |> List.rev
        |> List.skipWhile (fun step ->
            match step with
            | Child _ -> true
            | Round _ -> false)

    /// <summary>
    /// A strike moved to the second bar, with all that is counted from the song's start, and with no more of its place in the data than which of the bar's rounds it belongs to.
    /// </summary>
    /// <param name="rounds">The rounds of the bar.</param>
    /// <param name="number">The bar it stands in.</param>
    /// <param name="event">The strike.</param>
    /// <returns>The strike.</returns>
    let private asSecond rounds number event =
        let distance = Time.ofBars (Time.ofInt (1 - number))

        { event with
            Whole = movedSpan distance event.Whole
            Part = movedSpan distance event.Part
            Identity =
                { Path = [ rounds |> List.findIndex ((=) (roundOf event)) |> int64 |> Round ]
                  Within = Rational.zero }
            Steerings = event.Steerings |> List.map (fun steering -> { steering with Origin = Rational.add steering.Origin distance })
            Manners = event.Manners |> List.map (fun manner -> { manner with Origin = Rational.add manner.Origin distance }) }

    /// <summary>
    /// The instrument that plays a strike, if one does.
    /// </summary>
    /// <param name="event">The strike.</param>
    /// <returns>The instrument, or nothing for a sound.</returns>
    let private playerOf event =
        match event.Value with
        | Strike.Performed(musician, _, _) -> Some musician
        | Strike.Beaten _
        | Strike.Sounded _
        | Strike.Accented _
        | Strike.Struck _ -> None

    /// <summary>
    /// What is quick to compare of a strike: when it is and which note it is.
    /// </summary>
    /// <param name="event">The strike.</param>
    /// <returns>The number.</returns>
    let private markOf event =
        match event.Value with
        | Strike.Performed(_, note, _)
        | Strike.Sounded(_, note)
        | Strike.Accented(_, note) -> hash (event.Part, note)
        | Strike.Beaten(_, level)
        | Strike.Struck(_, level) -> hash (event.Part, level)

    /// <summary>
    /// The part of its section that struck something, counted through all the sections.
    /// </summary>
    /// <param name="names">The names of the parts of each section.</param>
    /// <param name="event">The strike.</param>
    /// <returns>The number of the part.</returns>
    let private voiceOf names event =
        let children =
            event.Identity.Path
            |> List.choose (fun step ->
                match step with
                | Child index -> Some index
                | Round _ -> None)

        match names, children with
        | [ [ _ ] ], _ -> 0
        | _ :: _ :: _, section :: inner ->
            let before = names |> List.truncate section |> List.sumBy List.length

            match names |> List.tryItem section |> Option.map List.length, inner with
            | Some size, part :: _ when size > 1 -> before + part
            | _ -> before
        | _, first :: _ -> first
        | _, [] -> 0

    /// <summary>
    /// The passages of a bar.
    /// </summary>
    /// <param name="named">Gives the name of a part from its number.</param>
    /// <param name="tempo">The tempo in beats a minute.</param>
    /// <param name="number">The bar.</param>
    /// <param name="strikes">What is struck in it, each with the number of its part.</param>
    /// <returns>A passage for each instrument and one for each other part, those of each part that has a place and those of each volume apart.</returns>
    /// <remarks>An instrument that two parts play at one volume is one passage, for it phrases their notes together.</remarks>
    let private passagesOf named tempo number strikes =
        let apart voice event =
            match playerOf event with
            | Some musician -> Some musician, 0
            | None -> None, voice

        strikes
        |> List.groupBy (fun (_, (voice, event)) -> apart voice event, Manners.volume event, event |> Manners.placement |> Option.map (fun asked -> named voice, asked))
        |> List.map (fun ((_, volume, placed), found) ->
            let played = found |> List.map (snd >> snd)
            let rounds = played |> List.map roundOf |> List.distinct
            let struck = played |> List.map (Manners.unplaced >> asSecond rounds number)

            { Placed = placed
              Volume = volume
              Numbers = found |> List.map fst
              Passage =
                { Tempo = tempo
                  Struck = struck
                  Mark = struck |> List.fold (fun mark event -> 31 * mark + markOf event) (hash tempo) } })

    /// <summary>
    /// The samples that bars start at.
    /// </summary>
    /// <param name="rate">The samples a second.</param>
    /// <param name="tempo">The tempo in beats a minute.</param>
    /// <param name="bars">How many bars there are.</param>
    /// <returns>The sample of each bar and of the end, by Fonia's own rounding, or the faults.</returns>
    let private startsOf rate tempo bars =
        Tempo.ofBpm (tempo * 1.0<bpm>)
        |> Result.map TempoMap.constant
        |> Result.bind (fun map ->
            [ 0..bars ]
            |> List.map (Time.ofInt >> Time.ofBars >> Beats.ofRational >> Result.bind (TempoMap.samples map (rate * 1<Hz>)))
            |> List.foldBack (fun one rest -> Result.bind (fun starts -> one |> Result.map (fun start -> start :: starts)) rest)
            <| Ok [])
        |> Result.map Array.ofList
        |> Result.mapError (fun _ -> [ SongFault.TimeBeyondFloat ])

    /// <summary>
    /// A song cut into bars.
    /// </summary>
    /// <param name="names">The names of the parts of each section, by which a part is known again in another section or after an edit.</param>
    /// <param name="song">The song.</param>
    /// <returns>The bars, or every fault of the song.</returns>
    /// <remarks>A note belongs to the bar it begins in, and sounds for its whole length.</remarks>
    /// <example><code>[ [ [ A3; E4 ] |> Notes.on sound ] |> Bars.together 2&lt;bar&gt; ] |> Song.inOrder 126.0&lt;bpm&gt; |> Track.cut [ [ "melody" ] ]</code></example>
    let cut names song =
        match song with
        | Song.Faulty faults -> Error faults
        | Song.Made(tempo, pattern) ->
            match Pattern.extent pattern with
            | Empty -> Error [ SongFault.NothingSounds ]
            | Endless -> Error [ SongFault.SongEndless ]
            | Finite(Length.Duration total) ->
                let bars =
                    match barOf total with
                    | whole, true -> whole
                    | whole, false -> whole + 1

                Span.make Rational.zero total
                |> Result.mapError (SongFault.SpanRefused >> List.singleton)
                |> Result.map (fun window ->
                    let strikes =
                        Pattern.query (Seed 0UL) window pattern
                        |> List.filter (fun event -> Pattern.``|Onset|_|`` event |> Option.isSome)

                    let named voice = names |> List.concat |> List.tryItem voice |> Option.defaultValue (string voice)
                    let numbered = strikes |> List.map (fun event -> voiceOf names event, event)

                    { Speed = tempo
                      Count = bars
                      Pieces =
                        numbered
                        |> List.indexed
                        |> List.groupBy (snd >> snd >> onsetOf >> barOf >> fst)
                        |> List.map (fun (number, found) -> number, passagesOf named tempo number found)
                        |> Map.ofList
                      Onsets = numbered
                      Calls = numbered |> List.indexed |> List.groupBy (snd >> fst >> named) |> List.map (fun (name, found) -> name, Travel.ofStrikes tempo found) |> Map.ofList })

    /// <summary>
    /// Whether two songs strike the same notes at the same times, whatever they sound like.
    /// </summary>
    /// <param name="one">What is struck in one of them, each with the number of its part.</param>
    /// <param name="other">What is struck in the other.</param>
    /// <returns>True when they do, so that a strike of the one is the strike of that number in the other.</returns>
    /// <example><code>cutting.Onsets |> Track.alike cutting.Onsets</code></example>
    let alike one other =
        List.length one = List.length other
        && List.forall2 (fun (voice, event) (second, found) -> voice = second && event.Whole = found.Whole && event.Identity = found.Identity) one other

    /// <summary>
    /// The strikes of a song that are played at a volume.
    /// </summary>
    /// <param name="decibels">The volume.</param>
    /// <param name="cutting">The song.</param>
    /// <returns>Their numbers.</returns>
    /// <example><code>cutting |> Track.playedAt -7.0</code></example>
    let playedAt decibels cutting =
        cutting.Pieces
        |> Map.values
        |> Seq.concat
        |> Seq.filter (fun entry -> entry.Volume = decibels)
        |> Seq.collect _.Numbers
        |> Set.ofSeq

    /// <summary>
    /// The strikes of a song that stand still at a spot, those among them that a list of places brings there in turn.
    /// </summary>
    /// <param name="spot">The spot.</param>
    /// <param name="cutting">The song.</param>
    /// <returns>Their numbers.</returns>
    /// <example><code>cutting |> Track.standingAt Place.left</code></example>
    let standingAt spot cutting =
        cutting.Calls
        |> Map.values
        |> Seq.concat
        |> Seq.filter (fun call -> call.Aim.Voyage = Staying spot)
        |> Seq.map _.Rank
        |> Set.ofSeq

    /// <summary>
    /// The bars of a song at their samples.
    /// </summary>
    /// <param name="rate">The samples a second the output takes, as the system grants them.</param>
    /// <param name="cutting">The bars.</param>
    /// <returns>The track, or the fault.</returns>
    /// <example><code>cutting |> Track.timed 44100</code></example>
    let timed rate cutting =
        startsOf rate cutting.Speed cutting.Count
        |> Result.map (fun starts ->
            { Hertz = rate
              Pace = cutting.Speed
              Bars = cutting.Count
              Starts = starts
              Passages = cutting.Pieces
              Strikes = cutting.Onsets
              Travels = cutting.Calls })

    /// <summary>
    /// The passages of a bar with where each is heard from.
    /// </summary>
    /// <param name="number">The bar, the first being nought.</param>
    /// <param name="track">The track.</param>
    /// <returns>The passages. None, when nothing begins in the bar or there is no such bar.</returns>
    /// <example><code>track |> Track.entries 0</code></example>
    let entries number track =
        track.Passages |> Map.tryFind number |> Option.defaultValue []

    /// <summary>
    /// The first beat of a bar, counted from the start of the song.
    /// </summary>
    /// <param name="number">The bar, the first being nought.</param>
    /// <returns>The beat.</returns>
    /// <example><code>Track.beatOf 2</code></example>
    let beatOf number = number |> Time.ofInt |> Time.ofBars |> Time.toFloat |> Result.defaultValue 0.0

    /// <summary>
    /// The notes of a passage in a bar that have a place.
    /// </summary>
    /// <param name="number">The bar, the first being nought.</param>
    /// <param name="entry">The passage.</param>
    /// <param name="track">The track.</param>
    /// <returns>The notes. None, for a passage without a place.</returns>
    /// <example><code>track |> Track.entries 0 |> List.map (fun entry -> track |> Track.calls 0 entry)</code></example>
    let calls number entry track =
        let start = beatOf number

        match entry.Placed with
        | None -> []
        | Some(name, asked) ->
            track.Travels
            |> Map.tryFind name
            |> Option.defaultValue []
            |> List.filter (fun call -> call.Onset >= start && call.Onset < beatOf (number + 1) && call.Asked = asked)

    /// <summary>
    /// The ways the notes of a passage go in a bar.
    /// </summary>
    /// <param name="number">The bar, the first being nought.</param>
    /// <param name="entry">The passage.</param>
    /// <param name="track">The track.</param>
    /// <returns>The beat each note is struck at and its way. None, for a passage without a place.</returns>
    /// <example><code>track |> Track.entries 0 |> List.map (fun entry -> track |> Track.ways 0 entry)</code></example>
    let ways number entry track =
        track |> calls number entry |> List.map (fun call -> call.Struck, call.Way)

    /// <summary>
    /// A track that takes over from another at a bar line, so that each part goes on from where the one of its name was.
    /// </summary>
    /// <param name="old">The track that was heard.</param>
    /// <param name="left">The bar of it that is not heard any more.</param>
    /// <param name="entered">The bar of the new track that is heard instead.</param>
    /// <param name="track">The new track.</param>
    /// <returns>The new track.</returns>
    /// <example><code>track |> Track.takingOver old 4 4</code></example>
    let takingOver old left entered track =
        { track with
            Travels =
                track.Travels
                |> Map.map (fun name calls ->
                    calls |> Travel.takenOver (beatOf left) (beatOf entered) (old.Travels |> Map.tryFind name |> Option.defaultValue [])) }

    /// <summary>
    /// The passages of a bar.
    /// </summary>
    /// <param name="number">The bar, the first being nought.</param>
    /// <param name="track">The track.</param>
    /// <returns>The passages. None, when nothing begins in the bar or there is no such bar.</returns>
    /// <example><code>track |> Track.passages 0</code></example>
    let passages number track = track |> entries number |> List.map _.Passage

    /// <summary>
    /// The samples the first bar lasts.
    /// </summary>
    /// <param name="track">The track.</param>
    /// <returns>The samples.</returns>
    /// <example><code>track |> Track.bar</code></example>
    let bar track = track.Starts[1] - track.Starts[0]

    /// <summary>
    /// The sample at which a bar starts, or the song ends when the bar is the one after the last.
    /// </summary>
    /// <param name="number">The bar, the first being nought.</param>
    /// <param name="track">The track.</param>
    /// <returns>The sample, counted from the start of the song.</returns>
    /// <example><code>track |> Track.start 1</code></example>
    let start number track = track.Starts[number]
