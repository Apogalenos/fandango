namespace Fandango.Host

open System
open Fonia.Place
open Fandango.Scene

/// <summary>
/// What the window and the text version have open: the song, and what has been told about it.
/// </summary>
type Studio =
    {
        /// The name of the song.
        Song: string
        /// Whether it is sounding.
        Transport: Transport
        /// The tempo, in beats a minute. Nought, while it is not known.
        Tempo: float
        /// The frames a second of the device.
        Rate: int
        /// The frames the device has taken.
        Heard: int64
        /// The names the script gives its parts, in order.
        Named: string list
        /// The parts that have a lane, in order.
        Parts: string list
        /// What the parts strike.
        Strikes: Strike list
        /// What the script just sent will strike. It takes the place of the strikes shown when the song begins.
        Coming: Strike list
        /// The parts that have a place about the listener.
        Placed: Standing list
        /// The same of the script just sent.
        Finding: Standing list
        /// What there is to say.
        Said: string
        /// The script given to the player last.
        Tried: string
        /// Whether what there is to say is why that script was refused, with the character in its text and the letters of the word that could not be read, when it is about one.
        Refused: (int * string) option option
        /// The script the parts shown were written in.
        Script: string
        /// The script that was sent and has not begun.
        Sent: string
        /// When the script was last written in and not given to the player since, in seconds of the face's clock.
        Touched: float option
        /// The signs of the script and when they sound.
        Sung: Sung list
        /// The names in the sections of the script and when their parts sound.
        Cast: Sung list
        /// The sections of the script and when they are played.
        Stretches: Stretch list
        /// The output, or nothing while the system has not answered.
        Speakers: Output option
        /// When the song was opened, in seconds of the face's clock.
        Opened: float
        /// When the parts shown came, in seconds of the face's clock.
        Arrived: float
        /// How far the song's own seconds are ahead of the face's clock, once the device has told.
        Ahead: float option
        /// When the song stopped, and how far across the bars the playhead was.
        Left: (float * float) option
        /// How much of the song that was sent is ready to be heard, from nought to one.
        Ready: float
        /// The peaks of the channels in decibels as they were measured in the last seconds, each with its moment, the newest first.
        Peaks: (float * float list) list
        /// How many voices sound.
        Sounding: int
        /// How many voices this machine can sound, or nothing while that is not measured.
        Carried: int option
        /// The needle of the voices, on its spring.
        Needle: Spring
    }

module Studio =

    let private written = "Your song"

    let private pause = 0.5

    let private unheard = "Press Play to hear it."

    let opened =
        { Song = ""
          Transport = Stopped
          Tempo = 0.0
          Rate = 48000
          Heard = 0L
          Named = []
          Parts = []
          Strikes = []
          Coming = []
          Placed = []
          Finding = []
          Said = ""
          Tried = ""
          Refused = None
          Script = ""
          Sent = ""
          Touched = None
          Sung = []
          Cast = []
          Stretches = []
          Speakers = None
          Opened = 0.0
          Arrived = 0.0
          Ahead = None
          Left = None
          Ready = 0.0
          Peaks = []
          Sounding = 0
          Carried = None
          Needle = Motion.resting }

    /// <summary>
    /// The studio once a number of voices sounds, with the needle on its way there.
    /// </summary>
    /// <param name="now">The moment, in seconds of the face's clock.</param>
    /// <param name="sounding">The number.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The studio.</returns>
    let private weighed now sounding studio =
        let aim = studio.Carried |> Option.map (fun possible -> sounding |> Board.swung possible) |> Option.defaultValue 0.0

        { studio with
            Studio.Sounding = sounding
            Needle = studio.Needle |> Motion.drawn now aim }

    /// <summary>
    /// The studio with a sentence to say, or with an empty one to clear it.
    /// </summary>
    /// <param name="sentence">The sentence.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The studio.</returns>
    /// <example><code>Studio.opened |> Studio.says "No names."</code></example>
    let says sentence studio =
        { studio with
            Studio.Said = sentence
            Refused = None }

    /// <summary>
    /// The studio after the script was refused.
    /// </summary>
    /// <param name="word">The word that could not be read, with the character it stands at in its text, or nothing.</param>
    /// <param name="reason">Why.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The studio, which says why and on which line. What sounds goes on, and what was to begin does not.</returns>
    let private refused word reason studio =
        let line =
            word
            |> Option.bind (fun (character, token) -> token |> Follow.misread studio.Tried character)
            |> Option.map (fun place -> $"Line {1 + (studio.Tried |> Seq.truncate place |> Seq.filter ((=) '\n') |> Seq.length)}: ")
            |> Option.defaultValue ""

        { studio with
            Studio.Said = line + reason
            Refused = Some word
            Transport =
                match studio.Transport with
                | Starting
                | Stopped -> Stopped
                | Playing -> Playing }

    /// <summary>
    /// Where the word that was refused stands in the script as it is.
    /// </summary>
    /// <param name="script">The script as it is.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The first letter, from nought, and how many there are. Nothing, when no word was refused or it was changed.</returns>
    /// <example><code>Studio.opened |> Studio.wrong ""</code></example>
    let wrong script studio =
        studio.Refused
        |> Option.flatten
        |> Option.bind (fun (character, token) -> token |> Follow.misread script character |> Option.map (fun place -> place, String.length token))

    /// <summary>
    /// The studio after a strike of one part was told.
    /// </summary>
    /// <param name="voice">The part's place in the section.</param>
    /// <param name="begins">The beat it begins.</param>
    /// <param name="lasts">How long it lasts, in beats.</param>
    /// <param name="key">The key, or nothing.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The studio, the strike waiting for the song to begin.</returns>
    let private struck voice begins lasts key studio =
        let strike = { Part = Submit.named studio.Named voice; Begins = begins; Lasts = lasts; Key = key }
        { studio with Coming = strike :: studio.Coming }

    /// <summary>
    /// The studio showing what was waiting, with a lane for each part the script names and each part that strikes.
    /// </summary>
    /// <param name="studio">The studio.</param>
    /// <returns>The studio.</returns>
    let private landed studio =
        let parts = studio.Named @ (studio.Coming |> List.rev |> List.map _.Part) |> List.distinct

        { studio with
            Strikes = studio.Coming
            Coming = []
            Placed = studio.Finding
            Finding = []
            Parts = parts
            Script = studio.Sent
            Sung = Follow.sung studio.Sent parts studio.Coming
            Cast = Follow.cast studio.Sent studio.Coming
            Stretches = Follow.stretches studio.Sent }

    /// <summary>
    /// The beat the song has reached at a moment of the face's clock.
    /// </summary>
    /// <param name="now">The moment, in seconds.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The beat.</returns>
    /// <remarks>
    /// The device tells how far it is some twenty times a second. Between two tellings the clock carries the beat on, for a
    /// quarter of a second at the most, so a device that falls silent is not outrun.
    /// </remarks>
    /// <example><code>Studio.opened |> Studio.beat 0.0</code></example>
    let beat now studio =
        let heard = float studio.Heard / float studio.Rate

        let seconds =
            match studio.Transport, studio.Ahead with
            | Playing, Some ahead -> now + ahead |> max (heard - 0.25) |> min (heard + 0.25) |> max 0.0
            | Playing, None
            | Starting, _
            | Stopped, _ -> heard

        seconds * studio.Tempo / 60.0

    /// <summary>
    /// The studio once it is known how many voices this machine can sound.
    /// </summary>
    /// <param name="now">The moment, in seconds of the face's clock.</param>
    /// <param name="voices">The number.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The studio. It keeps the number whatever song is opened.</returns>
    /// <example><code>Studio.opened |> Studio.carrying 0.0 256</code></example>
    let carrying now voices studio =
        { studio with Carried = Some voices } |> weighed now studio.Sounding

    /// <summary>
    /// The studio once the system has said what the sound goes to.
    /// </summary>
    /// <param name="output">The output.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The studio.</returns>
    /// <example><code>Studio.opened |> Studio.through (Loudspeakers.ofThisSystem ())</code></example>
    let through output studio =
        { studio with
            Studio.Speakers = Some output }

    /// <summary>
    /// How loud each channel is at a moment.
    /// </summary>
    /// <param name="now">The moment, in seconds of the face's clock.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The loudness of every channel. Between two measures the share moves from the one to the other.</returns>
    let private loud now studio =
        match studio.Peaks with
        | [] -> []
        | (at, latest) :: before ->
            let earlier = before |> List.filter (fun (measured, _) -> at - measured < 1.0)

            latest
            |> List.mapi (fun channel peak ->
                let before = earlier |> List.choose (snd >> List.tryItem channel)
                let from = before |> List.tryHead |> Option.defaultValue peak |> Board.share
                let gone = (now - at) / 0.05 |> max 0.0 |> min 1.0

                let share = from + gone * (Board.share peak - from)

                { Share = share
                  Held =
                    studio.Peaks
                    |> List.choose (fun (measured, levels) -> levels |> List.tryItem channel |> Option.map (Board.share >> Board.fallen (now - measured)))
                    |> List.fold max share
                  Peak = before |> List.fold max peak })

    /// <summary>
    /// What a face draws of the studio at a moment.
    /// </summary>
    /// <param name="now">The moment, in seconds of the face's clock.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The board.</returns>
    /// <example><code>Studio.opened |> Studio.board 0.0</code></example>
    let board now studio =
        studio
        |> beat now
        |> Board.at
            { Title = studio.Song
              State = studio.Transport
              Speed = studio.Tempo
              Speakers = studio.Speakers
              Message = studio.Said
              Parts = studio.Parts
              Strikes = studio.Strikes
              Sung = studio.Sung @ studio.Cast
              Stretches = studio.Stretches
              Placed = studio.Placed
              Age = now - studio.Arrived
              Since = now - studio.Opened
              Readied = studio.Ready
              Measured = loud now studio
              Counted =
                { Sounding = studio.Sounding
                  Possible = studio.Carried
                  Swing = studio.Needle |> Motion.sprung now |> fst |> max 0.0 |> min 1.0 }
              Return =
                match studio.Left with
                | None -> 0.0
                | Some(left, head) -> head * (1.0 - Motion.eased left 0.45 now) }

    /// <summary>
    /// Whether a song sounds, so that the next one to begin is a change to it: a face then leaves the script where the person is writing.
    /// </summary>
    /// <param name="studio">The studio.</param>
    /// <returns>Whether one does.</returns>
    /// <example><code>Studio.opened |> Studio.sounding</code></example>
    let sounding studio =
        match studio.Transport with
        | Playing -> true
        | Starting
        | Stopped -> false

    /// <summary>
    /// The studio once the person has written in the script.
    /// </summary>
    /// <param name="now">The moment, in seconds of the face's clock.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The studio.</returns>
    /// <example><code>Studio.opened |> Studio.touched 0.0</code></example>
    let touched now studio = { studio with Touched = Some now }

    /// <summary>
    /// Whether what the person wrote is to be given to the player by itself: a song sounds, and nothing was written for half a second.
    /// </summary>
    /// <param name="now">The moment, in seconds of the face's clock.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>Whether it is.</returns>
    /// <remarks>What is written before a song is heard is given once it is. Nothing is given while nothing sounds.</remarks>
    /// <example><code>Studio.opened |> Studio.due 0.0</code></example>
    let due now studio =
        sounding studio && studio.Touched |> Option.exists (fun written -> now - written >= pause)

    /// <summary>
    /// Whether anything on the board moves at a moment, so that a face knows when it may rest.
    /// </summary>
    /// <param name="now">The moment, in seconds of the face's clock.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>Whether it does.</returns>
    /// <example><code>Studio.opened |> Studio.moving 0.0</code></example>
    let moving now studio =
        match studio.Transport with
        | Playing
        | Starting -> true
        | Stopped ->
            now - max studio.Opened studio.Arrived < 2.0
            || now - studio.Needle.Since < 1.0
            || studio.Left |> Option.exists (fun (left, _) -> now - left < 0.6)

    /// <summary>
    /// The studio after one thing the player told.
    /// </summary>
    /// <param name="now">The moment it is heard, in seconds of the face's clock.</param>
    /// <param name="report">What it told.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The studio.</returns>
    /// <example><code>Studio.opened |> Studio.told 0.0 (Report.Hit(0, 0.0, 1.0))</code></example>
    let told now report studio =
        match report with
        | Report.Note(voice, begins, lasts, key) -> studio |> struck voice begins lasts (Some key)
        | Report.Hit(voice, begins, lasts) -> studio |> struck voice begins lasts None
        | Report.Placed(voice, from, until, way) ->
            let placed =
                { Who = Submit.named studio.Named voice
                  FirstBeat = from
                  LastBeat = until
                  Way = way }

            { studio with Finding = placed :: studio.Finding }
        | Report.Ready(finished, pieces) ->
            { studio with
                Ready = 0.1 + 0.85 * float finished / float (max 1 pieces) |> min 0.95 |> max studio.Ready }
        | Report.Given script ->
            { studio with
                Named = Submit.voices script
                Sent = script
                Coming = []
                Finding = [] }
        | Report.Began(tempo, rate, _) ->
            let named = studio.Parts
            let begun = landed studio

            let started =
                match studio.Transport with
                | Playing -> begun
                | Starting
                | Stopped -> { begun with Peaks = []; Heard = 0L; Ahead = None; Left = None }

            { started with
                Transport = Playing
                Tempo = tempo
                Rate = rate
                Arrived =
                    match begun.Parts = named with
                    | true -> studio.Arrived
                    | false -> now }
        | Report.At heard ->
            let told = float heard / float studio.Rate - now

            { studio with
                Heard = heard
                Ahead =
                    match studio.Ahead with
                    | Some ahead when abs (told - ahead) < 0.25 -> Some(ahead + 0.1 * (told - ahead))
                    | Some _
                    | None -> Some told }
        | Report.Levels peaks ->
            { studio with
                Peaks = (now, peaks) :: (studio.Peaks |> List.filter (fun (at, _) -> now - at < 2.5)) }
        | Report.Voices sounding -> studio |> weighed now sounding
        | Report.Reached _ -> studio
        | Report.Failed reason -> studio |> refused None reason
        | Report.Misread(character, token, reason) -> studio |> refused (Some(character, token)) reason
        | Report.Ended ->
            { weighed now 0 studio with
                Transport = Stopped
                Coming = []
                Finding = []
                Heard = 0L
                Ahead = None
                Left =
                    match studio.Transport with
                    | Playing -> Some(now, (board now studio).Head)
                    | Starting
                    | Stopped -> studio.Left }
        | Report.Quiet -> studio

    let private examples =
        Desk.samples
        |> List.map (fun sheet ->
            sheet,
            lazy
                (Hearing.told sheet.Title
                 |> Option.map (fun (tempo, reports) ->
                     let begun =
                         { opened with
                             Named = Submit.voices sheet.Text
                             Sent = sheet.Text
                             Tempo = tempo }

                     reports |> List.fold (fun held report -> held |> told 0.0 report) begun |> landed)))
        |> Map.ofList

    /// <summary>
    /// Reads the notes of every example song, so that none is waited for when it is chosen.
    /// </summary>
    /// <remarks>They are read once. A face asks for this away from what it draws with.</remarks>
    /// <example><code>Studio.rehearsed ()</code></example>
    let rehearsed () =
        examples |> Map.iter (fun _ notes -> notes.Force() |> ignore)

    /// <summary>
    /// The studio with another song open: one of the examples with its notes, or any other script with a lane for each part.
    /// </summary>
    /// <param name="now">The moment, in seconds.</param>
    /// <param name="sheet">The song. Its name is empty for a new one.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The studio, with nothing sounding. The notes of a script that is no example are known once it plays.</returns>
    /// <example><code>Studio.opened |> Studio.shown 0.0 (List.head Desk.samples)</code></example>
    let shown now sheet studio =
        let begun =
            { opened with
                Speakers = studio.Speakers
                Carried = studio.Carried
                Needle = studio.Needle |> Motion.drawn now 0.0
                Song = sheet.Title
                Named = Submit.voices sheet.Text
                Sent = sheet.Text
                Opened = now
                Arrived = now }

        let known = examples |> Map.tryFind sheet |> Option.bind _.Force()

        match known, String.IsNullOrWhiteSpace sheet.Text with
        | Some rehearsed, _ ->
            { rehearsed with
                Speakers = studio.Speakers
                Carried = studio.Carried
                Needle = studio.Needle |> Motion.drawn now 0.0
                Song = sheet.Title
                Opened = now
                Arrived = now }
        | None, true -> begun
        | None, false -> { begun with Said = unheard } |> landed

    /// <summary>
    /// An example song opened by its name.
    /// </summary>
    /// <param name="now">The moment, in seconds.</param>
    /// <param name="title">The name of the song.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The studio. The same one, when there is no such song.</returns>
    /// <example><code>Studio.opened |> Studio.chosen 0.0 "Magnet Weather"</code></example>
    let chosen now title studio =
        match Desk.samples |> List.tryFind (fun sample -> sample.Title = title) with
        | None -> studio
        | Some sheet -> studio |> shown now sheet

    /// <summary>
    /// The studio once a script has been sent to be played, before any of it is heard.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="studio">The studio.</param>
    /// <returns>The studio. The parts shown stay until the new ones begin, or for good when the script is refused. A song that sounds goes on, and the playhead with it, until the new one takes its place.</returns>
    /// <example><code>Studio.opened |> Studio.sent "[ [ kick ] |> Bars.together 1&lt;bar&gt; ]"</code></example>
    let sent text studio =
        let given =
            { studio with
                Song =
                    match studio.Song with
                    | "" -> written
                    | song -> song
                Touched = None
                Tried = text
                Refused = None
                Said = "" }

        let awaited studio = { studio with Named = Submit.voices text; Sent = text }

        match studio.Transport with
        | Playing ->
            match studio.Coming with
            | [] -> awaited given
            | _ :: _ -> given
        | Starting
        | Stopped ->
            { awaited given with
                Transport = Starting
                Coming = []
                Finding = []
                Ready = 0.0
                Heard = 0L
                Ahead = None
                Left = None }
