namespace Fandango.Host

open System
open System.IO
open Fonia.Music
open Fandango.Kernel
open Fandango.Stage

/// <summary>
/// One line the child session prints while it sounds the arrangement.
/// </summary>
type Report =
    | Note of voice: int * begins: float * holding: float * key: int
    | Hit of voice: int * begins: float * holding: float
    | Placed of voice: int * from: float * until: float * way: Way
    | Ready of finished: int * pieces: int
    | Given of script: string
    | Began of tempo: float * rate: int * length: int
    | At of int64
    | Levels of peaks: float list
    | Voices of sounding: int
    | Reached of notes: int
    | Failed of string
    | Misread of character: int * token: string * reason: string
    | Ended
    | Quiet

/// <summary>
/// A name, or whatever else a list of the script holds, and where it is written.
/// </summary>
type Word =
    {
        /// The name. An element that is not a name keeps its text.
        Word: string
        /// The character of the script it starts at, from nought.
        Place: int
    }

/// <summary>
/// One section of a song as the script writes it.
/// </summary>
type Section =
    {
        /// The parts brought together.
        Together: Word list
        /// How many bars it is written to last, or nothing when that is not a plain number.
        Lasts: int option
        /// The character of the script it starts at, from nought.
        Bracket: int
        /// How many characters it takes.
        Size: int
        /// Where the running order names it, or nothing when it is written where it is played.
        Called: Word option
    }

module Submit =

    let private complaint = Text.RegularExpressions.Regex @"\((\d+),\d+\): error \w+: (.+)"

    let private libraries =
        [ "Fonia.Flow.dll"
          "Fonia.Units.dll"
          "Fonia.Primitives.dll"
          "Fonia.Music.dll"
          "Fonia.Synth.dll"
          "Fonia.Patch.dll"
          "Fonia.Surface.dll"
          "Fonia.Phrase.dll"
          "Fonia.Engine.dll"
          "Fonia.Device.dll"
          "Fonia.Output.dll"
          "Fonia.Place.dll"
          "Fonia.Play.dll"
          "Fonia.Wav.dll"
          "Fonia.Render.dll"
          "Fonia.Instruments.dll"
          "Fandango.Kernel.dll"
          "Fandango.Reading.dll"
          "Fandango.Written.dll"
          "Fandango.Lowering.dll"
          "Fandango.Stage.dll" ]

    let private prelude =
        [ "open Fonia"
          "open Fonia.Device"
          "open Fonia.Music"
          "open Fonia.Output"
          "open Fonia.Place"
          "open Fandango"
          "open Fandango.Kernel" ]
        |> String.concat "\n"

    /// <summary>
    /// The assemblies a script needs.
    /// </summary>
    /// <param name="directory">The folder the program is running from.</param>
    /// <returns>The full paths that are there.</returns>
    /// <example><code>Submit.assemblies "."</code></example>
    let assemblies directory =
        libraries
        |> List.map (fun name -> Path.Combine(directory, name))
        |> List.filter File.Exists

    /// <summary>
    /// The folder whose <c>global.json</c> pins the SDK, walking up from a folder.
    /// </summary>
    /// <param name="directory">The folder to start from.</param>
    /// <returns>The folder that holds <c>global.json</c>, or the folder given when none does.</returns>
    /// <example><code>Submit.root "."</code></example>
    let root directory =
        let rec climb dir =
            match File.Exists(Path.Combine(dir, "global.json")) with
            | true -> dir
            | false ->
                match Directory.GetParent dir with
                | null -> directory
                | parent -> climb parent.FullName

        climb directory

    let private bracketed = @"\[(?<held>(?>[^\[\]]+|(?<deep>\[)|(?<-deep>\]))*)(?(deep)(?!))\]"

    let private section =
        Text.RegularExpressions.Regex(
            @"(?:(?:\|\s*|\blet\s+)(?<label>\w+)[^\[\n]*?(?:->|=)\s*(?:let\b[^\n]*\n\s*)*)?" + bracketed + @"\s*\|>\s*Bars\.together(?:\s+(?<bars>\d{1,6})<bar>)?"
        )

    let private running =
        Text.RegularExpressions.Regex(bracketed + @"\s*(?:\|>\s*List\.map\s+\w+\s*)?\|>\s*Song\.inOrder")

    let private leading = Text.RegularExpressions.Regex @"^[A-Za-z_]\w*"

    let private element = Text.RegularExpressions.Regex @"[^;\n]*[^;\s]"

    /// <summary>
    /// What a list is written with.
    /// </summary>
    /// <param name="place">The character of the script it starts at, after its bracket.</param>
    /// <param name="held">What stands between its brackets.</param>
    /// <returns>Its elements, in order.</returns>
    let private listed place held =
        element.Matches held
        |> Seq.map (fun one ->
            let text = one.Value.TrimStart()

            { Word =
                match leading.Match text with
                | word when word.Success -> word.Value
                | _ -> text
              Place = place + one.Index + one.Length - text.Length })
        |> Seq.filter (fun one -> not (one.Word.StartsWith "|>"))
        |> List.ofSeq

    /// <summary>
    /// The sections of a song in the order it plays them, and where each is written.
    /// </summary>
    /// <param name="text">The arrangement.</param>
    /// <returns>The sections, one played twice being there twice. None, when the arrangement brings no parts together.</returns>
    /// <remarks>A section is written where it is played, or has a name or a case of its own that the running order names.</remarks>
    /// <example><code>Submit.staged "[ [ melody ] |&gt; Bars.together 1&lt;bar&gt; ] |&gt; Song.inOrder 120.0&lt;bpm&gt;"</code></example>
    let staged text =
        let written =
            section.Matches text
            |> Seq.map (fun found ->
                let held = found.Groups["held"]
                let opens = held.Index - 1

                found.Groups["label"].Value,
                { Together = held.Value |> listed held.Index
                  Lasts = found.Groups["bars"].Captures |> Seq.tryHead |> Option.map (fun bars -> int bars.Value)
                  Bracket = opens
                  Size = found.Index + found.Length - opens
                  Called = None })
            |> List.ofSeq

        let order =
            running.Matches text
            |> Seq.tryLast
            |> Option.map (fun found ->
                let held = found.Groups["held"]
                held.Value |> listed held.Index)
            |> Option.defaultValue []

        let known = Map.ofList written

        match order with
        | _ :: _ when order |> List.forall (fun name -> Map.containsKey name.Word known) ->
            order |> List.map (fun name -> { known[name.Word] with Called = Some name })
        | _ -> written |> List.map snd

    /// <summary>
    /// The names of the parts of every section, in the order the song plays the sections.
    /// </summary>
    /// <param name="text">The arrangement.</param>
    /// <returns>The sections. None, when the arrangement brings no parts together.</returns>
    /// <example><code>Submit.sections "[ [ melody ] |&gt; Bars.together 1&lt;bar&gt; ] |&gt; Song.inOrder 120.0&lt;bpm&gt;"</code></example>
    let sections text = staged text |> List.map (_.Together >> List.map _.Word)

    /// <summary>
    /// The names of the parts of every section, one section after another.
    /// </summary>
    /// <param name="text">The arrangement.</param>
    /// <returns>The names. None, when the arrangement names no section.</returns>
    /// <example><code>Submit.voices "[ [ melody; bassline ] |&gt; Bars.together 1&lt;bar&gt; ]"</code></example>
    let voices text = sections text |> List.concat

    /// <summary>
    /// The name a part is drawn under.
    /// </summary>
    /// <param name="names">The names of the section, in order.</param>
    /// <param name="index">The part's place in the section.</param>
    /// <returns>The name. One name covers every part of a section that was not stacked.</returns>
    /// <example><code>Submit.named [ "melody"; "bassline" ] 1</code></example>
    let named names index =
        match names with
        | [ one ] -> one
        | found when index >= 0 && index < List.length found -> found[index]
        | _ -> string (index + 1)

    let private filed = Text.RegularExpressions.Regex @"\|>\s*Song\.toWav\b.*$"

    let private packaged = Text.RegularExpressions.Regex "^\\s*#r\\s+\"nuget:\\s*Fandango\\b"

    let private block = Text.RegularExpressions.Regex(@"^let\s+(?<name>\w+)\s*=[^\n]*(?:\n(?:[ \t\])}|][^\n]*)?)*", Text.RegularExpressions.RegexOptions.Multiline)

    /// <summary>
    /// What sounds the song of an arrangement that does not say what is done with it.
    /// </summary>
    /// <param name="text">The arrangement.</param>
    /// <returns>The line to add: the song by its name, or whatever stands last.</returns>
    let private sounding text =
        let order = (string text).LastIndexOf "Song.inOrder"

        block.Matches text
        |> Seq.tryFindBack (fun found -> found.Index <= order && order < found.Index + found.Length)
        |> Option.map (fun found -> "\n" + found.Groups["name"].Value + " |> hearSong")
        |> Option.defaultValue "\n|> hearSong"

    /// <summary>
    /// The arrangement with its file written as something the child session sounds.
    /// </summary>
    /// <param name="text">The arrangement.</param>
    /// <returns>The arrangement. The song is sounded, in place of a write to a wave file when there is one, and the package is left out: the child session has it.</returns>
    /// <remarks>
    /// <c>Song.toWav</c> writes a file and returns nothing the player can sound. The child session sounds the song.
    /// </remarks>
    /// <example><code>Submit.directed "|&gt; Song.toWav \"tune.wav\""</code></example>
    let directed text =
        let _ = String.length text

        let rewritten =
            text.Replace("\r\n", "\n").Split '\n'
            |> Array.map (fun line ->
                match packaged.IsMatch line with
                | true -> ""
                | false -> filed.Replace(line, "|> hearSong"))
            |> String.concat "\n"

        match rewritten.Contains "|> hearSong", rewritten.Contains "Song.inOrder" with
        | true, _
        | false, false -> rewritten
        | false, true -> rewritten + sounding rewritten

    /// <summary>
    /// A path as a script can hold it, whichever way the system writes it.
    /// </summary>
    /// <param name="path">The path.</param>
    /// <returns>The path between quotation marks, its folders parted by slashes.</returns>
    let private quoted path = "\"" + String.map (fun sign -> if sign = '\\' then '/' else sign) path + "\""

    /// <summary>
    /// The line that gives a session an assembly.
    /// </summary>
    /// <param name="path">The assembly's full path.</param>
    /// <returns>The line.</returns>
    let private referred path = "#r " + quoted path

    /// <summary>
    /// What a child session is told when it is opened: its assemblies, and to warm itself before anything is asked of it.
    /// </summary>
    /// <param name="references">The assemblies, each a full path.</param>
    /// <returns>The lines.</returns>
    /// <remarks>Each assembly is a statement of its own: F# Interactive of .NET 11 waits for ever when it is given several in one.</remarks>
    /// <example><code>Submit.assemblies "." |> Submit.opening</code></example>
    let opening references =
        (references |> List.map (fun path -> referred path + ";;"))
        @ [ "Fandango.Stage.Stage.rehearse ();;"
            prelude
            "let lead = Synth.saw Port.pitch |> Filter.lowPassAt 2200.0<Hz> (Q 1.1) |> Synth.envelope { Envelope.pluck with Decay = 0.2<s> }"
            "let parts = [ \"c4 e4\" |> Notes.on lead; [ C4; E4 ] |> Notes.on Synths.tightBass |> Part.volume -6.0<dB> ]"
            "[ parts |> Bars.together 1<bar> ] |> Song.inOrder 120.0<bpm> |> ignore;;" ]
        |> String.concat "\n"

    /// <summary>
    /// What a child session is told to evaluate a script and to say on its error output that it has.
    /// </summary>
    /// <param name="number">The number it is to say, and to tell again when the song in the script begins to be heard.</param>
    /// <param name="path">The script's full path.</param>
    /// <returns>The lines.</returns>
    /// <remarks>A script that is loaded has names of its own: nothing an earlier one defined is seen by it.</remarks>
    /// <example><code>Submit.loading 1 "/tmp/song.fsx"</code></example>
    let loading number path =
        $"Fandango.Stage.Stage.call {number};;\n#load {quoted path};;\nSystem.Console.Error.WriteLine \"@@ DONE {number}\";;"

    /// <summary>
    /// What a child session is told once it is known how many voices this machine can sound.
    /// </summary>
    /// <param name="voices">The number.</param>
    /// <returns>The line.</returns>
    /// <example><code>Submit.carrying 420</code></example>
    let carrying voices = $"Fandango.Stage.Stage.carry {voices};;"

    /// <summary>
    /// A whole number, when the text is one.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>The number, or nothing when the text is not a whole number.</returns>
    let private whole text =
        let _ = String.length text

        try
            Some(int text)
        with
        | :? FormatException -> None
        | :? OverflowException -> None

    /// <summary>
    /// What a child session is told to load a script whose song is asked something and not played.
    /// </summary>
    /// <param name="number">The number of the script.</param>
    /// <param name="path">The file it was written to.</param>
    /// <returns>The lines.</returns>
    /// <example><code>Submit.consulting 2 "/tmp/song.fsx"</code></example>
    let consulting number path =
        $"System.Console.WriteLine \"@@ ASKED {number}\";;\n#load {quoted path};;\nSystem.Console.Error.WriteLine \"@@ DONE {number}\";;"

    /// <summary>
    /// What a child session is told to load a script whose song is prepared and not played.
    /// </summary>
    /// <param name="number">The number of the script.</param>
    /// <param name="path">The file it was written to.</param>
    /// <returns>The lines.</returns>
    /// <example><code>Submit.preparing 2 "/tmp/song.fsx"</code></example>
    let preparing number path =
        $"#load {quoted path};;\nSystem.Console.Error.WriteLine \"@@ DONE {number}\";;"

    /// <summary>
    /// What a child session is told to sound the song it was given to prepare.
    /// </summary>
    /// <param name="number">The number it is to tell when the song begins to be heard.</param>
    /// <returns>The lines.</returns>
    /// <example><code>Submit.starting 3</code></example>
    let starting number =
        $"Fandango.Stage.Stage.call {number};;\nFandango.Stage.Stage.start ();;"

    /// <summary>
    /// The number of the script whose song is asked something next.
    /// </summary>
    /// <param name="line">A line of a child session.</param>
    /// <returns>The number, or nothing when the line says something else.</returns>
    /// <example><code>Submit.consulted "@@ ASKED 2"</code></example>
    let consulted line =
        match (string line).Split ' ' with
        | [| "@@"; "ASKED"; number |] -> whole number
        | _ -> None

    /// <summary>
    /// What a child session is told when a volume or a place that is held is moved. The line is for the stage and never reaches the compiler, so it is heard while a script is being compiled.
    /// </summary>
    /// <param name="held">The volume or the spot.</param>
    /// <returns>The line, in thousandths.</returns>
    /// <example><code>Loudness -9.0&lt;dB&gt; |> Submit.moving</code></example>
    let moving held =
        match held with
        | Loudness decibels -> $"@@ FADE {int (round (1000.0 * float decibels))}"
        | Whereabouts spot -> "@@ PLACE" :: Spot.written spot |> String.concat " "

    /// <summary>
    /// The volume or the spot a line tells the stage.
    /// </summary>
    /// <param name="line">A line sent to the child session.</param>
    /// <returns>What is held, or nothing when the line is for the compiler.</returns>
    /// <example><code>Submit.moved "@@ FADE -9000"</code></example>
    let moved line =
        match (string line).Split ' ' |> List.ofArray with
        | [ "@@"; "FADE"; thousandths ] -> whole thousandths |> Option.map (fun thousandths -> Loudness(float thousandths / 1000.0 * 1.0<Fonia.dB>))
        | "@@" :: "PLACE" :: Voyage.Spotted(spot, []) -> Some(Whereabouts spot)
        | _ -> None

    let hushing = "Fandango.Stage.Stage.hush ();;"

    let settling = "Fandango.Stage.Stage.settle ();;"

    let forgetting = "Fandango.Stage.Stage.forget ();;"

    /// <summary>
    /// A script that hands its song to the stage.
    /// </summary>
    /// <param name="deed">What the stage is to do with the song, by the name of its function.</param>
    /// <param name="references">The assemblies, each a full path.</param>
    /// <param name="opens">The lines the arrangement needs above it.</param>
    /// <param name="text">The arrangement.</param>
    /// <returns>The script.</returns>
    let private handing deed references opens text =
        let head = references |> List.map referred |> String.concat "\n"
        let names = sections text |> List.map (List.map (String.map (fun sign -> if sign = '"' then '\'' else sign) >> quoted) >> String.concat "; " >> fun part -> $"[ {part} ]") |> String.concat "; "
        head + $"\nlet hearSong song = song |> Fandango.Stage.Stage.{deed} [ " + names + " ]\n" + ([ prelude ] @ opens |> String.concat "\n") + "\n" + directed text + "\n"

    /// <summary>
    /// The script a child session runs: the assemblies, the player, and the arrangement.
    /// </summary>
    /// <param name="references">The assemblies, each a full path.</param>
    /// <param name="opens">The lines the arrangement needs above it.</param>
    /// <param name="text">The arrangement.</param>
    /// <returns>The script.</returns>
    /// <remarks>The page does not evaluate the arrangement. The child session does.</remarks>
    /// <example><code>Submit.script [] [] "let melody = []"</code></example>
    let script references opens text = text |> handing "hear" references opens

    /// <summary>
    /// The script a child session runs to find the notes a volume or a place belongs to. Nothing of it is played.
    /// </summary>
    /// <param name="references">The assemblies, each a full path.</param>
    /// <param name="opens">The lines the arrangement needs above it.</param>
    /// <param name="text">The arrangement, with another one in its place.</param>
    /// <returns>The script.</returns>
    /// <example><code>Submit.reaching [] [] "let melody = []"</code></example>
    let reaching references opens text = text |> handing "reach" references opens

    /// <summary>
    /// The script a child session runs to prepare a song that may be played next.
    /// </summary>
    /// <param name="references">The assemblies, each a full path.</param>
    /// <param name="opens">The lines the arrangement needs above it.</param>
    /// <param name="text">The arrangement.</param>
    /// <returns>The script.</returns>
    /// <example><code>Submit.foreseeing [] [] "let melody = []"</code></example>
    let foreseeing references opens text = text |> handing "foresee" references opens

    /// <summary>
    /// A wide whole number, when the text is one.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>The number, or nothing when the text is not one.</returns>
    let private wide text =
        let _ = String.length text

        try
            Some(int64 text)
        with
        | :? FormatException -> None
        | :? OverflowException -> None

    /// <summary>
    /// One line the child session printed.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <returns>What the line said. A line the session did not say is quiet.</returns>
    /// <remarks>Beats and the tempo are millionths, so the line does not depend on a decimal mark.</remarks>
    /// <example><code>Submit.read "@@ NOTE 0 0 1000000 60"</code></example>
    let read line =
        let _ = String.length line

        match line.Split(' ', StringSplitOptions.RemoveEmptyEntries) |> Array.toList with
        | "@@" :: "NOTE" :: voice :: begins :: holding :: key :: _ ->
            match whole voice, wide begins, wide holding, whole key with
            | Some part, Some from, Some lasts, Some pitch -> Note(part, float from / 1000000.0, float lasts / 1000000.0, pitch)
            | _ -> Quiet
        | "@@" :: "HIT" :: voice :: begins :: holding :: _ ->
            match whole voice, wide begins, wide holding with
            | Some part, Some from, Some lasts -> Hit(part, float from / 1000000.0, float lasts / 1000000.0)
            | _ -> Quiet
        | "@@" :: "WAY" :: voice :: from :: until :: words ->
            match whole voice, wide from, wide until, Way.read words with
            | Some part, Some first, Some last, Some way -> Placed(part, float first / 1000000.0, float last / 1000000.0, way)
            | _ -> Quiet
        | "@@" :: "READY" :: finished :: pieces :: _ ->
            match whole finished, whole pieces with
            | Some done', Some all -> Ready(done', all)
            | _ -> Quiet
        | "@@" :: "PLAY" :: tempo :: rate :: length :: _ ->
            match whole tempo, whole rate, whole length with
            | Some pace, Some samples, Some frames -> Began(float pace / 1000000.0, samples, frames)
            | _ -> Quiet
        | "@@" :: "HEARD" :: frames :: _ ->
            match wide frames with
            | Some heard -> At heard
            | None -> Quiet
        | "@@" :: "LEVELS" :: peaks ->
            let read = peaks |> List.choose whole

            match List.length read = List.length peaks with
            | true -> Levels(read |> List.map (fun peak -> float peak / 100.0))
            | false -> Quiet
        | [ "@@"; "REACH"; notes ] -> whole notes |> Option.map Reached |> Option.defaultValue Quiet
        | [ "@@"; "VOICES"; sounding ] -> whole sounding |> Option.map Voices |> Option.defaultValue Quiet
        | "@@" :: "MISREAD" :: character :: token :: rest ->
            match whole character with
            | Some at -> Misread(at, token, String.concat " " rest)
            | None -> Failed(String.concat " " rest)
        | "@@" :: "FAULT" :: rest -> Failed(String.concat " " rest)
        | [ "@@"; "END" ] -> Ended
        | _ -> Quiet

    /// <summary>
    /// The number of the song that begins to be heard, when a line the child session printed tells it.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <returns>The number, or nothing when the line tells something else.</returns>
    /// <example><code>Submit.begun "@@ SONG 2"</code></example>
    let begun line =
        let _ = String.length line

        match line.Split(' ', StringSplitOptions.RemoveEmptyEntries) with
        | [| "@@"; "SONG"; number |] -> whole number
        | _ -> None

    /// <summary>
    /// The first mistake the compiler found, at the line the editor numbers.
    /// </summary>
    /// <param name="sent">The script that was sent.</param>
    /// <param name="text">The arrangement in it.</param>
    /// <param name="errors">What the child session wrote about its errors.</param>
    /// <returns>The sentence. What the child wrote, when it names no line.</returns>
    /// <example><code>"play.fsx(1,5): error FS0039: Not defined" |> Submit.mistake "x" "x"</code></example>
    let mistake sent text errors =
        let lines written = written |> String.filter ((=) '\n') |> String.length
        let before = lines sent - lines (directed text) - 1
        let found = complaint.Match errors

        match found.Success with
        | true -> "Line " + string (int found.Groups[1].Value - before) + ": " + found.Groups[2].Value.Trim()
        | false -> errors.Trim()
