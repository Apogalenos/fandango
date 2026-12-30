module Fandango.Host.Tests.SubmitTests

open System
open System.Diagnostics
open System.IO
open System.Threading.Tasks
open Xunit
open Fandango.Kernel
open Fandango.Host
open Fandango.Scene
open Fandango.Stage

/// <summary>
/// Play sounds the arrangement that is written, not the wave file the text would write.
/// </summary>
[<Fact>]
let ``the arrangement is sounded instead of written to a wave file`` () =
    let text = "let melody = \"c4 e4\" |> Notes.on lead\n|> Song.inOrder 100.0<bpm>\n|> Song.toWav \"tune.wav\"\n"
    let sent = Submit.directed text

    Assert.Contains("\"c4 e4\"", sent)
    Assert.Contains("|> hearSong", sent)
    Assert.DoesNotContain("Song.toWav", sent)

/// <summary>
/// The parts of a section keep the names and the order they are written in.
/// </summary>
[<Fact>]
let ``a section keeps the names of its parts`` () =
    let text = "[ [ melody; bassline; colour ] |> Bars.together 16<bar> ]"

    Assert.Equal<string list>([ "melody"; "bassline"; "colour" ], Submit.voices text)
    Assert.Equal("bassline", Submit.named (Submit.voices text) 1)
    Assert.Equal("melody", Submit.named [ "melody" ] 2)

/// <summary>
/// Sections named in the running order are listed as the song plays them, whether a function makes them or they are written in place.
/// </summary>
[<Fact>]
let ``the sections are named in the order they are played`` () =
    let made =
        "let arrange moment =\n    match moment with\n    | Quiet -> [ low; acid (Flow.rise 1.0<Hz> 2.0<Hz> 1<bar>) ] |> Bars.together 1<bar>\n"
        + "    | Loud ->\n        let wave = 1\n        [ kick\n          melody |> Part.shift 0.5<beat> ]\n        |> Bars.together 1<bar>\n\n"
        + "let song = [ Loud; Quiet; Loud ] |> List.map arrange |> Song.inOrder 120.0<bpm>"

    let named = "let first = [ a; b ] |> Bars.together 1<bar>\nlet second = [ c ] |> Bars.together 1<bar>\n[ second; first ] |> Song.inOrder 120.0<bpm>"
    let inPlace = "[ [ a; b ] |> Bars.together 1<bar>\n  [ c ] |> Bars.together 1<bar> ]\n|> Song.inOrder 120.0<bpm>"
    let loud, quiet = [ "kick"; "melody" ], [ "low"; "acid" ]
    Assert.Equal<string list list>([ loud; quiet; loud ], Submit.sections made)
    Assert.Equal<string list list>([ [ "c" ]; [ "a"; "b" ] ], Submit.sections named)
    Assert.Equal<string list list>([ [ "a"; "b" ]; [ "c" ] ], Submit.sections inPlace)
    Assert.Empty(Submit.sections "let a = [ 1; 2 ]")

/// <summary>
/// A song kept as a script plays as it is: its package is left out and its file is sounded, and its lines keep their numbers.
/// </summary>
[<Fact>]
let ``a script that names its package is sounded without it`` () =
    let text = "#r \"nuget: Fandango, 0.4.0\"\nopen Fandango\nsong |> Song.toWav \"song.wav\""
    Assert.Equal("\nopen Fandango\nsong |> hearSong", Submit.directed text)

/// <summary>
/// A song that says nothing about sounding is sounded by its name, and one written without a name as it stands.
/// </summary>
[<Fact>]
let ``a song needs no last line to be sounded`` () =
    let named = "let song =\n    [ a ]\n    |> Song.inOrder 120.0<bpm>\n"
    let bare = "let a = 1\n[ a ]\n|> Song.inOrder 120.0<bpm>"
    Assert.Equal(named + "\nsong |> hearSong", Submit.directed named)
    Assert.Equal(bare + "\n|> hearSong", Submit.directed bare)

    for _, score in Desk.songs do
        Assert.EndsWith("\nsong |> hearSong", Submit.directed score.Body)

/// <summary>
/// The songs a person keeps are offered by name after the examples, and no folder means no songs.
/// </summary>
[<Fact>]
let ``a person's own songs are found in their folder`` () =
    let root = Directory.CreateTempSubdirectory "fandango-shelf"
    Assert.Empty(Shelf.own root.FullName)
    let kept = Directory.CreateDirectory(Path.Combine(root.FullName, "songs", "private"))
    File.WriteAllText(Path.Combine(kept.FullName, "my-own-song.fsx"), "let a = 1")
    Assert.Equal<(string * Score) list>([ "My Own Song", { Opens = []; Body = "let a = 1" } ], Shelf.own root.FullName)
    root.Delete true

/// <summary>
/// A line the child session prints is the note it sounded.
/// </summary>
[<Fact>]
let ``a printed note is the note that sounded`` () =
    match Submit.read "@@ NOTE 0 0 1000000 60" with
    | Note(0, 0.0, 1.0, 60) -> Assert.Equal(60, 60)
    | _ -> Assert.Equal("note", "other")

/// <summary>
/// The songs are compiled by this program, in another run of it, so that no .NET has to be installed.
/// </summary>
[<Fact>]
let ``songs are compiled by the program itself`` () =
    let info = AppContext.BaseDirectory |> Compiler.started
    let program, before = AppContext.BaseDirectory |> Machine.again Environment.ProcessPath
    Assert.Equal(program, info.FileName)
    Assert.Equal<string list>(before @ [ Compiler.asked ], info.ArgumentList |> List.ofSeq)
    Assert.True(File.Exists(Path.Combine(AppContext.BaseDirectory, "FSharp.Compiler.Service.dll")))

/// <summary>
/// F# Interactive of .NET 11 waits for ever when it is given several assemblies in one statement, so each is one.
/// </summary>
[<Fact>]
let ``a session is given each assembly by itself`` () =
    let lines = (Submit.opening [ "/one.dll"; "/two.dll" ]).Split '\n' |> List.ofArray |> List.filter _.StartsWith("#r")
    Assert.Equal(2, List.length lines)
    Assert.All(lines, fun line -> Assert.EndsWith(";;", line))

/// <summary>
/// A program published as one file starts itself, since no other runtime can run its assembly; run by dotnet, it is started by dotnet.
/// </summary>
[<Fact>]
let ``a published program starts itself again`` () =
    Assert.Equal(("/apps/Fandango.Host.exe", []), Machine.again "/apps/Fandango.Host.exe" "/unpacked")
    Assert.Equal(("dotnet", [ Path.Combine("/built", "Fandango.Host.dll") ]), Machine.again "/usr/bin/dotnet" "/built")

/// <summary>
/// The notes a child session sounds when it is given a song, fed as the player feeds it.
/// </summary>
/// <param name="file">The name of the script the session is given, one to each test.</param>
/// <param name="opens">The lines the song needs above it.</param>
/// <param name="text">The song.</param>
/// <param name="last">Whether a line is the last that is waited for.</param>
/// <returns>Whether that line came in time, the numbers of the notes, and what the session complained of.</returns>
let private soundedBy file opens text last =
    let directory = AppContext.BaseDirectory
    let path = Path.Combine(Path.GetTempPath(), $"{Environment.ProcessId}-{file}")
    File.WriteAllText(path, Submit.script (Submit.assemblies directory) opens text)

    let info = directory |> Compiler.started
    info.Environment["FONIA_DEVICE"] <- "simulated:48000"
    let proc = Process.Start info
    let errors = proc.StandardError.ReadToEndAsync()
    proc.StandardInput.WriteLine(Submit.assemblies directory |> Submit.opening)
    proc.StandardInput.WriteLine(path |> Submit.loading 1)
    proc.StandardInput.Flush()

    let read =
        Task.Run(fun () ->
            let rec lines collected =
                match proc.StandardOutput.ReadLine() with
                | null -> collected
                | line when last line -> line :: collected
                | line -> lines (line :: collected)

            lines [])

    let finished = read.Wait(TimeSpan.FromSeconds 45.0)

    match proc.HasExited with
    | true -> ()
    | false ->
        try
            proc.Kill true
        with :? InvalidOperationException ->
            ()

    let said = match finished with true -> read.Result | false -> []

    let keys =
        said
        |> List.choose (fun line ->
            match Submit.read line with
            | Note(_, _, _, key) -> Some key
            | _ -> None)

    let complained =
        match errors.Wait(TimeSpan.FromSeconds 5.0) with
        | true -> errors.Result
        | false -> ""

    try
        File.Delete path
    with
    | :? IOException -> ()
    | :? UnauthorizedAccessException -> ()

    finished, keys, complained

/// <summary>
/// Whether a line says that a song begins to be heard.
/// </summary>
/// <param name="line">The line.</param>
/// <returns>Whether it does.</returns>
let private begins line =
    match Submit.read line with
    | Report.Began _ -> true
    | Report.Note _
    | Report.Hit _
    | Report.At _
    | Report.Levels _
    | Report.Voices _
    | Report.Reached _
    | Report.Ready _
    | Report.Given _
    | Report.Placed _
    | Report.Failed _
    | Report.Misread _
    | Report.Ended
    | Report.Quiet -> false

/// <summary>
/// An edited note, evaluated by a child session, is the note that session sounds.
/// </summary>
[<Fact>]
let ``an edited note is what the child session sounds`` () =
    let text =
        "let lead = Synth.saw Port.pitch |> Filter.lowPassAt 2200.0<Hz> (Q 1.1) |> Synth.envelope { Envelope.pluck with Decay = 0.22<s>; Release = 0.08<s> } |> Synth.level 0.2\n"
        + "let melody = \"c4 e4\" |> Notes.on lead\n"
        + "[ [ melody ] |> Bars.together 1<bar> ]\n"
        + "|> Song.inOrder 100.0<bpm>\n"
        + "|> Song.toWav \"tune.wav\"\n"

    let finished, keys, complained = soundedBy "fandango-submit-test.fsx" [] text begins
    Assert.True(finished && List.contains 60 keys, complained)

/// <summary>
/// Notes written for an instrument reach the child session, which has the instruments to play them on.
/// </summary>
[<Fact>]
let ``notes on an instrument are what the child session sounds`` () =
    let text =
        "[ [ \"a2 e3\" |> Notes.on Synths.tightBass ] |> Bars.together 1<bar> ]\n"
        + "|> Song.inOrder 100.0<bpm>\n"
        + "|> Song.toWav \"tune.wav\"\n"

    let finished, keys, complained = soundedBy "fandango-submit-instrument.fsx" [] text begins
    Assert.True(finished && List.contains 45 keys && List.contains 52 keys, complained)

/// <summary>
/// A session is told nothing it cannot read, neither when it is opened nor with a song that is right: it would be told to the person as a mistake of theirs.
/// </summary>
[<Fact>]
let ``a child session opens and sounds a song without a complaint`` () =
    let text = "[ [ [ A3 ] |> Notes.on Synths.tightBass ] |> Bars.together 1<bar> ] |> Song.inOrder 100.0<bpm>\n"
    let finished, _, complained = begins |> soundedBy "fandango-submit-opened.fsx" [] text
    Assert.Equal((true, "@@ DONE 1"), (finished, complained.Trim()))

/// <summary>
/// A sample song, durations and all, is what the child session sounds.
/// </summary>
[<Fact>]
let ``a sample song is what the child session sounds`` () =
    let { Opens = opens; Body = text } = Desk.songs |> Map.ofList |> Map.find "Magnet Weather"
    let finished, keys, complained = begins |> soundedBy "fandango-submit-tune.fsx" opens text
    Assert.True(finished && List.contains 64 keys, complained)

/// <summary>
/// A mistake is told at the line the editor numbers, not at the line of the script that was sent.
/// </summary>
[<Fact>]
let ``a mistake is told at the line the editor shows`` () =
    let text = "let melody = 1\nlet wrong = nowhere\n"
    let sent = Submit.script [ "one.dll"; "two.dll" ] [ "open Fonia.Patch"; "open Fandango.Tracker" ] text
    let line = (sent.Split '\n' |> Array.findIndex (fun written -> written = "let wrong = nowhere")) + 1
    let told = $"/tmp/play.fsx({line},13): error FS0039: The value 'nowhere' is not defined.\n" |> Submit.mistake sent text
    Assert.Equal("Line 2: The value 'nowhere' is not defined.", told)
    Assert.Equal("stopped", "stopped\n" |> Submit.mistake sent text)

/// <summary>
/// The child session tells how many of the pieces of a song are ready.
/// </summary>
[<Fact>]
let ``a child session tells how much of a song is ready`` () =
    Assert.Equal(Report.Ready(3, 12), Submit.read "@@ READY 3 12")
    Assert.Equal(Report.Quiet, Submit.read "@@ READY three")

/// <summary>
/// The voices this machine can sound are found by another run of this program, which prints them and ends.
/// </summary>
[<Fact>]
let ``the possible voices are found in a process of their own`` () =
    match Machine.measured () |> Async.RunSynchronously with
    | Some voices -> Assert.True(voices > 1, $"{voices}")
    | None -> Assert.Fail "no number was told"

/// <summary>
/// Nothing goes on sounding once Fandango is left.
/// </summary>
[<Fact>]
let ``closing the player ends the session that sounds the song`` () =
    let heard = Threading.Tasks.TaskCompletionSource<int64>()

    let player =
        Player.inChildSession (fun report ->
            match report with
            | Report.At number -> heard.TrySetResult number |> ignore
            | Report.Note _
            | Report.Hit _
            | Report.Levels _
            | Report.Voices _
            | Report.Reached _
            | Report.Ready _
            | Report.Given _
            | Report.Placed _
            | Report.Began _
            | Report.Failed _
            | Report.Misread _
            | Report.Ended
            | Report.Quiet -> ())

    player.Play
        { Opens = []
          Body = "System.Console.WriteLine(\"@@ HEARD \" + string System.Environment.ProcessId)\nSystem.Threading.Thread.Sleep 60000\n[] |> Song.inOrder 120.0<bpm>" }

    Assert.True(heard.Task.Wait 40000)
    use session = heard.Task.Result |> int |> Diagnostics.Process.GetProcessById
    player.Close()
    Assert.True(session.WaitForExit 5000)

/// <summary>
/// A session that is busy when the sound is stopped is left, and the next song is given to another: its mistake is told at its line, and then that nothing sounds.
/// </summary>
[<Fact>]
let ``a player stopped while it reads a script reads the next one`` () =
    let told = new Collections.Concurrent.BlockingCollection<Report>()
    let deadline = new Threading.CancellationTokenSource(TimeSpan.FromSeconds 40.0)
    let player = Player.inChildSession told.Add

    let rec until wanted =
        match told.Take deadline.Token with
        | report when wanted report -> report
        | _ -> until wanted

    player.Play
        { Opens = []
          Body = "System.Console.WriteLine \"@@ HEARD 7\"\nSystem.Threading.Thread.Sleep 60000\n[] |> Song.inOrder 120.0<bpm>" }

    until ((=) (Report.At 7L)) |> ignore
    player.Stop()
    player.Play { Opens = []; Body = "let one = 1\nlet wrong = qqqzzzqqq\n" }
    let failed = until (fun report -> match report with Report.Failed _ -> true | _ -> false)
    until ((=) Report.Ended) |> ignore
    player.Close()
    Assert.Equal(Report.Failed "Line 2: The value or constructor 'qqqzzzqqq' is not defined.", failed)

/// <summary>
/// A note that cannot be read is told by the real session with the note, where it stands and what was meant, and then that nothing sounds.
/// </summary>
[<Fact>]
let ``a player tells which note it could not read`` () =
    let told = new Collections.Concurrent.BlockingCollection<Report>()
    let deadline = new Threading.CancellationTokenSource(TimeSpan.FromSeconds 40.0)
    let player = Player.inChildSession told.Add
    player.Play { Opens = []; Body = "let tune = \"a4 f#5\" |> Notes.on Synths.tightBass\n[ [ tune ] |> Bars.together 1<bar> ] |> Song.inOrder 120.0<bpm>" }

    let rec until found =
        match told.Take deadline.Token with
        | Report.Ended -> found
        | Report.Misread(character, token, reason) -> until ((character, token, reason.Contains "did you mean fs5?") :: found)
        | _ -> until found

    let found = until []
    player.Close()
    Assert.Equal<(int * string * bool) list>([ 4, "f#5", true ], found)

/// <summary>
/// A song that was prepared is evaluated once, whether it is played while that goes on or after it, and what is wrong with it is told only when it is played.
/// </summary>
[<Fact>]
let ``a song that was prepared is played without being read again`` () =
    let told = new Collections.Concurrent.BlockingCollection<Report>()
    let deadline = new Threading.CancellationTokenSource(TimeSpan.FromSeconds 40.0)
    let player = Player.inChildSession told.Add
    let score = { Opens = []; Body = "System.Console.WriteLine \"@@ HEARD 7\"\nlet tune = \"a4 f#5\" |> Notes.on Synths.tightBass\n[ [ tune ] |> Bars.together 1<bar> ] |> Song.inOrder 120.0<bpm>" }
    player.Carry 256
    player.Prepare(Some score)

    let rec until found =
        match told.Take deadline.Token with
        | Report.Ended -> List.rev found
        | Report.At heard -> until (string heard :: found)
        | Report.Misread(_, token, _) -> until (token :: found)
        | _ -> until found

    player.Play score
    let first = until []
    player.Play score
    let again = until []
    player.Close()
    Assert.Equal<string list>([ "7"; "f#5" ], first)
    Assert.Equal<string list>([ "f#5" ], again)

/// <summary>
/// The levels a child session tells are decibels, one to a channel, and a damaged line tells none.
/// </summary>
[<Fact>]
let ``a child session tells the level of every channel`` () =
    Assert.Equal(Report.Levels [ -12.34; -120.0; 1.5 ], Submit.read "@@ LEVELS -1234 -12000 150")
    Assert.Equal(Report.Quiet, Submit.read "@@ LEVELS -1234 loud")

/// <summary>
/// The child session numbers the song that begins to be heard, and nothing else it prints is taken for a number.
/// </summary>
[<Fact>]
let ``a child session says which song begins to be heard`` () =
    Assert.Equal(Some 12, Submit.begun "@@ SONG 12")
    Assert.All([ "@@ SONG"; "@@ SONG twelve"; "@@ SONG 1 2"; "@@ HEARD 12"; "SONG 12"; "" ], fun line -> Assert.Equal(None, Submit.begun line))
    Assert.Equal(Report.Quiet, Submit.read "@@ SONG 12")

/// <summary>
/// A script with a mistake is sent after a good one. The song that is heard is told with its own script, not with the one sent last.
/// </summary>
[<Fact>]
let ``the script told is the one that is heard`` () =
    let told = new Collections.Concurrent.BlockingCollection<Report>()
    let deadline = new Threading.CancellationTokenSource(TimeSpan.FromSeconds 40.0)
    let player = Player.inChildSession told.Add
    let good = "System.Console.WriteLine \"@@ SONG 1\"\n"
    player.Play { Opens = []; Body = good }
    player.Play { Opens = []; Body = "let wrong = qqqzzzqqq\n" }

    let rec until found =
        match told.Take deadline.Token with
        | Report.Failed _ -> found
        | Report.Given script -> until (script :: found)
        | _ -> until found

    let found = until []
    player.Close()
    Assert.Equal<string list>([ good ], found)

/// <summary>
/// A strike far into a long song, past two thousand beats, is told where it is.
/// </summary>
[<Fact>]
let ``a strike late in a long song is read at its beat`` () =
    Assert.Equal(Report.Note(1, 3600.5, 1.0, 60), Submit.read "@@ NOTE 1 3600500000 1000000 60")
    Assert.Equal(Report.Hit(0, 3600.0, 0.25), Submit.read "@@ HIT 0 3600000000 250000")

/// <summary>
/// The place of a part is read from the stage: where it stays, how long its circle takes, or the line it moves along.
/// </summary>
[<Fact>]
let ``the way a part moves is read from the stage`` () =
    let left = { Right = -1.0; Front = 0.0; Above = 0.0 }
    let lifted = { Right = 0.0; Front = 5.0; Above = 0.5 }
    let crossing = Crossing(lifted, left, Time.ofInt 64)
    Assert.Equal(Report.Placed(6, 0.25, 255.75, Staying left |> Way.begun 0.0), Submit.read "@@ WAY 6 250000 255750000 0 STAY -1000 0 0")

    Assert.Equal(
        Report.Placed(4, 16.0, 32.0, Repeating crossing |> Way.begun 16.0),
        Submit.read "@@ WAY 4 16000000 32000000 16000000 AGAIN CROSS 64000000 0 5000 500 -1000 0 0"
    )

    Assert.Equal(
        Report.Placed(4, 16.0, 32.0, { (Staying left |> Way.begun 0.0) with Arrival = Some { From = lifted; Since = 16.0; Lasting = 0.5 } }),
        Submit.read "@@ WAY 4 16000000 32000000 0 GLIDE 16000000 500000 0 5000 500 STAY -1000 0 0"
    )

/// <summary>
/// A line about a moving part that is cut short or not in figures says nothing.
/// </summary>
/// <param name="line">The line.</param>
[<Theory>]
[<InlineData("@@ WAY")>]
[<InlineData("@@ WAY 6 250000 255750000 0")>]
[<InlineData("@@ WAY 6 250000 255750000 0 STAY -1000 0")>]
[<InlineData("@@ WAY 6 250000 255750000 0 STAY left 0 0")>]
[<InlineData("@@ WAY six 250000 255750000 0 STAY -1000 0 0")>]
[<InlineData("@@ WAY 6 250000 soon 0 STAY -1000 0 0")>]
[<InlineData("@@ WAY 6 250000 255750000 0 STAY -1000 0 0 0")>]
[<InlineData("@@ WAY 4 0 256000000 0 CROSS 0 0 5000 0 0 1000 0")>]
[<InlineData("@@ WAY 4 0 256000000 0 GLIDE 0 0 0 0 0 STAY -1000 0 0")>]
let ``a damaged line about a moving part says nothing`` line =
    Assert.Equal(Report.Quiet, Submit.read line)

/// <summary>
/// Every section is found where it is written, with its parts, its bars and, when the running order names it, that name too. One played twice is there twice.
/// </summary>
[<Fact>]
let ``the sections of a song are found where they are written`` () =
    let text = "let part section =\n    match section with\n    | Quiet -> [ pad; lead -3.0<dB> ] |> Bars.together 8<bar>\n    | Loud ->\n        [ kick\n          pad ] |> Bars.together 16<bar>\n\nlet song = [ Quiet; Loud; Loud ] |> List.map part |> Song.inOrder 120.0<bpm>"
    let staged = Submit.staged text
    let written section = text.Substring(section.Bracket, section.Size)
    Assert.Equal<int option list>([ Some 8; Some 16; Some 16 ], staged |> List.map _.Lasts)
    Assert.Equal("[ pad; lead -3.0<dB> ] |> Bars.together 8<bar>", staged |> List.head |> written)
    Assert.Equal<string list>([ "Quiet"; "Loud"; "Loud" ], staged |> List.choose _.Called |> List.map _.Word)

    for word in staged |> List.collect (fun section -> section.Together @ Option.toList section.Called) do
        Assert.Equal(word.Word, text.Substring(word.Place, word.Word.Length))

    Assert.Equal<string list list>([ [ "pad"; "lead" ]; [ "kick"; "pad" ]; [ "kick"; "pad" ] ], Submit.sections text)

/// <summary>
/// The stage is given the names of the parts of every section, by which it knows a part again.
/// </summary>
[<Fact>]
let ``the script names the parts to the stage`` () =
    let script = "[ [ kick; pad ] |> Bars.together 1<bar>; [ pad ] |> Bars.together 1<bar> ] |> Song.inOrder 120.0<bpm>" |> Submit.script [] []
    Assert.Contains("Stage.hear [ [ \"kick\"; \"pad\" ]; [ \"pad\" ] ]", script)

/// <summary>
/// A volume or a place that is moved goes to the stage itself. Everything else goes to the compiler.
/// </summary>
[<Fact>]
let ``a moved volume is told in a line of its own`` () =
    for held in [ Loudness -9.5<Fonia.dB>; Loudness 0.1<Fonia.dB>; Whereabouts { Spot.Right = -1.25; Front = 0.0; Above = 2.0 } ] do
        Assert.Equal(Some held, held |> Submit.moving |> Submit.moved)

    Assert.All([ "@@ FADE"; "@@ FADE loud"; "@@ PLACE 1 2"; "@@ PLACE 1 2 far"; "@@ PLACE 1 2 3 4"; "let fade = 1"; ""; "#load \"a.fsx\";;" ], fun line -> Assert.Equal(None, Submit.moved line))
    Assert.Equal(Report.Reached 12, Submit.read "@@ REACH 12")
    Assert.Equal(Report.Quiet, Submit.read "@@ REACH far")
    Assert.Equal(Some 3, Submit.consulted "@@ ASKED 3")
    Assert.Equal(None, Submit.consulted "@@ ASKED")

/// <summary>
/// A moved volume never passes through the compiler, so the program itself has to reach the stage the scripts play on: there is one, not a copy for each.
/// </summary>
[<Fact>]
let ``a moved volume reaches the stage the scripts play on`` () =
    use child = Compiler.started AppContext.BaseDirectory |> Diagnostics.Process.Start
    let stage = IO.Path.Combine(AppContext.BaseDirectory, "Fandango.Stage.dll")

    [ Submit.moving (Loudness -9.0<Fonia.dB>)
      $"#r @\"{stage}\";;"
      "Fandango.Stage.Stage.call 1;;"
      Submit.moving (Loudness -8.0<Fonia.dB>)
      "System.AppDomain.CurrentDomain.GetAssemblies() |> Array.filter (fun found -> found.GetName().Name = \"Fandango.Stage\") |> Array.length |> printfn \"stages %d\";;" ]
    |> List.iter child.StandardInput.WriteLine

    child.StandardInput.Close()
    let output, errors = child.StandardOutput.ReadToEndAsync(), child.StandardError.ReadToEndAsync()
    Assert.True(output.Wait 40000)
    Assert.Equal("", errors.Result.Trim())
    Assert.Equal<string list>([ "stages 1" ], output.Result.Split '\n' |> Array.map _.Trim() |> Array.filter ((<>) "") |> List.ofArray)
