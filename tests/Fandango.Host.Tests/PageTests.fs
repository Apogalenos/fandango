module Fandango.Host.Tests.PageTests

open Xunit
open Fandango.Kernel
open Fandango.Host
open Fandango.Scene

/// <summary>
/// With nothing chosen, the page says how to begin.
/// </summary>
[<Fact>]
let ``the empty desk says how to begin`` () =
    let board = Studio.opened |> Studio.board 60.0
    Assert.Equal((Stopped, 0, ""), (board.Transport, board.Bars, Board.position board))
    Assert.Equal("Choose a song, or write one and press Play.", Board.nothingPlayed)

/// <summary>
/// The room promises no place and no level, for none is known.
/// </summary>
[<Fact>]
let ``the room says that no part has a place and no level is measured`` () =
    Assert.Equal(None, (Studio.opened |> Studio.board 60.0).Output)

/// <summary>
/// A refused script leaves the song and its parts as they were and says why, and nothing sounds.
/// </summary>
[<Fact>]
let ``a refused script is told and nothing sounds`` () =
    let before = Studio.opened |> Studio.chosen 0.0 "Magnet Weather"

    let studio =
        before
        |> Studio.sent "let kick = 1"
        |> Studio.told 60.0 (Report.Failed "Line 1: no song.")
        |> Studio.told 60.0 Report.Ended

    let board = Studio.board 60.0 studio
    Assert.Equal(("Magnet Weather", Stopped, "Line 1: no song."), (board.Song, board.Transport, board.Said))
    Assert.Equal<Lane list>((Studio.board 60.0 before).Lanes, board.Lanes)

/// <summary>
/// Every sample has its strikes on the lanes before it is played, one lane for each part.
/// </summary>
[<Fact>]
let ``every sample shows its parts before it is played`` () =
    for sample in Desk.samples do
        let board = Studio.opened |> Studio.chosen 0.0 sample.Title |> Studio.board 60.0
        Assert.True(board.Bars > 0, sample.Title)
        Assert.NotEmpty(board.Lanes |> List.collect _.Blocks)

    let named = Studio.opened |> Studio.chosen 0.0 "Nothing like it"
    Assert.Equal(Studio.opened, named)

/// <summary>
/// The device's frames become a beat through the rate and the tempo.
/// </summary>
[<Fact>]
let ``the frames heard become the bar and the beat`` () =
    let board =
        Studio.opened
        |> Studio.told 60.0 (Report.Note(0, 0.0, 12.0, 60))
        |> Studio.told 60.0 (Report.Began(120.0, 48000, 288000))
        |> Studio.told 60.0 (Report.At 120000L)
        |> Studio.board 60.0

    Assert.Equal((2, 2, 3), (board.Bar, board.Beat, board.Bars))

/// <summary>
/// The first example, playing, once the device has told it is some way in.
/// </summary>
/// <param name="beat">How many beats it is in, told at the hundredth second.</param>
/// <returns>The studio.</returns>
let private playing beat =
    let told = Hearing.told "Magnet Weather"
    let tempo = told |> Option.map fst |> Option.defaultValue 0.0
    let studio = Studio.opened |> Studio.chosen 0.0 "Magnet Weather"

    told
    |> Option.map snd
    |> Option.defaultValue []
    |> List.fold (fun held report -> held |> Studio.told 99.0 report) (studio |> Studio.sent studio.Script)
    |> Studio.told 99.0 (Report.Began(tempo, 48000, 1))
    |> Studio.told 100.0 (Report.At(int64 (beat * 60.0 / tempo * 48000.0)))

/// <summary>
/// The signs that shine on the last beat of the second section's first bar are those written for it, in every part that strikes there; a sign two parts share shines once. The names of those parts shine in the section, and that of a part without a text too.
/// </summary>
[<Fact>]
let ``the notes that sound are lit where they are written`` () =
    let studio = playing 67.01
    let board = studio |> Studio.board 100.0
    let struck = board.Lit |> List.filter (fun sign -> sign.Shine > 0.9)

    Assert.Equal<(string * string) list>(
        [ "acid", "acid"; "acid", "e3"; "body", "body"; "claps", "claps"; "claps", "x"; "four", "four"; "four", "x"; "sixteenths", "sixteenths"; "sixteenths", "x" ],
        struck
        |> List.map (fun sign -> board.Lanes[sign.Lane].Name, studio.Script.Substring(sign.From, sign.Count))
        |> List.sort
    )

/// <summary>
/// Between two tellings of the device the clock carries the place on, but never past a quarter of a second.
/// </summary>
[<Fact>]
let ``the place moves on between two tellings and waits when they stop`` () =
    let beats now = playing 3.0 |> Studio.beat now
    let second = Hearing.told "Magnet Weather" |> Option.map fst |> Option.defaultValue 0.0 |> (fun tempo -> tempo / 60.0)
    Assert.Equal(3.0, beats 100.0, 3)
    Assert.Equal(3.0 + 0.1 * second, beats 100.1, 3)
    Assert.Equal(3.0 + 0.25 * second, beats 160.0, 3)

/// <summary>
/// When the song stops, the playhead glides back to the first bar, and then nothing moves any more.
/// </summary>
[<Fact>]
let ``the playhead glides back when the song stops`` () =
    let left = playing 3.0
    let stopped = left |> Studio.told 100.0 Report.Ended
    let head now = (stopped |> Studio.board now).Head
    Assert.Equal((left |> Studio.board 100.0).Head, head 100.0, 6)
    Assert.True(head 100.1 < head 100.0 && head 100.1 > 0.0)
    Assert.Equal(0.0, head 101.0)
    Assert.Equal<Lit list>([], (stopped |> Studio.board 100.0).Lit)
    Assert.True(stopped |> Studio.moving 100.1)
    Assert.False(stopped |> Studio.moving 101.0)
    Assert.True(left |> Studio.moving 101.0)

/// <summary>
/// A song just opened comes into view, and playing it as it stands does not make it arrive again.
/// </summary>
[<Fact>]
let ``a song arrives when it is opened and not again when it is played`` () =
    let studio = Studio.opened |> Studio.chosen 50.0 "Magnet Weather"
    let entered now = (studio |> Studio.board now).Lanes |> List.map _.Entered
    Assert.All(entered 50.0, fun lane -> Assert.Equal(0.0, lane))
    Assert.All(entered 53.0, fun lane -> Assert.Equal(1.0, lane))
    Assert.All((playing 3.0 |> Studio.board 100.0).Lanes, fun lane -> Assert.Equal(1.0, lane.Entered))

/// <summary>
/// A script written by hand stays in view when it is played. Only its parts arrive.
/// </summary>
[<Fact>]
let ``a script that is played stays in view while its parts arrive`` () =
    let board =
        Studio.opened
        |> Studio.sent "[ [ kick ] |> Bars.together 1<bar> ]"
        |> Studio.told 60.0 (Report.Hit(0, 0.0, 1.0))
        |> Studio.told 60.0 (Report.Began(120.0, 48000, 96000))
        |> Studio.board 60.0

    Assert.Equal(1.0, board.Opened)
    Assert.Equal<float list>([ 0.0 ], board.Lanes |> List.map _.Entered)

/// <summary>
/// A changed script given while the song sounds leaves the board as it is until the change is heard, and then the playhead goes on.
/// </summary>
[<Fact>]
let ``a change sent while the song sounds shows only when it is heard`` () =
    let before = playing 66.0
    let sent = before |> Studio.sent "let bell = 1\n[ [ bell ] |> Bars.together 8<bar> ]"
    let one, other = before |> Studio.board 100.0, sent |> Studio.board 100.0
    Assert.True(Studio.sounding sent)
    Assert.Equal((one.Transport, one.Bar, one.Head), (other.Transport, other.Bar, other.Head))
    Assert.Equal<Lane list>(one.Lanes, other.Lanes)

    let landed =
        [ Report.Hit(0, 0.0, 1.0); Report.Hit(0, 31.0, 1.0); Report.Began(120.0, 48000, 768000); Report.At 240000L ]
        |> List.fold (fun held report -> held |> Studio.told 100.0 report) sent
        |> Studio.board 100.0

    Assert.Equal((Playing, 3, 3), (landed.Transport, landed.Bar, landed.Beat))
    Assert.Equal<string list>([ "bell" ], landed.Lanes |> List.map _.Name)

/// <summary>
/// A mistake in a changed script is told, and the song that sounds goes on.
/// </summary>
[<Fact>]
let ``a mistake in a change leaves the song playing`` () =
    let before = playing 66.0
    let told = before |> Studio.sent "let bell = " |> Studio.told 100.0 (Report.Failed "Line 1: unfinished.")
    let board = told |> Studio.board 100.0
    Assert.Equal((Playing, (before |> Studio.board 100.0).Beat, "Line 1: unfinished."), (board.Transport, board.Beat, board.Said))

/// <summary>
/// What is written while a song sounds is due once the person has paused for half a second, once, and never while nothing sounds.
/// </summary>
[<Fact>]
let ``what is written while a song sounds is due after a pause`` () =
    let before = playing 66.0
    Assert.False(before |> Studio.due 200.0)
    let written = before |> Studio.touched 100.0 |> Studio.touched 100.4
    Assert.Equal<bool list>([ false; false; true ], [ 100.4; 100.8; 100.9 ] |> List.map (fun now -> written |> Studio.due now))
    Assert.False(written |> Studio.sent "let bell = 1" |> Studio.due 200.0)
    Assert.False(written |> Studio.told 100.5 Report.Ended |> Studio.due 200.0)

/// <summary>
/// What is written while a song is prepared is due when it begins to sound.
/// </summary>
[<Fact>]
let ``what is written before a song is heard is due once it is`` () =
    let waiting = Studio.opened |> Studio.sent "a" |> Studio.touched 1.0
    Assert.False(waiting |> Studio.due 9.0)
    Assert.True(waiting |> Studio.told 9.0 (Report.Began(120.0, 48000, 1)) |> Studio.due 9.0)

/// <summary>
/// A change waits for its bar line while a later one is sent, which may have a mistake. The lanes are those of the change that is heard.
/// </summary>
[<Fact>]
let ``the lanes are named by the script that is heard and not by the one sent last`` () =
    let heard = "let bell = 1\nlet drum = 2\n[ [ bell; drum ] |> Bars.together 8<bar> ]"

    let board =
        playing 66.0
        |> Studio.sent heard
        |> Studio.sent "[ [ wrong ] |> Bars.together 8<bar> ] |> "
        |> Studio.told 100.0 (Report.Failed "Line 1: unfinished.")
        |> Studio.told 100.0 (Report.Given heard)
        |> Studio.told 100.0 (Report.Hit(0, 0.0, 1.0))
        |> Studio.sent "[ [ wrong ] |> Bars.together 8<bar> ]"
        |> Studio.told 100.0 (Report.Hit(1, 0.0, 1.0))
        |> Studio.told 100.0 (Report.Began(120.0, 48000, 768000))

    Assert.Equal(heard, board.Script)
    Assert.Equal<string list>([ "bell"; "drum" ], (board |> Studio.board 100.0).Lanes |> List.map _.Name)

/// <summary>
/// The output is what Fonia is granted, and it stays when another song is opened.
/// </summary>
[<Fact>]
let ``the output Fonia is granted is shown and outlives a change of song`` () =
    let output = { Loudspeakers.none with Channels = Loudspeakers.placed 6; Rate = 48000 }
    let board = Studio.opened |> Studio.through output |> Studio.chosen 0.0 "Magnet Weather" |> Studio.board 60.0
    Assert.Equal(Some output, board.Output)

    Assert.Equal<string list>(
        [ "Front left"; "Front right"; "Centre"; "Low"; "Rear left"; "Rear right" ],
        output.Channels |> List.map Board.channel
    )

/// <summary>
/// Every channel is kept whatever the count, with a place when a standard layout gives it one.
/// </summary>
[<Fact>]
let ``no channel is left out whatever their number`` () =
    for count in 0 .. 24 do
        Assert.Equal<int list>([ 0 .. count - 1 ], Loudspeakers.placed count |> List.map _.Channel)

    Assert.All(Loudspeakers.placed 3, fun mark -> Assert.Equal(Unstated, mark.Where))

/// <summary>
/// While a song is waited for, the board says how much of it is ready, and that never goes back; once it sounds there is nothing to wait for.
/// </summary>
[<Fact>]
let ``a song that is waited for says how much of it is ready`` () =
    let loading studio = (Studio.board 0.0 studio).Loading
    let sent = Studio.opened |> Studio.sent "a"
    let half = sent |> Studio.told 0.0 (Report.Ready(0, 4)) |> Studio.told 0.0 (Report.Ready(2, 4))
    Assert.Equal(None, loading Studio.opened)
    Assert.Equal(Some 0.0, loading sent)
    Assert.Equal("Reading the song", (Studio.board 0.0 sent).Said)
    Assert.Equal(52, half |> loading |> Option.map ((*) 100.0 >> int) |> Option.defaultValue 0)
    Assert.Equal("52%", Studio.board 0.0 half |> Board.loaded)
    Assert.Equal(loading half, half |> Studio.told 0.0 (Report.Ready(1, 4)) |> loading)
    Assert.True(half |> Studio.told 0.0 (Report.Ready(4, 4)) |> loading < Some 1.0)
    Assert.Equal(None, half |> Studio.told 0.0 (Report.Began(120.0, 48000, 1)) |> loading)
    Assert.Equal(Some 0.0, half |> Studio.sent "a" |> loading)

/// <summary>
/// A script that was refused is told with its line and what is wrong, and the word stays marked until it is changed or the script is given again. What sounds goes on.
/// </summary>
[<Fact>]
let ``a refused note is told with its line and marked`` () =
    let script = "let one = 1\nlet tune = \"a4 f#5\""
    let refused = Studio.opened |> Studio.sent script |> Studio.told 0.0 (Submit.read "@@ MISREAD 4 f#5 did you mean fs5?")
    Assert.Equal("Line 2: did you mean fs5?", refused.Said)
    Assert.Equal(Some(script.IndexOf "f#5", 3), refused |> Studio.wrong script)
    Assert.Equal(None, refused |> Studio.wrong (script.Replace("f#5", "fs5")))
    let again = refused |> Studio.sent script
    Assert.Equal(("", None), (again.Said, again |> Studio.wrong script))

/// <summary>
/// A song that is refused before it sounds is no longer loading.
/// </summary>
[<Fact>]
let ``nothing is loading once a song is refused`` () =
    let asked = Studio.opened |> Studio.shown 0.0 (List.head Desk.samples) |> Studio.sent (List.head Desk.samples).Text
    Assert.Equal(Starting, asked.Transport)
    let refused = asked |> Studio.told 1.0 (Report.Failed "Why.")
    Assert.Equal((Stopped, "Why."), (refused.Transport, refused.Said))

/// <summary>
/// The needle of the voices swings to each number it is told, a little past it and back, goes on as fast when the number changes on its way, and falls back once the song ends.
/// </summary>
[<Fact>]
let ``the needle of the voices follows what is told`` () =
    let read line now studio = studio |> Studio.told now (Submit.read line)
    let swing now studio = (Studio.board now studio).Voices.Swing
    let waiting = Studio.opened |> read "@@ VOICES 50" 0.0
    Assert.Equal((50, None, 0.0), (Studio.board 9.0 waiting).Voices |> fun voices -> voices.Sounding, voices.Possible, voices.Swing)
    let told = waiting |> Studio.carrying 10.0 200
    Assert.Equal((Some 200, 0.0), ((Studio.board 10.0 told).Voices.Possible, told |> swing 10.0))
    let swings = [ 0..100 ] |> List.map (fun step -> told |> swing (10.0 + float step / 100.0))
    Assert.InRange(List.max swings, 0.52, 0.6)
    Assert.InRange(List.last swings, 0.49, 0.51)
    let changed = told |> read "@@ VOICES 72" 10.1
    let pace now studio = (swing (now + 0.0001) studio - swing now studio) / 0.0001
    Assert.True(abs (pace 10.1 changed - pace 10.0999 told) < 0.05 * pace 10.1 changed)
    let ended = told |> read "@@ END" 11.0
    Assert.Equal(told |> swing 11.0, ended |> swing 11.0)
    Assert.InRange(ended |> swing 12.0, 0.0, 0.01)
    Assert.True(ended |> Studio.moving 11.9)
    Assert.False(ended |> Studio.moving 12.1)
    Assert.Equal(Report.Quiet, Submit.read "@@ VOICES many")

/// <summary>
/// How many voices the machine can sound is found once, so it stays when another song is opened: an example, an empty one or any other.
/// </summary>
[<Fact>]
let ``the possible voices stay when another song is opened`` () =
    let found = Studio.opened |> Studio.carrying 1.0 200

    Assert.All(
        [ List.head Desk.samples; { Title = ""; Text = "" }; { Title = "Mine"; Text = "let song = []" } ],
        fun sheet -> Assert.Equal(Some 200, (found |> Studio.shown 2.0 sheet |> Studio.board 3.0).Voices.Possible)
    )

/// <summary>
/// The four loudspeakers overhead are seen well above the circle under them and the highest is above every other one, and no two of the twelve cover each other.
/// </summary>
[<Fact>]
let ``the loudspeakers overhead are seen above the circle`` () =
    let seen =
        Loudspeakers.placed 12
        |> List.choose (fun mark ->
            match mark.Where with
            | At(right, front, above) ->
                Assert.True(above < 0.2 || (Board.seen (right, front, above)).Up > (Board.seen (right, front, 0.0)).Up + 0.4)
                Some(above > 0.2, Board.seen (right, front, above))
            | Low
            | Unstated -> None)

    let overhead, ears = seen |> List.partition fst |> fun (over, under) -> List.map snd over, List.map snd under
    Assert.Equal((4, 7), (List.length overhead, List.length ears))
    Assert.True((overhead |> List.map _.Up |> List.max) > (ears |> List.map _.Up |> List.max) + 0.3)

    for one, other in List.allPairs (overhead @ ears) (overhead @ ears) |> List.filter (fun (one, other) -> one <> other) do
        Assert.True((one.Across - other.Across) ** 2.0 + (one.Up - other.Up) ** 2.0 > 0.04, $"{one} {other}")

/// <summary>
/// The level of a channel moves from one measure to the next, and its peak is the highest of the last second.
/// </summary>
[<Fact>]
let ``a level moves between two measures and its peak is held a second`` () =
    let loud now studio = (Studio.board now studio).Loud
    let first = playing 0.0 |> Studio.told 100.0 (Report.Levels [ -60.0; -30.0 ])
    let second = first |> Studio.told 100.5 (Report.Levels [ 0.0; -30.0 ])
    Assert.Equal<float list>([ 0.0; 0.5 ], first |> loud 100.0 |> List.map _.Share)
    Assert.Equal<float list>([ 0.0; 0.5; 1.0 ], [ 100.5; 100.525; 101.0 ] |> List.map (fun now -> round (100.0 * (second |> loud now |> List.head).Share) / 100.0))
    Assert.Equal<float list>([ 0.0; -30.0 ], second |> loud 100.6 |> List.map _.Peak)
    Assert.Equal(0.0, (second |> Studio.told 101.2 (Report.Levels [ -20.0; -30.0 ]) |> loud 101.2 |> List.head).Peak)
    Assert.Equal(-20.0, (second |> Studio.told 101.2 (Report.Levels [ -20.0; -30.0 ]) |> Studio.told 101.6 (Report.Levels [ -20.0; -30.0 ]) |> loud 101.6 |> List.head).Peak)
    Assert.Empty(second |> Studio.told 102.0 Report.Ended |> loud 102.0)

/// <summary>
/// The output is shown as the hardware runs, and as a program is given it where the hardware is not stated.
/// </summary>
[<Fact>]
let ``the output is described as Fonia tells it`` () =
    let nothing = Fonia.Device.OutputDescription.unstated ()

    let given =
        { nothing with
            DeviceName = Some "Line Output"
            Chip = Fonia.Device.ChipNamed("Realtek", "ALC1220")
            Frequency = Some 44100<Fonia.Hz>
            HardwareSamples = Fonia.Device.WholeSamples 24
            HardwareChannels = Some 2
            Program = Some { ProgramFrequency = 44100<Fonia.Hz>; ProgramChannels = 2; ProgramSamples = Fonia.Device.FloatingSamples 32 } }

    let shown = Loudspeakers.described given
    Assert.Equal("Line Output   Realtek ALC1220", Board.device shown)
    Assert.Equal("44.1 kHz   24-bit   2116 kbit/s", Board.format shown)
    Assert.Equal<string list>([ "Front left"; "Front right" ], shown.Channels |> List.map Board.channel)
    Assert.Equal("44.1 kHz   32-bit float", { given with HardwareSamples = Fonia.Device.SampleFormatNotStated } |> Loudspeakers.described |> Board.format)
    Assert.Equal("Line Output   USB", { given with Chip = Fonia.Device.ChipNotStated; Connection = Fonia.Device.Usb } |> Loudspeakers.described |> Board.device)
    Assert.Equal(Loudspeakers.none, Loudspeakers.described nothing)

/// <summary>
/// A part told to go round is on the board when its song is heard, not before, and gone when nothing sounds.
/// </summary>
[<Fact>]
let ``a moving part is shown while its song sounds`` () =
    let sent =
        [ Report.Hit(0, 0.0, 16.0); Report.Placed(0, 0.0, 16.0, Repeating(Turning({ Right = 0.0; Front = 0.0; Above = 0.0 }, { Right = 0.0; Front = 1.0; Above = 0.0 }, Time.ofInt 8)) |> Way.begun 0.0) ]
        |> List.fold (fun held report -> held |> Studio.told 100.0 report) (Studio.opened |> Studio.sent "[ [ kick ] |> Bars.together 4<bar> ]")

    let heard = sent |> Studio.told 100.0 (Report.Began(120.0, 48000, 384000)) |> Studio.told 100.0 (Report.At 48000L)
    let movers studio = (studio |> Studio.board 100.0).Movers
    Assert.Empty(movers sent)
    Assert.Equal<int list>([ 0 ], movers heard |> List.map _.Lane)
    Assert.True((movers heard |> List.head).Rightwards > 0.9)
    Assert.Empty(heard |> Studio.told 100.0 Report.Ended |> movers)
