module Fandango.Stage.Tests.StageTests

open System
open System.Collections.Concurrent
open System.Threading
open System.Threading.Tasks
open Xunit
open Fonia
open Fonia.Device
open Fonia.Music
open Fonia.Output
open Fandango
open Fandango.Pieces
open Fandango.Stage

/// <summary>
/// A stage on a device that takes sound only when the stage reports, so that no clock decides what is heard.
/// </summary>
/// <param name="rates">The samples a second the system grants, one for each time the device is opened.</param>
/// <param name="channels">The channels of the device.</param>
/// <param name="holding">What the device says it holds, once it has taken a number of samples.</param>
/// <returns>The stage, what waits for a line that begins in a given way, counted from the last one found, and gives it, and the blocks the device has taken.</returns>
let private recorded holding channels rates =
    let granted = ConcurrentQueue(rates |> List.map (fun rate -> rate, TaskCompletionSource<IFrameSource>()))
    let blocks = ConcurrentQueue()
    let sounding = ConcurrentStack()
    let lines = new BlockingCollection<string>()

    let backend =
        { OpenPlaced =
            fun request ->
                let rate, source =
                    match granted.TryDequeue() with
                    | true, found -> found
                    | false, _ -> failwith "the device was opened once too often"

                (Backends.placedSimulatedAt rate channels).OpenPlaced request
                |> Result.map (fun opened ->
                    { opened with
                        Channels =
                            { new IDevice with
                                /// <summary>What the device offers.</summary>
                                /// <returns>The offer.</returns>
                                member _.Offered = opened.Channels.Offered
                                /// <summary>What the device granted.</summary>
                                /// <returns>The format.</returns>
                                member _.Granted = opened.Channels.Granted
                                /// <summary>Whether the device was started.</summary>
                                /// <returns>The state.</returns>
                                member _.State() = if source.Task.IsCompleted then DeviceState.Started else DeviceState.Stopped
                                /// <summary>Keeps the source, which is asked for sound later.</summary>
                                /// <param name="given">The source.</param>
                                /// <returns>Always done.</returns>
                                member _.Start given =
                                    source.TrySetResult given |> ignore
                                    sounding.Push source
                                    Ok()
                                /// <summary>Does nothing.</summary>
                                /// <returns>Always done.</returns>
                                member _.Stop() = Ok()
                                /// <summary>Nothing ever happens to this device.</summary>
                                /// <returns>No event.</returns>
                                member _.TakeEvents() = []
                                /// <summary>What the device holds of the sound it was handed.</summary>
                                /// <returns>The reading.</returns>
                                member _.Ahead() = 512 * blocks.Count |> holding
                                /// <summary>No thread is hurried for this device.</summary>
                                /// <param name="frames">The samples of a turn.</param>
                                /// <returns>The means, which do nothing.</returns>
                                member _.Urgency frames = opened.Channels.Urgency frames
                                /// <summary>The latency of the simulated device.</summary>
                                /// <returns>The latency.</returns>
                                member _.Latency() = opened.Channels.Latency() } }) }

    let say line =
        lines.Add line

        match sounding.TryPeek(), String.length line > 5 && line[0..4] = "HEARD" with
        | (true, source), true ->
            [ 1..8 ]
            |> List.iter (fun _ ->
                let block = Array.zeroCreate<float32> (512 * channels)
                source.Task.Result.Fill(Span block) |> ignore
                blocks.Enqueue block)
        | _, false
        | (false, _), _ -> ()

    let deadline = new CancellationTokenSource(TimeSpan.FromSeconds 40.0)

    let rec await beginning =
        match lines.Take deadline.Token with
        | line when line.StartsWith(beginning, StringComparison.Ordinal) -> line
        | _ -> await beginning

    Stage.on backend say, await, blocks

/// <summary>
/// A stage on a device of one channel.
/// </summary>
/// <param name="rates">The samples a second the system grants, one for each time the device is opened.</param>
/// <returns>The stage, and what waits for a line.</returns>
let private rehearsal rates =
    let stage, await, _ = recorded (fun _ -> PlaysAsAsked) 1 rates
    stage, await

/// <summary>
/// Eight short bars.
/// </summary>
/// <param name="notes">The notes of a bar.</param>
/// <param name="tempo">The tempo.</param>
/// <returns>The song.</returns>
let private song notes tempo =
    [ [ notes |> Notes.on Sounds.pluck ] |> Bars.together 8<bar> ] |> Song.inOrder tempo

/// <summary>
/// The rate is the one the system grants, whichever it is. The notes are told before the song begins, and it ends by itself.
/// </summary>
/// <param name="rate">The samples a second.</param>
/// <param name="bar">The samples of a bar of half a second.</param>
[<Theory>]
[<InlineData(44100, 22050)>]
[<InlineData(48000, 24000)>]
[<InlineData(96000, 48000)>]
let ``a song sounds at the rate of the output`` rate bar =
    let stage, await = rehearsal [ rate ]
    [ [ [ A3 ] |> Notes.on Sounds.pluck ] |> Bars.together 1<bar> ] |> Song.inOrder 480.0<bpm> |> stage.Hear [ [ "tune" ] ]
    Assert.Equal("NOTE 0 0 4000000 57", await "NOTE")
    Assert.Equal($"PLAY 480000000 {rate} {bar}", await "PLAY")
    Assert.Equal("END", await "END")

/// <summary>
/// The output is another one when the second song is given, with another rate: the same song is prepared again for it.
/// </summary>
[<Fact>]
let ``a song given after the output changed sounds at its new rate`` () =
    let stage, await = rehearsal [ 44100; 96000 ]
    let same = song [ A3; E4 ] 240.0<bpm>
    same |> stage.Hear [ [ "tune" ] ]
    Assert.Equal("PLAY 240000000 44100 352800", await "PLAY")
    stage.Hush()
    Assert.Equal("HUSHED", await "HUSHED")
    same |> stage.Hear [ [ "tune" ] ]
    Assert.Equal("PLAY 240000000 96000 768000", await "PLAY")
    Assert.StartsWith("HEARD", await "HEARD")
    stage.Hush()

/// <summary>
/// The device holds a fifth of a second that nobody has heard yet. It takes 4096 samples between two reports, so the first place that is not the beginning is three times that, less what it holds and the twentieth of a second before the song begins.
/// </summary>
[<Fact>]
let ``the place told is the one that is heard, not the one the system was handed`` () =
    let held = 9600
    let stage, await, _ = recorded (fun taken -> PlaysAhead(int64 (max 0 (taken - held)), min held taken, 0, 0)) 1 [ 48000 ]
    song [ A3; E4 ] 240.0<bpm> |> stage.Hear [ [ "tune" ] ]
    let places = List.init 4 (fun _ -> await "HEARD")
    Assert.Equal<string list>([ "HEARD 0"; "HEARD 0"; "HEARD 0"; "HEARD 288" ], places)
    stage.Hush()

/// <summary>
/// The system is asked to hold sound ahead, so that it plays on while the program is held up.
/// </summary>
[<Fact>]
let ``the output is asked to hold a fifth of a second ahead`` () =
    let asked = ConcurrentQueue()

    let backend =
        { OpenPlaced =
            fun request ->
                asked.Enqueue request.AskedAhead
                (Backends.placedSimulatedAt 48000 2).OpenPlaced request }

    match Room.entered backend with
    | Ok room -> room.Free()
    | Error fault -> failwith fault

    Assert.Equal<AheadRequest list>([ AheadOf 0.2 ], List.ofSeq asked)

/// <summary>
/// A change of tempo takes over on a bar line, and the count of what was heard goes on from the bar it takes over.
/// </summary>
/// <param name="rate">The samples a second.</param>
[<Theory>]
[<InlineData(44100)>]
[<InlineData(48000)>]
let ``a change given while a song sounds is heard without a stop`` rate =
    let stage, await = rehearsal [ rate ]
    song [ A3; E4 ] 240.0<bpm> |> stage.Hear [ [ "tune" ] ]
    Assert.Equal($"PLAY 240000000 {rate} {8 * rate}", await "PLAY")
    song [ A4; E5 ] 480.0<bpm> |> stage.Hear [ [ "tune" ] ]
    Assert.Equal("NOTE 0 0 2000000 69", await "NOTE")
    Assert.Equal($"PLAY 480000000 {rate} {4 * rate}", await "PLAY")
    let heard = (await "HEARD")[6..] |> int
    Assert.True(heard >= rate / 2 && heard % (rate / 2) < 8192, $"{heard}")
    stage.Hush()
    Assert.Equal("HUSHED", await "HUSHED")

/// <summary>
/// The number told with a song is the one it was given under, though a later number was called while it waited for its bar line.
/// </summary>
[<Fact>]
let ``a song that begins to be heard tells the number it was given under`` () =
    let stage, await = rehearsal [ 44100 ]
    stage.Call 4
    song [ A3; E4 ] 240.0<bpm> |> stage.Hear [ [ "tune" ] ]
    Assert.Equal("SONG 4", await "SONG")
    stage.Call 5
    song [ A4; E5 ] 480.0<bpm> |> stage.Hear [ [ "tune" ] ]
    stage.Call 6
    Assert.Equal("SONG 5", await "SONG")
    stage.Hush()

/// <summary>
/// The strikes of a song longer than two thousand beats are told at their beats.
/// </summary>
[<Fact>]
let ``the last bar of a long song is told at its beat`` () =
    let stage, await = rehearsal [ 44100 ]
    [ [ [ A3 ] |> Notes.on Sounds.pluck ] |> Bars.together 600<bar> ] |> Song.inOrder 240.0<bpm> |> stage.Hear [ [ "tune" ] ]
    Assert.Equal("NOTE 0 2396000000 4000000 57", await "NOTE 0 2396")
    stage.Hush()

/// <summary>
/// A note that cannot be read is told on one line: the character it stands at, the note, what is wrong with it and what was meant.
/// </summary>
[<Fact>]
let ``a note that cannot be read is told with what was meant`` () =
    let refusal text =
        match [ [ text |> Notes.on Sounds.pluck ] |> Bars.together 1<bar> ] |> Song.inOrder 120.0<bpm> with
        | Song.Faulty faults -> faults |> Refusal.line
        | Song.Made _ -> None

    Assert.Equal(Some "MISREAD 4 f#5 f#5: # is neither a sharp (s) nor a flat (b) at bar 1, step 2, character 4; did you mean fs5?", refusal "a4 f#5 c5")
    Assert.Equal(Some "MISREAD 1 a a: the octave is missing at bar 1, step 1, character 1; did you mean a3? And 1 more.", refusal "a f")
    Assert.Equal(None, refusal "a4 fs5")

/// <summary>
/// Every fault is told in words on one line, never by a name out of the program.
/// </summary>
[<Fact>]
let ``a refusal is one line of words`` () =
    let told = [ SongFault.NothingSounds; SongFault.InPart(NoBarsToOrder); SongFault.InPart(MovementRefused(NoPlaces "Part.placeEach")) ] |> List.map Refusal.sentence
    Assert.Equal<string list>([ "Nothing sounds in the song."; "Part.order was given no bars."; "Part.placeEach was given no places." ], told)
    Assert.Equal("FAULT one two three", Refusal.plain "one\n  two\r\nthree")
    Assert.Equal(None, Refusal.line [])

/// <summary>
/// Two parts of one long note each sound two voices, which are told while they sound.
/// </summary>
[<Fact>]
let ``the voices that sound are told`` () =
    let stage, await = rehearsal [ 44100 ]
    let steady = Synth.sine Port.pitch |> Synth.level 0.25
    [ [ [ A3 ] |> Notes.on steady; [ E4 ] |> Notes.on steady ] |> Bars.together 2<bar> ] |> Song.inOrder 240.0<bpm> |> stage.Hear [ [ "low"; "high" ] ]
    Assert.Equal("VOICES 2", await "VOICES 2")
    stage.Hush()

/// <summary>
/// There is room for as many voices as the machine is said to sound: three hundred, which is more than the usual number.
/// </summary>
[<Fact>]
let ``a machine that sounds more voices is given room for them`` () =
    let stage, await = rehearsal [ 44100 ]
    let steady = Synth.sine Port.pitch |> Synth.level 0.001
    let parts = 300
    stage.Carry parts
    [ List.replicate parts ([ A3 ] |> Notes.on steady) |> Bars.together 2<bar> ] |> Song.inOrder 240.0<bpm> |> stage.Hear [ List.init parts string ]
    Assert.Equal("VOICES 300", await "VOICES 3")
    stage.Hush()

/// <summary>
/// A song with nothing in it is told as a fault, and what sounds goes on.
/// </summary>
[<Fact>]
let ``a song with a fault does not stop what sounds`` () =
    let stage, await = rehearsal [ 44100 ]
    song [ A3; E4 ] 240.0<bpm> |> stage.Hear [ [ "tune" ] ]
    await "PLAY" |> ignore
    [] |> Song.inOrder 120.0<bpm> |> stage.Hear []
    Assert.StartsWith("FAULT", await "FAULT")
    Assert.StartsWith("HEARD", await "HEARD")
    stage.Settle()
    stage.Hush()
    stage.Settle()
    Assert.Equal("HUSHED", await "HUSHED")
    Assert.Equal("END", await "END")

/// <summary>
/// The largest sample of one channel in the seconds before a moment and after it.
/// </summary>
/// <param name="channels">The channels.</param>
/// <param name="channel">The channel.</param>
/// <param name="second">The moment, in seconds from the first sample.</param>
/// <param name="blocks">What the device has taken.</param>
/// <returns>The largest magnitude within a tenth of a second.</returns>
let private loudest channels channel second blocks =
    blocks
    |> Seq.concat
    |> Seq.indexed
    |> Seq.filter (fun (index, _) -> index % channels = channel && abs (float (index / channels) / 48000.0 - second) < 0.1)
    |> Seq.map (snd >> abs >> float)
    |> Seq.max

/// <summary>
/// What a stage gives a device for a song of steady notes.
/// </summary>
/// <param name="channels">The channels of the device.</param>
/// <param name="placed">Puts the part somewhere.</param>
/// <returns>The blocks, and the lines that waiting for the beginning gave.</returns>
let private given channels placed =
    let stage, await, blocks = recorded (fun _ -> PlaysAsAsked) channels [ 48000 ]
    let steady = Synth.sine Port.pitch |> Synth.level 0.25
    [ [ [ A3 ] |> Notes.on steady |> placed ] |> Bars.together 2<bar> ] |> Song.inOrder 120.0<bpm> |> stage.Hear [ [ "tune" ] ]
    await "END" |> ignore
    blocks

/// <summary>
/// A part without a place is as loud on each of two loudspeakers as it is on one, and as it was before parts had places.
/// </summary>
[<Fact>]
let ``a part without a place comes from both loudspeakers alike`` () =
    let one, two = given 1 id, given 2 id
    let left, right = loudest 2 0 1.0 two, loudest 2 1 1.0 two
    Assert.True(left > 0.05)
    Assert.Equal(left, right, 4)
    Assert.Equal(loudest 1 0 1.0 one, left, 4)

/// <summary>
/// Six channels, of which the fourth is the low one: a part without a place comes from all the others alike.
/// </summary>
[<Fact>]
let ``a part without a place comes from every loudspeaker of a ring`` () =
    let six = given 6 id
    let levels = [ 0; 1; 2; 4; 5 ] |> List.map (fun channel -> loudest 6 channel 1.0 six)
    Assert.True(List.min levels > 0.02)
    Assert.Equal(List.min levels, List.max levels, 4)

/// <summary>
/// A part on the left is heard from the left loudspeaker and not from the right one.
/// </summary>
[<Fact>]
let ``a part on the left is heard from the left`` () =
    let blocks = given 2 (Part.at Place.left)
    Assert.True(loudest 2 0 1.0 blocks > 0.05)
    Assert.True(loudest 2 1 1.0 blocks < 0.001)

/// <summary>
/// A circle of two bars, which last four seconds: after one second the part is at the right, after three at the left, and between them it passes behind, on both.
/// </summary>
[<Fact>]
let ``a part that circles goes from one loudspeaker to the other`` () =
    let blocks = given 2 (Part.circle 2<bar>)
    let at second = loudest 2 0 second blocks, loudest 2 1 second blocks
    let (leftFirst, rightFirst), (leftBehind, rightBehind), (leftLast, rightLast) = at 1.05, at 2.05, at 3.05
    Assert.True(rightFirst > 4.0 * leftFirst, $"{leftFirst} {rightFirst}")
    Assert.True(leftLast > 4.0 * rightLast, $"{leftLast} {rightLast}")
    Assert.True(leftBehind > 0.02 && leftBehind < 2.0 * rightBehind && rightBehind < 2.0 * leftBehind, $"{leftBehind} {rightBehind}")

/// <summary>
/// A part that comes nearer over two bars grows louder.
/// </summary>
[<Fact>]
let ``a part that comes from far away grows louder`` () =
    let blocks = given 2 (Part.path (Path.line Place.far Place.near 2<bar>))
    Assert.True(loudest 2 0 3.6 blocks > 2.0 * loudest 2 0 0.4 blocks)

/// <summary>
/// Four notes in turn on the left and on the right are heard there, each from the start of its beat.
/// </summary>
[<Fact>]
let ``notes in turn are heard from one side and the other`` () =
    let blocks = given 2 (Part.rhythm "x x x x" >> Part.placeEach [ Place.left; Place.right ])
    let sides second = loudest 2 0 second blocks, loudest 2 1 second blocks
    let (left, notRight), (notLeft, right) = sides 0.4, sides 0.9
    Assert.True(left > 0.05 && notRight < 0.02 * left, $"{left} {notRight}")
    Assert.True(right > 0.05 && notLeft < 0.02 * right, $"{notLeft} {right}")

/// <summary>
/// A note that glides for a bar begins on the left, is in the middle half-way, and ends on the right.
/// </summary>
[<Fact>]
let ``a glide is heard on its way`` () =
    let blocks = given 2 (Part.placeEach [ Place.left; Place.right ] >> Part.glide 4.0<beat>)
    let sides second = loudest 2 0 second blocks, loudest 2 1 second blocks
    let (leftFirst, rightFirst), (leftHalf, rightHalf), (leftLast, rightLast) = sides 2.15, sides 3.05, sides 3.9
    Assert.True(leftFirst > 4.0 * rightFirst, $"{leftFirst} {rightFirst}")
    Assert.True(leftHalf < 1.6 * rightHalf && rightHalf < 1.6 * leftHalf, $"{leftHalf} {rightHalf}")
    Assert.True(rightLast > 4.0 * leftLast, $"{leftLast} {rightLast}")

/// <summary>
/// The stage tells where a part with a place is before the song begins.
/// </summary>
[<Fact>]
let ``the way of a part is told before the song begins`` () =
    let told placed =
        let stage, await = rehearsal [ 48000 ]
        [ [ [ A3 ] |> Notes.on Sounds.pluck; [ A3 ] |> Notes.on Sounds.pluck |> placed ] |> Bars.together 1<bar> ] |> Song.inOrder 480.0<bpm> |> stage.Hear [ [ "still"; "tune" ] ]
        await

    Assert.Equal("WAY 1 0 4000000 0 STAY -1000 0 0", told (Part.at Place.left) "WAY")
    Assert.Equal("WAY 1 0 4000000 0 AGAIN TURN 8000000 0 -250 0 0 1000 0", told (Part.circle 2<bar>) "WAY")
    Assert.Equal("WAY 1 0 4000000 0 CROSS 16000000 0 5000 0 0 1000 0", told (Part.path (Path.line Place.far Place.near 4<bar>)) "WAY")
