module Fandango.Scene.Tests.BoardTests

open Xunit
open Fandango.Kernel
open Fandango.Scene

/// <summary>
/// A strike of a part.
/// </summary>
/// <param name="part">The part.</param>
/// <param name="begins">The beat it begins.</param>
/// <param name="lasts">How long it lasts.</param>
/// <param name="key">The key, or nothing.</param>
/// <returns>The strike.</returns>
let private strike part begins lasts key =
    { Part = part; Begins = begins; Lasts = lasts; Key = key }

let private song =
    [ strike "bass" 0.0 2.0 (Some 40)
      strike "bass" 2.0 2.0 (Some 52)
      strike "bass" 8.0 4.0 (Some 46)
      strike "kick" 0.0 0.5 None ]

/// <summary>
/// The song above, long since opened.
/// </summary>
/// <param name="transport">Whether it sounds.</param>
/// <returns>What is known of it.</returns>
let private told transport =
    { Title = "Two"
      State = transport
      Speed = 120.0
      Speakers = None
      Message = ""
      Parts = [ "kick"; "bass" ]
      Strikes = song
      Sung = []
      Stretches = []
      Age = 60.0
      Since = 60.0
      Return = 0.0
      Readied = 0.0
      Measured = []
      Counted = { Sounding = 0; Possible = None; Swing = 0.0 }
      Placed = [] }

let private nothing =
    { told Stopped with Title = ""; Speed = 0.0; Parts = []; Strikes = [] }

/// <summary>
/// The board of the song above.
/// </summary>
/// <param name="transport">Whether it sounds.</param>
/// <param name="beat">The beat.</param>
/// <returns>The board.</returns>
let board transport beat = beat |> Board.at (told transport)

/// <summary>
/// The bars shown are cut into shares of their width, and the lowest and highest keys touch the edges.
/// </summary>
[<Fact>]
let ``a lane places its strikes as shares of the bars shown`` () =
    let lane = (board Playing 2.5).Lanes[1]

    Assert.Equal<Block list>(
        [ { From = 0.0; Until = 0.25; Height = 0.0; Glow = 0.0; Seen = 1.0; Called = "e2" }
          { From = 0.25; Until = 0.5; Height = 1.0; Glow = 1.0 - 0.45 * 0.25; Seen = 1.0; Called = "e3" } ],
        lane.Blocks
    )

/// <summary>
/// The lanes follow the order the script names, not the alphabet, and a hit sits in the middle.
/// </summary>
[<Fact>]
let ``the lanes keep the order of the script`` () =
    let lanes = (board Stopped 0.0).Lanes
    Assert.Equal<string list>([ "kick"; "bass" ], lanes |> List.map _.Name)
    Assert.Equal(0.5, lanes[0].Blocks[0].Height)

/// <summary>
/// On the first beat after the bars shown, the page turns.
/// </summary>
[<Fact>]
let ``the bars turn like a page when the playhead has crossed them`` () =
    let before = board Playing 7.999
    let after = board Playing 8.0
    Assert.Equal(2, before.Bar)
    Assert.True(before.Head > 0.99)
    Assert.Equal((3, 1, 0.0), (after.Bar, after.Beat, after.Head))
    Assert.Equal<Block list>(
        [ { From = 0.0; Until = 0.5; Height = 0.5; Glow = 1.0; Seen = 0.0; Called = "as2" } ],
        after.Lanes[1].Blocks
    )

    Assert.Equal(1.0, (board Playing 9.0).Lanes[1].Blocks[0].Seen)

/// <summary>
/// The device may run a little past the last note. The bar shown is never one the song does not have.
/// </summary>
[<Fact>]
let ``past the end of the song the last bar is shown`` () =
    for beat in [ 12.0; 500.0 ] do
        Assert.Equal("Bar 3 of 3   Beat 4   120 bpm", board Playing beat |> Board.position)

/// <summary>
/// Nothing is marked as sounding unless the song sounds.
/// </summary>
[<Fact>]
let ``nothing sounds while the song is stopped or starting`` () =
    for transport in [ Stopped; Starting ] do
        let lanes = (board transport 0.0).Lanes
        Assert.Equal<float list>([ 0.0 ], lanes |> List.collect _.Blocks |> List.map _.Glow |> List.distinct)
        Assert.Equal(0.0, (board transport 0.0).Pulse)

/// <summary>
/// The sentences of the board, with the song known and with nothing known.
/// </summary>
[<Fact>]
let ``the board says where the song stands`` () =
    Assert.Equal("Bar 2 of 3   Beat 2   120 bpm", board Playing 5.2 |> Board.position)
    Assert.Equal("Playing", board Playing 5.2 |> Board.state)
    Assert.Equal("", 0.0 |> Board.at nothing |> Board.position)

/// <summary>
/// Every channel has a name by where it stands. One without a place keeps its number.
/// </summary>
[<Fact>]
let ``each channel is named by where it stands`` () =
    let named where = { Channel = 6; Where = where } |> Board.channel

    Assert.Equal<string list>(
        [ "Front left"; "Front right"; "Centre"; "Low"; "Side left"; "Side right"; "Rear left"; "Rear right"; "Rear centre"; "High front left"; "Channel 7" ],
        [ At(-0.5, 0.87, 0.0)
          At(0.5, 0.87, 0.0)
          At(0.0, 1.0, 0.0)
          Low
          At(-1.0, 0.0, 0.0)
          At(1.0, 0.0, 0.0)
          At(-0.94, -0.34, 0.0)
          At(0.71, -0.71, 0.0)
          At(0.0, -1.0, 0.0)
          At(-0.43, 0.75, 0.5)
          Unstated ]
        |> List.map named
    )

/// <summary>
/// The device, its chip and its format are told in the words of the trade, and what is not known is left out.
/// </summary>
[<Fact>]
let ``the output is told with its device, its chip, its format and its bitrate`` () =
    let output =
        { Channels = []
          Rate = 44100
          Bits = 24
          Floating = false
          Speed = 2116800L
          Device = "Line Output"
          Hardware = "Realtek ALC1220" }

    Assert.Equal("Line Output   Realtek ALC1220", Board.device output)
    Assert.Equal("44.1 kHz   24-bit   2116 kbit/s", Board.format output)
    Assert.Equal("Line Output", Board.device { output with Hardware = "" })
    Assert.Equal("48 kHz   32-bit float", Board.format { output with Rate = 48000; Bits = 32; Floating = true; Speed = 0L })

/// <summary>
/// A level is drawn on a scale of decibels: 60 under full scale and less is nothing, full scale and more is all.
/// </summary>
[<Fact>]
let ``a level is shown on a scale of decibels`` () =
    Assert.Equal<float list>([ 0.0; 0.0; 0.5; 0.9; 1.0; 1.0 ], [ -120.0; -60.0; -30.0; -6.0; 0.0; 3.0 ] |> List.map Board.share)
    Assert.Equal<string list>([ "-∞ dB"; "-12 dB"; "0 dB"; "1 dB" ], [ -120.0; -12.4; -0.2; 0.8 ] |> List.map (fun peak -> Board.peak { Share = 0.0; Held = 0.0; Peak = peak }))

/// <summary>
/// Every channel has its own loudness while the song sounds, and none has one when nothing does.
/// </summary>
[<Fact>]
let ``each channel is as loud as it is measured`` () =
    let measured = [ { Share = 0.8; Held = 0.8; Peak = -12.0 }; { Share = 0.2; Held = 0.2; Peak = -48.0 } ]
    let board transport = 1.0 |> Board.at { told transport with Measured = measured }
    let loud board channel = { Channel = channel; Where = Unstated } |> Board.loudness board
    Assert.Equal<Loudness option list>([ Some measured[0]; Some measured[1]; None ], [ 0; 1; 2 ] |> List.map (loud (board Playing)))
    Assert.Equal(None, loud (board Stopped) 0)

/// <summary>
/// A round leaves the loudspeakers at each strike and is gone a beat later. Strikes on one beat send one.
/// </summary>
[<Fact>]
let ``each strike sends a round out from the loudspeakers`` () =
    let strike begins part = { Part = part; Begins = begins; Lasts = 0.25; Key = None }

    let board transport beat =
        beat |> Board.at { told transport with Strikes = [ strike 0.0 "kick"; strike 1.0 "kick"; strike 1.0 "hats"; strike 1.5 "hats"; strike 7.0 "hats" ] }

    Assert.Equal<float list>([ 0.25; 0.75 ], (board Playing 1.75).Rounds)
    Assert.Equal<float list>([ 0.0 ], (board Playing 1.0).Rounds)
    Assert.Empty((board Playing 5.0).Rounds)
    Assert.Empty((board Stopped 1.0).Rounds)

/// <summary>
/// A line of F# is cut into the runs that carry a colour.
/// </summary>
[<Fact>]
let ``a line of F# is cut into coloured runs`` () =
    Assert.Equal<(int * int * Word) list>(
        [ 0, 3, Keyword; 11, 6, Quoted; 18, 2, Keyword; 21, 5, Owner ],
        "let bass = \"a1 .\" |> Notes.on x" |> Syntax.runs
    )

    Assert.Equal<(int * int * Word) list>([ 0, 5, Number; 9, 10, Remark ], "240.0<Hz>// let \"x\"" |> Syntax.runs)
    Assert.Empty("" |> Syntax.runs)
    Assert.Equal<(int * int * Word) list>([ 0, 2, Quoted ], "\"a" |> Syntax.runs)

/// <summary>
/// A sign of the script shines while its note sounds, in the colour of its lane, once however often it is struck.
/// </summary>
[<Fact>]
let ``the signs that sound are lit`` () =
    let sung at voice struck held = { At = at; Length = 2; Voice = voice; Struck = struck; Held = held }

    let struck = [ sung 40 "bass" 2.0 2.0; sung 9 "kick" 2.0 1.0; sung 9 "kick" 2.5 1.0; sung 60 "gone" 2.0 2.0 ]

    let lit transport beat =
        let board = beat |> Board.at { told transport with Sung = struck }
        board.Lit

    Assert.Equal<(int * int) list>([ 9, 0; 40, 1 ], lit Playing 2.5 |> List.map (fun sign -> sign.From, sign.Lane))
    Assert.Equal(1.0, lit Playing 2.5 |> List.map _.Shine |> List.head)
    Assert.Empty(lit Playing 1.99)
    Assert.Empty(lit Playing 4.5)
    Assert.Empty(lit Stopped 2.5)

/// <summary>
/// A song that is opened comes into view lane after lane, from the left, and then stands still.
/// </summary>
[<Fact>]
let ``a song that is opened comes into view lane after lane`` () =
    let at age = 0.0 |> Board.at { told Stopped with Age = age; Since = age }
    let seen age = (at age).Lanes |> List.map _.Entered
    Assert.Equal<float list>([ 0.0; 0.0 ], seen 0.0)
    let early = seen 0.2
    Assert.True(early[0] > early[1] && early[1] > 0.0)
    let blocks = (at 0.35).Lanes[1].Blocks
    Assert.True(blocks[0].Seen > blocks[1].Seen)
    Assert.Equal(at 2.0, at 60.0)
    Assert.Equal((0.0, 1.0), ((at 0.0).Opened, (at 2.0).Opened))

/// <summary>
/// The highest level of late stays for a second and then falls, and never under nought.
/// </summary>
[<Fact>]
let ``the highest level stays for a second and then falls`` () =
    Assert.Equal<float list>([ 0.8; 0.8; 0.45; 0.0 ], [ 0.0; 1.0; 1.5; 9.0 ] |> List.map (fun gone -> 0.8 |> Board.fallen gone |> fun share -> round (100.0 * share) / 100.0))

/// <summary>
/// A bar shines up to its level, and the highest level of late has a cell of its own, the last one at full scale and none in silence.
/// </summary>
[<Fact>]
let ``a level is a row of cells with the highest of late on one of them`` () =
    let metered share held = { Share = share; Held = held; Peak = 0.0 } |> Board.metered 20
    Assert.Equal((10, Some 14), metered 0.5 0.75)
    Assert.Equal((20, Some 19), metered 1.0 1.0)
    Assert.Equal((0, None), metered 0.0 0.0)
    Assert.Equal((0, None), { Share = 1.0; Held = 1.0; Peak = 0.0 } |> Board.metered 0)

/// <summary>
/// The sound stands with the listener when all is as loud everywhere, at the loudspeaker that sounds alone, and nowhere in silence.
/// </summary>
[<Fact>]
let ``the sound is where the loudspeakers that are heard draw it`` () =
    let left, right = { Channel = 0; Where = At(-0.5, 0.8, 0.0) }, { Channel = 1; Where = At(0.5, 0.8, 0.0) }

    let board levels =
        0.0
        |> Board.at
            { Title = ""
              State = Playing
              Speed = 120.0
              Speakers = Some { Channels = [ left; right ]; Rate = 48000; Bits = 32; Floating = true; Speed = 0L; Device = ""; Hardware = "" }
              Message = ""
              Parts = []
              Strikes = []
              Sung = []
              Stretches = []
              Placed = []
              Age = 9.0
              Since = 9.0
              Readied = 1.0
              Counted = { Sounding = 0; Possible = None; Swing = 0.0 }
              Measured = levels |> List.map (fun share -> { Share = share; Held = share; Peak = 0.0 })
              Return = 0.0 }

    let place levels =
        board levels |> Board.gathered |> Option.map (fun ((right, front, _), force) -> round (100.0 * right) / 100.0, round (100.0 * front) / 100.0, force)

    Assert.Equal(Some(0.0, 0.8, 0.9), place [ 0.9; 0.9 ])
    Assert.Equal(Some(-0.5, 0.8, 0.9), place [ 0.9; 0.0 ])
    Assert.Equal(Some(0.5, 0.8, 0.9), place [ 0.2; 0.9 ])
    Assert.Equal(None, place [ 0.0; 0.0 ])
    Assert.Equal(None, place [])

let private circling =
    Repeating(Turning({ Right = 0.0; Front = -0.25; Above = 0.0 }, { Right = 0.0; Front = 1.0; Above = 0.0 }, Time.ofInt 8))

/// <summary>
/// The bass of the song above, going one way.
/// </summary>
/// <param name="voyage">The way.</param>
/// <returns>What is known of the song.</returns>
let private going voyage =
    { told Playing with
        Placed = [ { Who = "bass"; FirstBeat = 0.0; LastBeat = 12.0; Way = voyage |> Way.begun 0.0 } ] }

/// <summary>
/// Where the one moving part is drawn at a beat.
/// </summary>
/// <param name="voyage">The way it goes.</param>
/// <param name="beat">The beat.</param>
/// <returns>How far to the right and in front, to two figures.</returns>
let private drawnAt voyage beat =
    let mover = (beat |> Board.at (going voyage)).Movers |> List.exactlyOne
    System.Math.Round(mover.Rightwards, 2), System.Math.Round(mover.Forwards, 2)

/// <summary>
/// A part that goes round is drawn in front, to the right, behind and to the left, a quarter of the way at a time.
/// </summary>
[<Fact>]
let ``a part that circles goes round the listener on the board`` () =
    let at = drawnAt circling
    let sides = [ 0.0; 2.0; 4.0; 6.0 ] |> List.map at
    Assert.Equal((0.0, 1.0), sides[0])
    Assert.True(fst sides[1] > 1.0 && snd sides[2] < -1.0 && fst sides[3] < -1.0, $"{sides}")

/// <summary>
/// A part that comes from afar is drawn outside the circle and reaches it, and one that stays does not move and leaves no trail.
/// </summary>
[<Fact>]
let ``a part that comes nearer reaches the circle and one that stays does not move`` () =
    let far, near = { Right = 0.0; Front = 5.0; Above = 0.0 }, { Right = 0.0; Front = 1.0; Above = 0.0 }
    let coming = drawnAt (Crossing(far, near, Time.ofInt 8))
    Assert.Equal<(float * float) list>([ 0.0, 1.48; 0.0, 1.0; 0.0, 1.0 ], [ 0.0; 8.0; 11.0 ] |> List.map coming)
    let staying = Staying { Right = -1.0; Front = 0.0; Above = 0.0 }
    Assert.Equal(drawnAt staying 1.0, drawnAt staying 9.0)
    Assert.Empty((1.0 |> Board.at (going staying)).Movers |> List.collect _.Trail)

/// <summary>
/// A part is on the board only between its first beat and its last, and only while the song sounds.
/// </summary>
[<Fact>]
let ``a part that is not heard has no place on the board`` () =
    let known =
        { told Playing with
            Placed = [ { Who = "bass"; FirstBeat = 2.0; LastBeat = 4.0; Way = circling |> Way.begun 0.0 } ] }

    let lanes state beat = (beat |> Board.at { known with State = state }).Movers |> List.map _.Lane
    Assert.Equal<int list list>([ []; [ 1 ]; [ 1 ]; [] ], [ 1.9; 2.0; 3.9; 4.0 ] |> List.map (lanes Playing))
    Assert.Empty(lanes Stopped 3.0)

/// <summary>
/// The board of an output of so many channels, the first the quietest and each a little louder than the one before.
/// </summary>
/// <param name="count">How many channels.</param>
/// <returns>The board.</returns>
let private wideBoard count =
    1.0
    |> Board.at
        { told Playing with
            Speakers =
                Some
                    { Channels = List.init count (fun channel -> { Channel = channel; Where = Unstated })
                      Rate = 48000
                      Bits = 24
                      Floating = false
                      Speed = 0L
                      Device = ""
                      Hardware = "" }
            Measured = List.init count (fun channel -> { Share = float channel / 1000.0; Held = 0.5; Peak = float (channel - count) }) }

/// <summary>
/// Every channel has a bar of its own while there is room, and where there is not, neighbours share one that shows the loudest of them.
/// </summary>
[<Theory>]
[<InlineData(2, 40, 1, 2)>]
[<InlineData(40, 40, 1, 40)>]
[<InlineData(41, 40, 2, 21)>]
[<InlineData(200, 40, 5, 40)>]
[<InlineData(200, 0, 200, 1)>]
[<InlineData(0, 40, 1, 0)>]
let ``many channels share the bars there is room for`` count places each bars =
    let shared, levels = wideBoard count |> Board.crowded places
    Assert.Equal((each, bars), (shared, List.length levels))

    let expected = List.init count id |> List.chunkBySize each |> List.map (fun channels -> Some(float (List.last channels) / 1000.0))
    Assert.Equal<float option list>(expected, levels |> List.map (Option.map _.Share))

/// <summary>
/// The channels are counted, the loudest is told, and so is how many share a bar when any do.
/// </summary>
[<Fact>]
let ``many channels are told in a sentence`` () =
    Assert.Equal("24 channels   loudest -1 dB", wideBoard 24 |> Board.crowd 1)
    Assert.Equal("200 channels   loudest -1 dB   5 to a bar", wideBoard 200 |> Board.crowd 5)
    Assert.Equal("24 channels", { wideBoard 24 with Loud = [] } |> Board.crowd 1)

/// <summary>
/// The board knows how high a part is, and notes that fly at the same time are each on it.
/// </summary>
[<Fact>]
let ``a part has a height and its flying notes are all shown`` () =
    let near, high = { Right = 0.0; Front = 1.0; Above = 0.0 }, { Right = 0.0; Front = 5.0; Above = 2.0 }
    let flight from = { Who = "bass"; FirstBeat = from; LastBeat = from + 2.0; Way = Crossing(near, high, Time.ofInt 2) |> Way.begun from }
    let movers = (2.0 |> Board.at { told Playing with Placed = [ flight 0.5; flight 1.0; flight 9.0 ] }).Movers
    let seen metres above = (1.0 + 0.6 * (1.0 - 1.0 / metres)) / metres * above
    Assert.Equal<float list>([ seen (sqrt 18.25) 1.5; seen (sqrt 10.0) 1.0 ] |> List.map (fun high -> round (1000.0 * high)), movers |> List.map (fun mover -> round (1000.0 * mover.Upwards)))
    Assert.True(movers |> List.forall (fun mover -> List.length mover.Trail = 5))

/// <summary>
/// The room is turned to the left by thirty-two degrees and seen from above: the front is higher on the page, to the left and smaller, what is behind is lower, to the right and larger, what is on the right is further to the side than the front is and less far away, and what is raised stands above its own place.
/// </summary>
[<Fact>]
let ``the room is turned to the left and seen a little from above`` () =
    let listener, front, behind = Board.seen (0.0, 0.0, 0.0), Board.seen (0.0, 1.0, 0.0), Board.seen (0.0, -1.0, 0.0)
    Assert.Equal({ Across = 0.0; Up = 0.0; Near = 1.0 }, listener)
    Assert.True(front.Up > 0.0 && behind.Up < 0.0 && front.Near < 1.0 && behind.Near > 1.0, $"{front} {behind}")
    let right = Board.seen (1.0, 0.0, 0.0)
    Assert.True(front.Across < -0.4 && behind.Across > 0.4 && right.Across > 1.5 * abs front.Across && right.Up > 0.0 && front.Up > 1.5 * right.Up, $"{front} {right}")
    let ears, raised = Board.seen (0.5, 0.5, 0.0), Board.seen (0.5, 0.5, 0.7)
    Assert.True(raised.Up > ears.Up + 0.6 && abs (raised.Across - ears.Across) < 0.05, $"{ears} {raised}")

/// <summary>
/// The dome stands on the circle of the ears and reaches over the listener: what is on it or inside it is never seen outside its outline, and a place a little further out at its edge is.
/// </summary>
[<Fact>]
let ``the dome covers the circle and what is on it`` () =
    let inside spot =
        let point = Board.seen spot

        List.zip Board.dome (List.tail Board.dome @ [ List.head Board.dome ])
        |> List.forall (fun (one, next) -> (next.Across - one.Across) * (point.Up - one.Up) - (next.Up - one.Up) * (point.Across - one.Across) <= 0.02)

    let half = sqrt 0.5
    let on = [ 0.0, 0.0, 1.0; 1.0, 0.0, 0.0; -1.0, 0.0, 0.0; 0.0, 1.0, 0.0; 0.0, -1.0, 0.0; half, 0.0, half; 0.0, -half, half; 0.0, 0.0, 0.0 ]
    Assert.All(on, fun spot -> Assert.True(inside spot, $"{spot}"))
    Assert.All([ 0.0, 0.0, 1.3; 1.0, -1.0, 0.0; -1.0, 1.0, 0.0 ], fun spot -> Assert.False(inside spot, $"{spot}"))

/// <summary>
/// The scale of the voices is wide where songs are: a quarter of what is possible stands in its middle. It has no number beyond what is possible, none too near the one before it, and none but nought before that is known.
/// </summary>
[<Fact>]
let ``the dial of the voices is wide at its low end`` () =
    Assert.Equal<float list>([ 0.0; 0.5; 1.0; 1.0 ], [ 0; 50; 200; 900 ] |> List.map (Board.swung 200))
    let dial possible = { Sounding = 12; Possible = possible; Swing = 0.0 }
    Assert.Equal<int list>([ 0; 10; 50; 100 ], dial (Some 180) |> Board.marks |> List.map fst)
    Assert.Equal<int list>([ 0; 20; 100; 500 ], dial (Some 840) |> Board.marks |> List.map fst)
    Assert.Equal<int list>([ 0; 100; 500; 1000; 2000 ], dial (Some 3000) |> Board.marks |> List.map fst)
    Assert.Equal<int list>([ 0 ], dial None |> Board.marks |> List.map fst)
    Assert.Equal(("12 of 180", "measuring"), (dial (Some 180) |> Board.voices, dial None |> Board.voices))

/// <summary>
/// Two sections of four beats. The first is there from its first beat, half done after two, gives way to the second in its first beat, and nothing is there once the song is stopped.
/// </summary>
[<Fact>]
let ``the section that is playing is shown with how far it is`` () =
    let known =
        { told Playing with
            Stretches =
                [ { Written = 10; Reach = 20; Enters = 0.0; Stays = 4.0 }
                  { Written = 40; Reach = 5; Enters = 4.0; Stays = 8.0 } ] }

    let shown beat = (beat |> Board.at known).Passing
    Assert.Equal<(int * int * float * float) list>([ 10, 20, 0.5, 1.0 ], shown 2.0 |> List.map (fun section -> section.FirstSign, section.Signs, section.Gone, section.Strength))
    Assert.Equal<(int * float) list>([ 10, 1.0; 40, 0.0625 ], shown 4.5 |> List.map (fun section -> section.FirstSign, section.Gone))
    Assert.All(shown 4.5, fun section -> Assert.InRange(section.Strength, 0.05, 0.95))
    Assert.Equal<int list>([ 40 ], shown 5.0 |> List.map _.FirstSign)
    Assert.Empty((2.0 |> Board.at { known with State = Stopped }).Passing)
