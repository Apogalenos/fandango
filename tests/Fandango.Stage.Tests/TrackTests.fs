module Fandango.Stage.Tests.TrackTests

open Xunit
open Fonia
open Fonia.Music
open Fandango.Kernel
open Fandango
open Fandango.Pieces
open Fandango.Stage

/// <summary>
/// A song's track at 48000 samples a second.
/// </summary>
/// <param name="song">The song.</param>
/// <returns>The track.</returns>
let private cut song =
    match song |> Track.cut [ [ "tune" ] ] |> Result.bind (Track.timed 48000) with
    | Ok track -> track
    | Error faults -> failwith $"{faults}"

/// <summary>
/// Two bars at 120 beats a minute last 96000 samples each.
/// </summary>
[<Fact>]
let ``bars start where the tempo puts them`` () =
    let track = [ [ [ A3; E4 ] |> Notes.on Sounds.pluck ] |> Bars.together 2<bar> ] |> Song.inOrder 120.0<bpm> |> cut
    Assert.Equal((2, 96000L), (track.Bars, Track.bar track))
    Assert.Equal<int64 list>([ 0L; 96000L; 192000L ], [ 0; 1; 2 ] |> List.map (fun bar -> track |> Track.start bar))

/// <summary>
/// Bars that sound alike are one passage, wherever they stand, and a bar with another note is another.
/// </summary>
[<Fact>]
let ``bars that sound alike are prepared once`` () =
    let section notes bars = [ notes |> Notes.on Sounds.pluck ] |> Bars.together bars
    let track = [ section [ A3; E4 ] 2<bar>; section [ A3; G4 ] 1<bar>; section [ A3; E4 ] 1<bar> ] |> Song.inOrder 126.0<bpm> |> cut
    Assert.Equal<Passage list>(track |> Track.passages 0, track |> Track.passages 1)
    Assert.Equal<Passage list>(track |> Track.passages 0, track |> Track.passages 3)
    Assert.NotEqual<Passage list>(track |> Track.passages 0, track |> Track.passages 2)

/// <summary>
/// Each instrument is a passage of its own, all the sounds are one, and there is nothing after the last bar.
/// </summary>
[<Fact>]
let ``each instrument of a bar is prepared by itself`` () =
    let track =
        [ [ [ A3 ] |> Notes.on Sounds.pluck
            [ E4 ] |> Notes.on Sounds.bass
            [ A1 ] |> Notes.on Synths.tightBass
            [ C4 ] |> Notes.on Synths.darkPad ]
          |> Bars.together 1<bar> ]
        |> Song.inOrder 120.0<bpm>
        |> cut

    Assert.Equal<int list>([ 1; 1; 2 ], track |> Track.passages 0 |> List.map (_.Struck >> List.length) |> List.sort)
    Assert.Equal<Passage list>([], track |> Track.passages 1)

/// <summary>
/// A song without a section has nothing to sound.
/// </summary>
[<Fact>]
let ``a song in which nothing sounds is a fault`` () =
    match [] |> Song.inOrder 120.0<bpm> |> Track.cut [] with
    | Ok track -> failwith $"{track.Count} bars"
    | Error faults -> Assert.NotEmpty faults

/// <summary>
/// A figure of half a bar goes round twice in a bar. An instrument phrases each round by itself, as it does in the whole song, so the bar must not lose them.
/// </summary>
[<Fact>]
let ``the rounds of a bar stay apart and are numbered alike in every bar`` () =
    let figure = [ A3; E4 ] |> Notes.over 2<beat> Sounds.pluck
    let track = [ [ figure ] |> Bars.together 2<bar> ] |> Song.inOrder 120.0<bpm> |> cut

    let rounds bar =
        track
        |> Track.passages bar
        |> List.collect (_.Struck >> List.map _.Identity.Path)

    Assert.Equal<PathStep list list>([ [ Round 0L ]; [ Round 0L ]; [ Round 1L ]; [ Round 1L ] ], rounds 0)
    Assert.Equal<PathStep list list>(rounds 0, rounds 1)

/// <summary>
/// The track of some sections whose parts have names.
/// </summary>
/// <param name="names">The names of the parts of each section.</param>
/// <param name="sections">The sections.</param>
/// <returns>The track, at 120 beats a minute.</returns>
let private named names sections =
    match sections |> Song.inOrder 120.0<bpm> |> Track.cut names |> Result.bind (Track.timed 48000) with
    | Ok track -> track
    | Error faults -> failwith $"{faults}"

/// <summary>
/// Where the notes of a bar are heard from as they are struck, in centimetres.
/// </summary>
/// <param name="bar">The bar.</param>
/// <param name="track">The track.</param>
/// <returns>The beat of each note, and how far it is to the right, in front and above.</returns>
let private heard bar track =
    let near metres = metres * 100.0 |> round |> int

    track
    |> Track.entries bar
    |> List.collect (fun entry -> track |> Track.ways bar entry)
    |> List.sortBy fst
    |> List.map (fun (beat, way) ->
        let spot = way |> Way.at beat
        beat, (near spot.Right, near spot.Front, near spot.Above))

/// <summary>
/// A part that moves is a passage of its own, prepared once for all its bars, and each bar knows how far the part has come.
/// </summary>
[<Fact>]
let ``a part that moves is prepared once and each bar knows how far it is`` () =
    let steady = [ A3; E4 ] |> Notes.on Sounds.pluck
    let track = [ [ steady; steady |> Part.circle 4<bar> ] |> Bars.together 3<bar> ] |> named [ [ "still"; "moving" ] ]
    Assert.Equal<Passage list>(track |> Track.passages 0, track |> Track.passages 2)
    Assert.Equal<int list>([ 0; 2 ], track |> Track.entries 0 |> List.map (fun entry -> track |> Track.ways 0 entry |> List.length))
    Assert.Equal((0.0, (0, 100, 0)), track |> heard 0 |> List.head)
    Assert.Equal((8.0, (0, -150, 0)), track |> heard 2 |> List.head)

/// <summary>
/// The second section begins the way anew.
/// </summary>
[<Fact>]
let ``a way is counted from the start of its section`` () =
    let section = [ [ A3 ] |> Notes.on Sounds.pluck |> Part.circle 4<bar> ] |> Bars.together 2<bar>
    let track = [ section; section ] |> named [ [ "tune" ]; [ "tune" ] ]
    Assert.Equal<(int * int * int) list>([ 0, 100, 0; 125, -25, 0; 0, 100, 0; 125, -25, 0 ], [ 0..3 ] |> List.collect (fun bar -> track |> heard bar |> List.map snd))

let private left = -100, 0, 0

let private right = 100, 0, 0

let private near = 0, 100, 0

/// <summary>
/// Notes take the places in turn, a chord takes one, and after the last place comes the first, across the bar line too.
/// </summary>
[<Fact>]
let ``each note takes the next place and a chord takes one`` () =
    let part = "a3+c4 e4 e4 e4" |> Notes.on Sounds.pluck |> Part.placeEach [ Place.left; Place.right; Place.near ]
    let track = [ [ part ] |> Bars.together 2<bar> ] |> named [ [ "tune" ] ]
    Assert.Equal<(float * (int * int * int)) list>([ 0.0, left; 0.0, left; 1.0, right; 2.0, near; 3.0, left ], heard 0 track)
    Assert.Equal<(int * int * int) list>([ right; right; near; left; right ], heard 1 track |> List.map snd)

/// <summary>
/// With a glide a note is struck where the one before it was, and is at its own place when the glide is over. A place that is the same again starts nothing.
/// </summary>
[<Fact>]
let ``a part that glides sets out from where it was`` () =
    let part = "e4 e4 e4 e4" |> Notes.on Sounds.pluck |> Part.placeEach [ Place.left; Place.right; Place.right; Place.near ] |> Part.glide 0.5<beat>
    let track = [ [ part ] |> Bars.together 1<bar> ] |> named [ [ "tune" ] ]
    Assert.Equal<(int * int * int) list>([ left; left; right; right ], heard 0 track |> List.map snd)
    let ways = track |> Track.entries 0 |> List.collect (fun entry -> track |> Track.ways 0 entry) |> List.map snd
    Assert.Equal<bool list>([ true; false; false; false ], ways |> List.map Way.still)
    Assert.Equal<Spot list>([ Place.left; Place.right; Place.right; Place.near ], ways |> List.mapi (fun beat way -> way |> Way.at (float beat + 0.5)))

/// <summary>
/// From section to section a part glides under its own name, and jumps under another or without a glide.
/// </summary>
[<Fact>]
let ``a part glides into the next section when it keeps its name`` () =
    let section place glide = [ [ A3 ] |> Notes.on Sounds.pluck |> Part.at place |> Part.glide glide ] |> Bars.together 1<bar>
    let second names glide = [ section Place.left 0.0<beat>; section Place.right glide ] |> named names |> heard 1
    Assert.Equal<(float * (int * int * int)) list>([ 4.0, left ], second [ [ "tune" ]; [ "tune" ] ] 2.0<beat>)
    Assert.Equal<(float * (int * int * int)) list>([ 4.0, right ], second [ [ "tune" ]; [ "song" ] ] 2.0<beat>)
    Assert.Equal<(float * (int * int * int)) list>([ 4.0, right ], second [ [ "tune" ]; [ "tune" ] ] 0.0<beat>)

/// <summary>
/// A song that takes over at a bar line moves each part on from where it was; what did not change goes on undisturbed.
/// </summary>
[<Fact>]
let ``a part glides to its new place when its line is changed`` () =
    let song place = [ [ [ A3 ] |> Notes.on Sounds.pluck |> Part.at place |> Part.glide 2.0<beat> ] |> Bars.together 4<bar> ] |> named [ [ "tune" ] ]
    let before = song Place.left
    let after = song Place.right |> Track.takingOver before 2 2
    Assert.Equal<(float * (int * int * int)) list>([ 8.0, left ], heard 2 after)
    Assert.Equal<(float * (int * int * int)) list>([ 12.0, right ], heard 3 after)
    Assert.Equal<(float * (int * int * int)) list>([ 0.0, left ], song Place.right |> Track.takingOver before 2 0 |> heard 0)
    Assert.Equal(before, song Place.left |> Track.takingOver before 2 2)

/// <summary>
/// Every note of a part that is launched begins at the first place, and flies on its own: two are seen at once.
/// </summary>
[<Fact>]
let ``notes that are launched fly each by itself`` () =
    let part = "e4 e4 e4 e4" |> Notes.on Sounds.pluck |> Part.launch Place.near Place.far 2.0<beat>
    let track = [ [ part ] |> Bars.together 1<bar> ] |> named [ [ "tune" ] ]
    Assert.Equal<(int * int * int) list>([ near; near; near; near ], heard 0 track |> List.map snd)
    let legs = track.Travels["tune"] |> Travel.legs
    Assert.Equal<(float * float) list>([ 0.0, 2.0; 1.0, 3.0; 2.0, 4.0; 3.0, 5.0 ], legs |> List.map (fun leg -> leg.From, leg.Until))
    Assert.Equal<Spot list>(List.replicate 4 Place.far, legs |> List.map (fun leg -> leg.Along |> Way.at leg.Until))

/// <summary>
/// One place is one stretch however many notes are struck there, and it ends where the next begins.
/// </summary>
[<Fact>]
let ``a part is on one way at a time`` () =
    let part = "e4 e4 e4 e4" |> Notes.on Sounds.pluck |> Part.placeEach [ Place.left; Place.left; Place.right ]
    let track = [ [ part ] |> Bars.together 1<bar> ] |> named [ [ "tune" ] ]
    Assert.Equal<(float * float) list>([ 0.0, 2.0; 2.0, 3.0; 3.0, 4.0 ], track.Travels["tune"] |> Travel.legs |> List.map (fun leg -> leg.From, leg.Until))

/// <summary>
/// A note played as a person would is struck some thousandths of a second off its beat, and goes on its own way: seven of them at 120 beats a minute are 0.014 beats.
/// </summary>
[<Fact>]
let ``a note played a little early or late keeps its own place`` () =
    let part = "e4 e4 e4 e4" |> Notes.on Sounds.pluck |> Part.humanise 7<ms> 100<pct> |> Part.placeEach [ Place.left; Place.right ]
    let track = [ [ part ] |> Bars.together 1<bar> ] |> named [ [ "tune" ] ]
    let found = heard 0 track
    Assert.True(found |> List.mapi (fun beat (struck, _) -> abs (struck - float beat) <= 0.014) |> List.forall id, $"{found}")
    Assert.Equal<(int * int * int) list>([ left; right; left; right ], found |> List.map snd)

/// <summary>
/// The notes of a volume are found by asking the same song for a number nobody writes in its place. A volume further out overrides it.
/// </summary>
[<Fact>]
let ``the notes a volume belongs to are found`` () =
    let song inner =
        let tune = [ A3; E4 ] |> Notes.on Sounds.pluck |> Part.volume inner

        [ [ tune; [ A3 ] |> Notes.on Sounds.pluck ] |> Bars.together 1<bar>
          [ tune |> Part.volume -3.0<dB>; [ A3 ] |> Notes.on Sounds.pluck ] |> Bars.together 1<bar>
          [ [ A3 ] |> Notes.on Sounds.pluck; tune ] |> Bars.together 1<bar> ]
        |> Song.inOrder 120.0<bpm>
        |> Track.cut [ [ "tune"; "bass" ]; [ "tune"; "bass" ]; [ "bass"; "tune" ] ]

    match song -9.0<dB>, song Stage.sought with
    | Ok written, Ok asked ->
        let found = asked |> Track.playedAt (float Stage.sought)
        let struck = written.Onsets |> List.indexed |> List.filter (fst >> found.Contains) |> List.map (fun (_, (voice, _)) -> voice)
        Assert.True(asked.Onsets |> Track.alike written.Onsets)
        Assert.Equal<int list>([ 0; 0; 5; 5 ], struck)
        Assert.Empty(written |> Track.playedAt (float Stage.sought))
    | written, asked -> failwith $"{written} {asked}"
