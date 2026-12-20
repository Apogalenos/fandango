module Fandango.Session.Tests.NudgeTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Pieces
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts

let private shaky = Sounds.tick |> Hits.evenly 8<hit> 8<step> |> Part.humanise 8<ms> 100<pct>

let private swung = Sounds.tick |> Hits.evenly 8<hit> 8<step> |> Part.swing 58<pct>

let private chancy = Sounds.tick |> Hits.evenly 8<hit> 8<step> |> Part.chanceAt 7<step> 40<pct>

/// <summary>
/// A session with a part playing from beat nought in the bass place, under a seed.
/// </summary>
/// <param name="seed">The seed of the session.</param>
/// <param name="part">The part.</param>
/// <returns>The session.</returns>
let private playing seed part =
    Session.empty seed |> given (whole 0) (Play(bass, part)) |> fst

/// <summary>
/// What the kernel gives for a part over the first beats, the events that start in them, in the kernel's order.
/// </summary>
/// <param name="seed">The seed.</param>
/// <param name="part">The part.</param>
/// <param name="upTo">The beat the span ends at.</param>
/// <returns>The events.</returns>
let private asked seed part upTo =
    match part with
    | Part.Playable pattern ->
        Pattern.query seed (Span.make (whole 0) (whole upTo) |> good) pattern
        |> List.filter (fun event -> Pattern.``|Onset|_|`` event |> Option.isSome)
    | Part.Faulty _ -> failwith "a part meant to play is faulty"

/// <summary>
/// The sample at which the closed form puts an event at 120 beats a minute: twenty-four thousand a beat, forty-eight a millisecond of nudge, held at nought.
/// </summary>
/// <param name="event">The kernel's event.</param>
/// <returns>The sample.</returns>
let private sampleByHand event =
    let (Span.Bounds(beat, _)) = event.Whole
    let beats = Time.toFloat beat |> good
    let milliseconds = Time.toFloat event.Nudge |> good
    int64 (Math.Round(max 0.0 (24000.0 * beats + 48.0 * milliseconds), MidpointRounding.ToEven))

/// <summary>
/// The beat, the strike and the length of a kernel event.
/// </summary>
/// <param name="event">The event.</param>
/// <returns>The three.</returns>
let private shapeOf event =
    let (Span.Bounds(beat, finish)) = event.Whole
    beat, event.Value, Rational.subtract finish beat

/// <summary>
/// What the window gives in windows that tile, each a fraction of a beat long.
/// </summary>
/// <param name="eighths">The length of a window in eighths of a beat.</param>
/// <param name="upTo">The beat the last window ends at.</param>
/// <param name="session">The session.</param>
/// <returns>The events of every window together, in order.</returns>
let private tiled eighths upTo session =
    [ 0 .. eighths .. upTo * 8 - eighths ]
    |> List.collect (fun start -> Window.sounding (rat start 8) (rat (start + eighths) 8) session |> good)

[<Fact>]
/// <summary>
/// A humanised part gives through the window the sample that its nudge puts it at, by the closed form of 120 beats a minute worked by hand, and keeps the beat it was written at.
/// </summary>
let ``a humanised part sounds at the sample its nudge puts it at`` () =
    let found = Window.sounding (whole 0) (whole 8) (playing (Seed 0UL) shaky) |> good
    let kernel = asked (Seed 0UL) shaky 8
    agree (List.map (fun event -> (shapeOf event |> fun (beat, _, _) -> beat), sampleByHand event) kernel, found |> List.map (fun event -> event.Beat, event.Sample))

[<Fact>]
/// <summary>
/// The comparison is not vacuous: some event of a humanised part sounds at a sample other than that of its beat.
/// </summary>
let ``some humanised events are moved from their beat`` () =
    let found = Window.sounding (whole 0) (whole 8) (playing (Seed 0UL) shaky) |> good
    agree (true, found |> List.exists (fun event -> event.Sample <> int64 (24000.0 * (Time.toFloat event.Beat |> good))))

[<Fact>]
/// <summary>
/// An event whose nudge would put it before the start sounds at sample nought.
/// </summary>
let ``a nudge before the start is held at nought`` () =
    let early =
        [ 0UL .. 60UL ]
        |> List.tryFind (fun seed ->
            asked (Seed seed) shaky 8
            |> List.exists (fun event -> Beat.below event.Nudge (whole 0) && (let (Span.Bounds(beat, _)) = event.Whole in beat = whole 0)))

    let seed = early |> Option.defaultWith (fun () -> failwith "no seed in sixty-one moves the first hit early")
    let found = Window.sounding (whole 0) (whole 1) (playing (Seed seed) shaky) |> good
    agree (0L, (List.head found).Sample)

[<Fact>]
/// <summary>
/// A humanised part asked in windows of one beat gives what one window gives.
/// </summary>
let ``a humanised part tiles in windows`` () =
    let session = playing (Seed 3UL) shaky
    agree (Window.sounding (whole 0) (whole 16) session |> good, tiled 8 16 session)

[<Fact>]
/// <summary>
/// A humanised part under another seed is nudged differently: the seed of the session is the one used.
/// </summary>
let ``the session's seed decides the nudge`` () =
    let one = Window.sounding (whole 0) (whole 8) (playing (Seed 1UL) shaky) |> good
    let other = Window.sounding (whole 0) (whole 8) (playing (Seed 2UL) shaky) |> good
    agree (true, List.map _.Sample one <> List.map _.Sample other)

[<Fact>]
/// <summary>
/// A swung part asked in windows of half a beat over sixteen beats gives, beat by beat, what the kernel gives over the whole span under the session's seed.
/// </summary>
let ``a swung part tiled in windows is what the kernel gives over the whole span`` () =
    let session = playing (Seed 5UL) swung
    let expected = asked (Seed 5UL) swung 16 |> List.sortWith (fun first second -> Rational.compare (let (Span.Bounds(one, _)) = first.Whole in one) (let (Span.Bounds(other, _)) = second.Whole in other)) |> List.map shapeOf
    agree (expected, tiled 4 16 session |> List.map (fun event -> event.Beat, event.Strike, event.Length))

[<Fact>]
/// <summary>
/// A part with a chance at one step, under a seed that is not nought, asked in windows of one beat over sixteen beats gives what the kernel gives over the whole span, and fewer hits than the part without the chance.
/// </summary>
let ``a part with a chance tiled in windows is what the kernel gives over the whole span`` () =
    let session = playing (Seed 7UL) chancy
    let expected = asked (Seed 7UL) chancy 16 |> List.sortWith (fun first second -> Rational.compare (let (Span.Bounds(one, _)) = first.Whole in one) (let (Span.Bounds(other, _)) = second.Whole in other)) |> List.map shapeOf
    agree (expected, tiled 8 16 session |> List.map (fun event -> event.Beat, event.Strike, event.Length))
    agree (true, List.length expected < List.length (asked (Seed 7UL) (Sounds.tick |> Hits.evenly 8<hit> 8<step>) 16))
