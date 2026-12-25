module Fandango.Lowering.Tests.GroovePieceTests

open System.Numerics
open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Oracle
open Fandango.Pieces

let private tick = Sounds.tick

let private pluck = Sounds.pluck

/// <summary>
/// A whole number as a fraction.
/// </summary>
/// <param name="value">The whole number.</param>
/// <returns>The fraction.</returns>
let private whole value = Rational.ofInteger (BigInteger(int64 value))

/// <summary>
/// A part lowered over the first beats of its time at a tempo, and rendered.
/// </summary>
/// <param name="beats">How many whole beats are asked for.</param>
/// <param name="bpm">The tempo.</param>
/// <param name="part">The part.</param>
/// <returns>The samples, or what went wrong.</returns>
let private lowered beats bpm part =
    match part, Span.make Rational.zero (whole beats) with
    | Part.Playable pattern, Ok window ->
        match Lower.span (Seed 0UL) window bpm pattern with
        | Ok phrase -> Oracle.rendered 2.0<s> phrase |> Result.mapError (fun fault -> $"{fault}")
        | Error faults -> Error $"{faults}"
    | Part.Faulty faults, _ -> Error $"{faults}"
    | _, Error fault -> Error $"{fault}"

/// <summary>
/// Asserts that lowered music and the same music written by hand render to the same bits.
/// </summary>
/// <param name="hand">The phrase written by hand.</param>
/// <param name="written">The samples of the Fandango music.</param>
let private sameAsHand hand written =
    match Oracle.rendered 2.0<s> hand, written with
    | Ok expected, Ok actual -> Assert.Equal(Ok(), Oracle.sameSamples expected actual |> Result.mapError (fun difference -> $"{difference}"))
    | _, Error reason -> failwith reason
    | Error fault, _ -> failwith $"{fault}"

/// <summary>
/// A song rendered to its samples.
/// </summary>
/// <param name="song">The song.</param>
/// <returns>The samples, or what went wrong.</returns>
let private rendered song =
    match Lowered.song song with
    | Ok phrase -> Oracle.rendered 2.0<s> phrase |> Result.mapError (fun fault -> $"{fault}")
    | Error faults -> Error $"{faults}"

[<Fact>]
/// <summary>
/// Eight hits to the bar swung at fifty-eight per cent, over two bars at 120, equal the hand piece with its fractions written out.
/// </summary>
let ``swung hits equal the hand piece bit for bit`` () =
    let part = tick |> Hits.evenly 8<hit> 8<step> |> Part.swing 58<pct> |> fun hits -> [ hits ] |> Bars.together 2<bar>
    sameAsHand (Hand.swungHits tick) (lowered 8 120.0<bpm> part)

[<Fact>]
/// <summary>
/// Four hits to sixteen steps with ghosts at a hundred per cent equal the hand piece with a soft hit in each other step.
/// </summary>
let ``hits with ghosts at a hundred per cent equal the hand piece bit for bit`` () =
    let part = tick |> Hits.evenly 4<hit> 16<step> |> Part.ghosts 100<pct> |> fun hits -> [ hits ] |> Bars.together 1<bar>
    sameAsHand (Hand.hitsWithGhosts tick) (lowered 4 120.0<bpm> part)

[<Fact>]
/// <summary>
/// Ghosts are softer than the hits: the piece with ghosts is not the piece without.
/// </summary>
let ``ghosts change the samples`` () =
    let plain = tick |> Hits.evenly 4<hit> 16<step> |> fun hits -> [ hits ] |> Bars.together 1<bar>
    let ghosted = tick |> Hits.evenly 4<hit> 16<step> |> Part.ghosts 100<pct> |> fun hits -> [ hits ] |> Bars.together 1<bar>

    match lowered 4 120.0<bpm> plain, lowered 4 120.0<bpm> ghosted with
    | Ok first, Ok second -> Assert.True(Result.isError (Oracle.sameSamples first second))
    | _ -> failwith "a render failed"

[<Fact>]
/// <summary>
/// A swing of fifty per cent renders the same bits as no swing.
/// </summary>
let ``a swing of fifty per cent renders as straight`` () =
    let straight = tick |> Hits.evenly 8<hit> 8<step> |> fun hits -> [ hits ] |> Bars.together 2<bar>
    let swung = tick |> Hits.evenly 8<hit> 8<step> |> Part.swing 50<pct> |> fun hits -> [ hits ] |> Bars.together 2<bar>

    match lowered 8 120.0<bpm> straight, lowered 8 120.0<bpm> swung with
    | Ok first, Ok second -> Assert.Equal(Ok(), Oracle.sameSamples first second |> Result.mapError (fun difference -> $"{difference}"))
    | _ -> failwith "a render failed"

/// <summary>
/// An event that sounds at a beat with a nudge, built by hand.
/// </summary>
/// <param name="beat">The whole beat the event starts at.</param>
/// <param name="nudge">The nudge in whole milliseconds.</param>
/// <returns>The event, a hit of the tick, one beat long.</returns>
let private hitAt beat nudge =
    let span = Span.make (whole beat) (whole (beat + 1)) |> Result.defaultWith (fun fault -> failwith $"{fault}")

    { Value = Struck(tick, Normal)
      Whole = span
      Part = span
      Identity = { Path = []; Within = Rational.zero }
      Nudge = whole nudge
      Steerings = []
      Manners = [] }

[<Fact>]
/// <summary>
/// An event nudged by five milliseconds at 124 beats a minute starts five thousandths of a second at that tempo late, and one nudged before nought is held at nought.
/// </summary>
let ``a nudge becomes beats at the tempo and is held at nought`` () =
    match Lower.events 124.0<bpm> [ hitAt 0 -5; hitAt 2 5 ] with
    | Ok phrase -> sameAsHand (Hand.nudgedHits tick) (Oracle.rendered 2.0<s> phrase |> Result.mapError (fun fault -> $"{fault}"))
    | Error faults -> failwith $"{faults}"

[<Fact>]
/// <summary>
/// A nudge of nought leaves an event where it was.
/// </summary>
let ``a nudge of nought moves nothing`` () =
    let hand = [ 2.0<beat>, Phrase.hit tick C1 ] |> Phrase.at |> Phrase.tempo 124.0<bpm>

    match Lower.events 124.0<bpm> [ hitAt 2 0 ] with
    | Ok phrase -> sameAsHand hand (Oracle.rendered 2.0<s> phrase |> Result.mapError (fun fault -> $"{fault}"))
    | Error faults -> failwith $"{faults}"

/// <summary>
/// A song of sixteen bars of sixteen hits, the seventh step of each bar sounding by chance.
/// </summary>
/// <returns>The song.</returns>
let private chancy () =
    [ [ tick |> Hits.evenly 16<hit> 16<step> |> Part.chanceAt 7<step> 40<pct> ] |> Bars.together 16<bar> ] |> Song.inOrder 120.0<bpm>

[<Fact>]
/// <summary>
/// A song with chance in it renders to the same samples twice, which is what replay means.
/// </summary>
let ``a song with chance renders the same twice`` () =
    match rendered (chancy ()), rendered (chancy ()) with
    | Ok first, Ok second -> Assert.Equal(Ok(), Oracle.sameSamples first second |> Result.mapError (fun difference -> $"{difference}"))
    | _ -> failwith "a render failed"

[<Fact>]
/// <summary>
/// The same song under another seed renders to other samples, since chance chooses differently.
/// </summary>
let ``a song with chance renders differently under another seed`` () =
    match rendered (chancy ()), rendered (chancy () |> Song.withSeed (Seed 1UL)) with
    | Ok first, Ok second -> Assert.True(Result.isError (Oracle.sameSamples first second))
    | _ -> failwith "a render failed"

[<Fact>]
/// <summary>
/// A song that sets the default seed again renders the same bits as one that did not.
/// </summary>
let ``the default seed is seed nought`` () =
    match rendered (chancy ()), rendered (chancy () |> Song.withSeed (Seed 0UL)) with
    | Ok first, Ok second -> Assert.Equal(Ok(), Oracle.sameSamples first second |> Result.mapError (fun difference -> $"{difference}"))
    | _ -> failwith "a render failed"

[<Fact>]
/// <summary>
/// The song carries its seed and two songs of the same seed are equal, two of different seeds are not.
/// </summary>
let ``a song carries its seed in its equality`` () =
    Assert.Equal(chancy (), chancy ())
    Assert.NotEqual(chancy (), chancy () |> Song.withSeed (Seed 1UL))
