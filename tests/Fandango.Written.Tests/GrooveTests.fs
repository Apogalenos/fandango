module Fandango.Written.Tests.GrooveTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Written.Tests.Fixtures

/// <summary>
/// The events of a part over a window of whole beats under a given seed.
/// </summary>
/// <param name="seed">The seed of the piece's chance.</param>
/// <param name="stop">The beat the window ends at.</param>
/// <param name="part">The part, which must be playable.</param>
/// <returns>The events in the kernel's order.</returns>
let private seededEvents seed stop part =
    match part, Span.make (whole 0) (whole stop) with
    | Part.Playable pattern, Ok window -> Pattern.query (Seed seed) window pattern
    | Part.Faulty faults, _ -> failwith $"a part meant to be playable has faults {faults}"
    | _, Error fault -> failwith $"{fault}"

/// <summary>
/// The events of a part that start inside a window of whole beats, under a given seed.
/// </summary>
/// <param name="seed">The seed of the piece's chance.</param>
/// <param name="stop">The beat the window ends at.</param>
/// <param name="part">The part.</param>
/// <returns>The events that sound.</returns>
let private soundingEvents seed stop part =
    seededEvents seed stop part
    |> List.filter (fun event ->
        match event with
        | Pattern.Onset -> true
        | _ -> false)

/// <summary>
/// The beat at which an event's whole starts.
/// </summary>
/// <param name="event">The event.</param>
/// <returns>The beat.</returns>
let private startOf event =
    let (Span.Bounds(at, _)) = event.Whole
    at

let private bar8 = pluck |> Hits.evenly 8<hit> 8<step>

let private sixteen = pluck |> Hits.evenly 16<hit> 16<step>

[<Fact>]
/// <summary>
/// Swung at fifty-eight per cent, eight steps of a bar start at the straight beats and between them at twenty-nine fiftieths later.
/// </summary>
let ``swinging eight hits at fifty-eight per cent delays each second one`` () =
    let expected = [ whole 0; rat 29 50; whole 1; rat 79 50; whole 2; rat 129 50; whole 3; rat 179 50 ]
    agree (expected, bar8 |> Part.swing 58<pct> |> beatsOf 0 4)

[<Fact>]
/// <summary>
/// A swing of fifty is straight: the same onsets as without it.
/// </summary>
let ``swinging at fifty per cent changes nothing`` () =
    agree (beatsOf 0 8 bar8, bar8 |> Part.swing 50<pct> |> beatsOf 0 8)

[<Fact>]
/// <summary>
/// The swung pair takes the same time as the straight pair: the second round starts a bar later at the same offsets.
/// </summary>
let ``a swung bar repeats at the same offsets a bar later`` () =
    let beats = bar8 |> Part.swing 58<pct> |> beatsOf 0 8
    agree (rat 229 50, List.item 9 beats)
    agree (16, List.length beats)

[<Fact>]
/// <summary>
/// Ghosts at a hundred per cent fill every silent step of sixteen with a soft hit and leave the four hits as they are.
/// </summary>
let ``ghosts at a hundred per cent fill the twelve silent steps with soft hits`` () =
    let part = pluck |> Hits.evenly 4<hit> 16<step> |> Part.ghosts 100<pct>

    let expected =
        [ 0..15 ]
        |> List.map (fun index ->
            match index % 4 with
            | 0 -> Struck(pluck, Normal), rat index 4
            | _ -> Struck(pluck, Soft), rat index 4)

    agree (expected, onsetsOf 0 4 part)

[<Fact>]
/// <summary>
/// Ghosts at nought per cent add nothing.
/// </summary>
let ``ghosts at nought per cent leave only the hits`` () =
    let part = pluck |> Hits.evenly 4<hit> 16<step> |> Part.ghosts 0<pct>
    agree ([ 0..3 ] |> List.map (fun index -> Struck(pluck, Normal), whole index), onsetsOf 0 4 part)

[<Fact>]
/// <summary>
/// A ghost sounds the sound of the part's own hit, so two parts stacked keep each their own ghosts.
/// </summary>
let ``a ghost takes the sound of the hit it ghosts`` () =
    let part = bass |> Hits.evenly 1<hit> 4<step> |> Part.ghosts 100<pct>

    let sounds =
        onsetsOf 0 4 part
        |> List.map (fun (strike, _) ->
            match strike with
            | Struck(sound, _) -> sound = bass
            | Sounded _
            | Beaten _
            | Performed _
            | Accented _ -> false)

    agree ([ true; true; true; true ], sounds)

[<Fact>]
/// <summary>
/// A part without a hit has nothing to ghost.
/// </summary>
let ``ghosts on notes are a fault`` () =
    agree ([ GhostsNeedHits ], faultsOf (fourNotes |> Notes.on pluck |> Part.ghosts 25<pct>))

[<Fact>]
/// <summary>
/// A chance at the seventh step of sixteen at nought per cent drops that step only: beat three halves.
/// </summary>
let ``a chance of nought per cent at step seven drops that hit only`` () =
    let beats = sixteen |> Part.chanceAt 7<step> 0<pct> |> beatsOf 0 4
    agree ([ 0..15 ] |> List.filter (fun index -> index <> 6) |> List.map (fun index -> rat index 4), beats)

[<Fact>]
/// <summary>
/// A chance of a hundred per cent drops nothing.
/// </summary>
let ``a chance of a hundred per cent at step seven drops nothing`` () =
    agree (beatsOf 0 4 sixteen, sixteen |> Part.chanceAt 7<step> 100<pct> |> beatsOf 0 4)

[<Fact>]
/// <summary>
/// Over two thousand five hundred bars a chance of forty per cent keeps about forty per cent of the hits at the chosen step, within five standard deviations.
/// </summary>
let ``a chance of forty per cent keeps about forty per cent of the chosen step`` () =
    let kept =
        sixteen
        |> Part.chanceAt 7<step> 40<pct>
        |> soundingEvents 0UL 10000
        |> List.filter (fun event -> Time.modulo (startOf event) (beatsLong 4) = rat 3 2)
        |> List.length

    Assert.InRange(kept, 878, 1122)

[<Fact>]
/// <summary>
/// The same part asked twice under the same seed gives the same events, and under another seed some differ.
/// </summary>
let ``chance is the same under one seed and differs under another`` () =
    let part = sixteen |> Part.chanceAt 7<step> 40<pct> |> Part.humanise 8<ms> 50<pct>
    agree (seededEvents 7UL 400 part, seededEvents 7UL 400 part)
    differ (seededEvents 7UL 400 part, seededEvents 8UL 400 part)

[<Fact>]
/// <summary>
/// A mutation of nought per cent changes nothing.
/// </summary>
let ``mutating at nought per cent changes nothing`` () =
    agree (onsetsOf 0 8 (fourNotes |> Notes.on pluck), fourNotes |> Notes.on pluck |> Part.mutate 0<pct> |> onsetsOf 0 8)

[<Fact>]
/// <summary>
/// A mutation of a hundred per cent makes each note the one before it in the bar, the first taking the last.
/// </summary>
let ``mutating at a hundred per cent shifts the notes by one place round the bar`` () =
    let expected = [ A4; A3; E4; C4 ] |> List.mapi (fun index note -> Sounded(pluck, note), whole index)
    agree (expected, fourNotes |> Notes.on pluck |> Part.mutate 100<pct> |> onsetsOf 0 4)

[<Fact>]
/// <summary>
/// Mutating hits changes nothing, since every hit is the same.
/// </summary>
let ``mutating at a hundred per cent leaves hits as they are`` () =
    agree (onsetsOf 0 4 sixteen, sixteen |> Part.mutate 100<pct> |> onsetsOf 0 4)

[<Fact>]
/// <summary>
/// Humanising at a hundred per cent nudges every event by no more than the milliseconds given, in exact thousandths.
/// </summary>
let ``humanising at a hundred per cent nudges every event within the milliseconds`` () =
    let nudges = sixteen |> Part.humanise 8<ms> 100<pct> |> soundingEvents 0UL 40 |> List.map _.Nudge
    Assert.Equal(160, List.length nudges)
    Assert.All(nudges, fun nudge -> Assert.True(Rational.compare nudge (whole 8) <= 0 && Rational.compare nudge (whole -8) >= 0))
    Assert.True(nudges |> List.exists (fun nudge -> nudge <> whole 0))

[<Fact>]
/// <summary>
/// Humanising at nought per cent nudges nothing.
/// </summary>
let ``humanising at nought per cent leaves every nudge at nought`` () =
    let nudges = sixteen |> Part.humanise 8<ms> 0<pct> |> soundingEvents 0UL 40 |> List.map _.Nudge
    agree (List.replicate 160 (whole 0), nudges)

[<Fact>]
/// <summary>
/// A share above a hundred is refused with the verb and the number.
/// </summary>
let ``swinging at a hundred and twenty per cent is a fault`` () =
    agree ([ Refused("Part.swing", PercentOutOfRange 120) ], faultsOf (bar8 |> Part.swing 120<pct>))

[<Fact>]
/// <summary>
/// A share below nought is refused with the verb and the number.
/// </summary>
let ``swinging at minus one per cent is a fault`` () =
    agree ([ Refused("Part.swing", PercentOutOfRange -1) ], faultsOf (bar8 |> Part.swing -1<pct>))

[<Fact>]
/// <summary>
/// Steps are counted from one: step nought is refused.
/// </summary>
let ``a chance at step nought is a fault`` () =
    agree ([ Refused("Part.chanceAt", StepBelowOne 0) ], faultsOf (sixteen |> Part.chanceAt 0<step> 40<pct>))

[<Fact>]
/// <summary>
/// Two seconds of nudge is more than a human plays out of time and is refused.
/// </summary>
let ``humanising by two thousand milliseconds is a fault`` () =
    agree ([ NudgeOutOfRange 2000 ], faultsOf (sixteen |> Part.humanise 2000<ms> 10<pct>))

[<Fact>]
/// <summary>
/// A bad step and a bad share on one verb are both reported.
/// </summary>
let ``a bad step and a bad share are reported together`` () =
    agree
        ([ Refused("Part.chanceAt", PercentOutOfRange 101); Refused("Part.chanceAt", StepBelowOne 0) ],
         faultsOf (sixteen |> Part.chanceAt 0<step> 101<pct>))

[<Fact>]
/// <summary>
/// Two bad verbs on one part give both faults, the later verb's first as with every verb that joins faults.
/// </summary>
let ``two bad verbs on one part give both faults`` () =
    let faulty = bar8 |> Part.swing 120<pct> |> Part.humanise 2000<ms> 10<pct>
    agree ([ NudgeOutOfRange 2000; Refused("Part.swing", PercentOutOfRange 120) ], faultsOf faulty)

[<Fact>]
/// <summary>
/// A verb applied to a part that already has a fault keeps that fault with its own.
/// </summary>
let ``a verb on a faulty part keeps the earlier fault`` () =
    agree ([ Refused("Part.mutate", PercentOutOfRange 200); NoNotes "Notes.on" ], faultsOf ([] |> Notes.on pluck |> Part.mutate 200<pct>))

[<Fact>]
/// <summary>
/// Two parts made in the same way with the same verbs are equal, and another share makes another part.
/// </summary>
let ``parts with the same groove are equal and another share is another part`` () =
    agree (bar8 |> Part.swing 58<pct>, bar8 |> Part.swing 58<pct>)
    differ (bar8 |> Part.swing 58<pct>, bar8 |> Part.swing 59<pct>)
    differ (bar8 |> Part.swing 58<pct>, bar8 |> Part.ghosts 58<pct>)

[<Fact>]
/// <summary>
/// The verbs of groove accept a part that is a section, and the section still ends where it did.
/// </summary>
let ``swinging a section keeps its end`` () =
    let section = [ bar8 |> Part.swing 58<pct> ] |> Bars.together 2<bar>
    agree (Finite(beatsLong 8), extentOf section)
    agree (16, beatsOf 0 8 section |> List.length)
