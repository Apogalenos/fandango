module Fandango.Written.Tests.SectionsTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Written.Tests.Fixtures

/// <summary>
/// The extent of a part that can be played.
/// </summary>
/// <param name="part">The part.</param>
/// <returns>Its extent.</returns>
let extentOf part =
    match part with
    | Part.Playable pattern -> Pattern.extent pattern
    | Part.Faulty faults -> failwith $"{faults}"

[<Fact>]
/// <summary>
/// Four bars together are sixteen beats.
/// </summary>
let ``four bars together have an extent of sixteen beats`` () =
    agree (Finite(beatsLong 16), [ fourNotes |> Notes.on pluck ] |> Bars.together 4<bar> |> extentOf)

[<Fact>]
/// <summary>
/// A note that is still sounding where the section ends is cut there, and nothing sounds after.
/// </summary>
let ``a note across the end of a section is cut there and nothing follows`` () =
    let section = [ fourNotes |> Notes.on pluck |> Part.shift 0.5<beat> ] |> Bars.together 4<bar>
    let last = eventsOf 15 16 section |> List.last
    agree ((rat 31 2, rat 33 2), (let (Span.Bounds(a, b)) = last.Whole in a, b))
    agree ((rat 31 2, whole 16), (let (Span.Bounds(a, b)) = last.Part in a, b))
    agree ([], eventsOf 16 32 section)

[<Fact>]
/// <summary>
/// A section of no bars is refused, together with the faults of its parts.
/// </summary>
let ``a section of nought bars is a fault with the faults of its parts`` () =
    let section = [ [] |> Notes.on pluck ] |> Bars.together 0<bar>
    agree ([ BarsBelowOne("Bars.together", 0); NoNotes "Notes.on" ], faultsOf section)

[<Fact>]
/// <summary>
/// A section of no parts is a fault.
/// </summary>
let ``a section of no parts is a fault`` () =
    agree ([ NothingToPlay "Bars.together" ], faultsOf (Bars.together 2<bar> []))

[<Fact>]
/// <summary>
/// Sections in order: the second begins where the first ends, and its events come from the second child.
/// </summary>
let ``sections in order start one after another`` () =
    let first = [ fourNotes |> Notes.on pluck ] |> Bars.together 2<bar>
    let second = [ [ C4 ] |> Notes.on bass ] |> Bars.together 1<bar>
    let both = Bars.inOrder [ first; second ]
    agree (Finite(beatsLong 12), extentOf both)
    let opening = eventsOf 8 12 both |> List.head
    agree ((Sounded(bass, C4), whole 8), (opening.Value, (let (Span.Bounds(a, _)) = opening.Whole in a)))
    agree (Child 1, List.head opening.Identity.Path)

/// <summary>
/// What sounds in the first beats of a part and the beats each begins and ends at.
/// </summary>
/// <param name="beats">The beats asked for.</param>
/// <param name="part">The part.</param>
/// <returns>The strikes with the piece of time each is heard for.</returns>
let private heard beats part =
    eventsOf 0 beats part
    |> List.map (fun event ->
        let (Span.Bounds(from, until)) = event.Part
        event.Value, from, until)

[<Fact>]
/// <summary>
/// A part that repeats for ever is played through once, and the next follows.
/// </summary>
let ``a part that repeats for ever plays once through and the next follows`` () =
    let melody = [ A3; C4 ] |> Notes.on pluck
    let short = [ E4 ] |> Notes.on bass |> fun part -> [ part ] |> Bars.together 1<bar>
    let ordered = [ melody; short; melody ] |> Bars.inOrder
    agree (Finite(beatsLong 12), extentOf ordered)

    agree (
        [ Sounded(pluck, A3), whole 0, whole 2
          Sounded(pluck, C4), whole 2, whole 4
          Sounded(bass, E4), whole 4, whole 8
          Sounded(pluck, A3), whole 8, whole 10
          Sounded(pluck, C4), whole 10, whole 12 ],
        heard 20 ordered
    )

[<Fact>]
/// <summary>
/// Once through is counted from the music itself, whatever was done to the part.
/// </summary>
let ``once through is a whole round of what is heard`` () =
    let melody = fourNotes |> Notes.on pluck
    let three = "a3 c4 e4" |> Notes.over 3<beat> bass
    let reach part = [ part ] |> Bars.inOrder |> extentOf
    agree (Finite(beatsLong 3), reach three)
    agree (Finite(beatsLong 4), [ three; melody ] |> Parts.together |> reach)
    agree (Finite(beatsLong 12), melody |> Part.from 3<bar> |> reach)
    agree (Finite(beatsLong 8), melody |> Part.order [ 1<bar>; 1<bar> ] |> reach)

    [ Part.turn 1<step>; Part.shift 0.5<beat>; Part.shift -0.5<beat>; Part.slip 1<step> 1<bar>; Part.swing 60<pct>; Part.steer Port.cutoff (Flow.rise 400.0<Hz> 900.0<Hz> 8<bar>) ]
    |> List.iter (fun change -> agree (Finite(beatsLong 4), melody |> change |> reach))

[<Fact>]
/// <summary>
/// A section that ends is left as long as it was made, and the faults of every part are still told.
/// </summary>
let ``sections keep their bars and faults are still told`` () =
    let section = [ [ A3 ] |> Notes.on pluck ] |> Bars.together 3<bar>
    agree (Finite(beatsLong 12), [ section ] |> Bars.inOrder |> extentOf)
    agree ([ NoNotes "Notes.on" ], [ section; [ A3 ] |> Notes.on pluck; [] |> Notes.on pluck ] |> Bars.inOrder |> faultsOf)

[<Fact>]
/// <summary>
/// Sections built twice in the same way are equal.
/// </summary>
let ``sections made the same way are equal`` () =
    let build () = Bars.inOrder [ [ fourNotes |> Notes.on pluck ] |> Bars.together 2<bar> ]
    agree (build (), build ())
