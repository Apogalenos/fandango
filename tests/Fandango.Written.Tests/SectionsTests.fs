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

[<Fact>]
/// <summary>
/// A part that never ends cannot be followed by another, and the fault names its position with the other faults of the list.
/// </summary>
let ``an endless part among sections is a fault with its position`` () =
    let section = [ [ A3 ] |> Notes.on pluck ] |> Bars.together 1<bar>
    let faulty = Bars.inOrder [ section; [ A3 ] |> Notes.on pluck; [] |> Notes.on pluck ]
    agree ([ NoNotes "Notes.on"; EndlessInOrder 2 ], faultsOf faulty)

[<Fact>]
/// <summary>
/// Sections built twice in the same way are equal.
/// </summary>
let ``sections made the same way are equal`` () =
    let build () = Bars.inOrder [ [ fourNotes |> Notes.on pluck ] |> Bars.together 2<bar> ]
    agree (build (), build ())
