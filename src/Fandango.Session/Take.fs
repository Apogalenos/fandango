namespace Fandango.Session

open Fonia.Music
open Fandango.Kernel

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Take =

    /// <summary>
    /// The places that a decision puts a part into.
    /// </summary>
    /// <param name="decision">The decision.</param>
    /// <returns>The places, none for a decision that puts no part anywhere.</returns>
    let private entering decision =
        match decision with
        | Played(slot, _)
        | Changed(slot, _)
        | Onced(slot, _) -> [ slot ]
        | Committed pairs -> pairs |> List.map fst
        | Stopped _
        | Reverted _
        | Gated _
        | Spotlit _
        | Levelled _
        | Retimed _ -> []

    /// <summary>
    /// The level that a decision sets, with its place.
    /// </summary>
    /// <param name="decision">The decision.</param>
    /// <returns>The place and the level, or nothing for a decision that sets no level.</returns>
    let private levelling decision =
        match decision with
        | Levelled(slot, gain) -> Some(slot, gain)
        | Played _
        | Changed _
        | Onced _
        | Stopped _
        | Reverted _
        | Gated _
        | Spotlit _
        | Retimed _
        | Committed _ -> None

    /// <summary>
    /// The pace that a decision sets.
    /// </summary>
    /// <param name="decision">The decision.</param>
    /// <returns>The pace, or nothing for a decision that sets none.</returns>
    let private pacing decision =
        match decision with
        | Retimed pace -> Some pace
        | Played _
        | Changed _
        | Onced _
        | Stopped _
        | Reverted _
        | Gated _
        | Spotlit _
        | Levelled _
        | Committed _ -> None

    /// <summary>
    /// The moments of a take in the order they were given.
    /// </summary>
    /// <param name="take">The take.</param>
    /// <returns>The moments, the oldest first.</returns>
    /// <example><code>{ Moments = [] } |> Take.inOrder</code></example>
    let inOrder take = List.rev take.Moments

    /// <summary>
    /// The session that a take decided, run again from nothing.
    /// </summary>
    /// <param name="seed">The seed of the chance in the parts.</param>
    /// <param name="take">The take.</param>
    /// <returns>The session in which every moment landed where it landed, taking the position handed as nought: a take records what was decided, not how far the session had read ahead.</returns>
    /// <example><code>{ Moments = [] } |> Take.replay (Seed 0UL)</code></example>
    let replay seed take =
        take |> inOrder |> List.fold (fun session moment -> Session.land moment session) (Session.empty seed)

    /// <summary>
    /// The beat at which a place first had a part put into it.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <param name="take">The take.</param>
    /// <returns>The landing of the first moment that put a part into the place, or nothing when none did.</returns>
    /// <example><code>Slot.named "bass" |> Result.map (fun slot -> { Moments = [] } |> Take.entered slot)</code></example>
    let entered slot take =
        take
        |> inOrder
        |> List.tryPick (fun moment ->
            match entering moment.Applied |> List.contains slot with
            | true -> Some moment.Lands
            | false -> None)

    /// <summary>
    /// The levels given to a place and the beats they landed at.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <param name="take">The take.</param>
    /// <returns>The landing and the level of each, the oldest first.</returns>
    /// <example><code>Slot.named "bass" |> Result.map (fun slot -> { Moments = [] } |> Take.levels slot)</code></example>
    let levels slot take =
        take
        |> inOrder
        |> List.choose (fun moment ->
            match levelling moment.Applied with
            | Some(held, gain) when held = slot -> Some(moment.Lands, gain)
            | Some _
            | None -> None)

    /// <summary>
    /// The paces given and the beats they landed at.
    /// </summary>
    /// <param name="take">The take.</param>
    /// <returns>The landing and the pace of each, the oldest first.</returns>
    /// <example><code>{ Moments = [] } |> Take.tempos</code></example>
    let tempos take =
        take
        |> inOrder
        |> List.choose (fun moment -> pacing moment.Applied |> Option.map (fun pace -> moment.Lands, pace))
