namespace Fandango.Session

open Fonia.Music

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Placement =

    let empty = { Plans = []; Past = []; Gates = []; Gains = [] }

    /// <summary>
    /// What a place plays at a beat.
    /// </summary>
    /// <param name="beat">The beat.</param>
    /// <param name="placement">The place's holdings.</param>
    /// <returns>The plan in force, which is silence when none was ever given.</returns>
    /// <example><code>Placement.empty |> Placement.planAt Rational.zero</code></example>
    let planAt beat placement =
        Timeline.at beat placement.Plans |> Option.defaultValue Silent

    /// <summary>
    /// Whether a place is let through at a beat.
    /// </summary>
    /// <param name="beat">The beat.</param>
    /// <param name="placement">The place's holdings.</param>
    /// <returns>The gate in force, open when none was ever given.</returns>
    /// <example><code>Placement.empty |> Placement.gateAt Rational.zero</code></example>
    let gateAt beat placement =
        Timeline.at beat placement.Gates |> Option.defaultValue Open

    /// <summary>
    /// How loud a place is at a beat.
    /// </summary>
    /// <param name="beat">The beat.</param>
    /// <param name="placement">The place's holdings.</param>
    /// <returns>The level in force in decibels, nought when none was ever given.</returns>
    /// <example><code>Placement.empty |> Placement.gainAt Rational.zero</code></example>
    let gainAt beat placement =
        Timeline.at beat placement.Gains |> Option.defaultValue 0.0<Fonia.dB>

    /// <summary>
    /// A plan that takes effect at a beat, the plan it replaces kept for an undo.
    /// </summary>
    /// <param name="landing">The beat at which the plan takes effect.</param>
    /// <param name="plan">The plan.</param>
    /// <param name="placement">The place's holdings.</param>
    /// <returns>The holdings with the plan from the landing on and the replaced plan on top of the past.</returns>
    /// <example><code>Placement.empty |> Placement.entered Rational.zero Silent</code></example>
    let entered landing plan placement =
        { placement with
            Plans = Timeline.set landing plan placement.Plans
            Past = planAt landing placement :: placement.Past }

    /// <summary>
    /// The previous decision brought back at a beat.
    /// </summary>
    /// <param name="landing">The beat at which the plan takes effect.</param>
    /// <param name="placement">The place's holdings.</param>
    /// <returns>The holdings with the newest plan of the past in force from the landing on and taken off the past, or nothing when the past is empty.</returns>
    /// <example><code>Placement.empty |> Placement.reverted Rational.zero</code></example>
    let reverted landing placement =
        match placement.Past with
        | [] -> None
        | previous :: older ->
            Some { placement with Plans = Timeline.set landing previous placement.Plans; Past = older }

    /// <summary>
    /// A plan that holds from a beat to a later one, where the plan that would have been in force comes back; the past is untouched.
    /// </summary>
    /// <param name="landing">The beat at which the plan takes effect.</param>
    /// <param name="returning">The beat at which the plan in force then comes back.</param>
    /// <param name="plan">The plan for the stretch.</param>
    /// <param name="placement">The place's holdings.</param>
    /// <returns>The holdings with the plan from the landing and the plan that was to hold at the returning beat from there.</returns>
    /// <example><code>Placement.empty |> Placement.glanced Rational.zero (Rational.ofInteger 4I) Silent</code></example>
    let glanced landing returning plan placement =
        let restored = planAt returning placement

        { placement with
            Plans = placement.Plans |> Timeline.set landing plan |> Timeline.set returning restored }

    /// <summary>
    /// The other gate than the one in force at a beat.
    /// </summary>
    /// <param name="landing">The beat.</param>
    /// <param name="placement">The place's holdings.</param>
    /// <returns>Muted when the place is let through then, open when it is muted.</returns>
    /// <example><code>Placement.empty |> Placement.flipped Rational.zero</code></example>
    let flipped landing placement =
        match gateAt landing placement with
        | Open -> Muted
        | Muted -> Open

    /// <summary>
    /// The gate flipped from a beat on.
    /// </summary>
    /// <param name="landing">The beat.</param>
    /// <param name="placement">The place's holdings.</param>
    /// <returns>The holdings with the other gate from the landing on.</returns>
    /// <example><code>Placement.empty |> Placement.toggled Rational.zero</code></example>
    let toggled landing placement =
        { placement with Gates = Timeline.set landing (flipped landing placement) placement.Gates }

    /// <summary>
    /// A level from a beat on.
    /// </summary>
    /// <param name="landing">The beat.</param>
    /// <param name="gain">The level in decibels.</param>
    /// <param name="placement">The place's holdings.</param>
    /// <returns>The holdings with the level from the landing on.</returns>
    /// <example><code>Placement.empty |> Placement.levelled Rational.zero -3.0&lt;Fonia.dB&gt;</code></example>
    let levelled landing gain placement =
        { placement with Gains = Timeline.set landing gain placement.Gains }

module Soloing =

    /// <summary>
    /// The places singled out at a beat.
    /// </summary>
    /// <param name="beat">The beat.</param>
    /// <param name="entries">The entries of the singled out, ascending.</param>
    /// <returns>The set in force, empty when none was ever given.</returns>
    /// <example><code>[] |> Soloing.at Rational.zero</code></example>
    let at beat entries =
        Timeline.at beat entries |> Option.defaultValue Set.empty

    /// <summary>
    /// What a toggle of a place does at a beat.
    /// </summary>
    /// <param name="landing">The beat.</param>
    /// <param name="slot">The place.</param>
    /// <param name="entries">The entries of the singled out, ascending.</param>
    /// <returns>Singled out when the place was not, out of the spot when it was.</returns>
    /// <example><code>Slot.named "kick" |> Result.map (fun slot -> [] |> Soloing.after Rational.zero slot)</code></example>
    let after landing slot entries =
        match Set.contains slot (at landing entries) with
        | true -> OutOfSpot
        | false -> InSpot

    /// <summary>
    /// A place toggled in the set of the singled out from a beat on.
    /// </summary>
    /// <param name="landing">The beat.</param>
    /// <param name="slot">The place.</param>
    /// <param name="entries">The entries of the singled out, ascending.</param>
    /// <returns>The entries with the toggled set from the landing on.</returns>
    /// <example><code>Slot.named "kick" |> Result.map (fun slot -> [] |> Soloing.toggled Rational.zero slot)</code></example>
    let toggled landing slot entries =
        let held = at landing entries

        let next =
            match after landing slot entries with
            | InSpot -> Set.add slot held
            | OutOfSpot -> Set.remove slot held

        Timeline.set landing next entries
