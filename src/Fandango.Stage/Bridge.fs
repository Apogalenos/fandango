namespace Fandango.Stage

open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives

/// <summary>
/// The numbers given so far to what one running engine was sent.
/// </summary>
type Numbering =
    {
        /// The sounds the engine holds, with the number of each.
        Held: (Voiced * DefinitionId) list
        /// How many notes were numbered.
        Notes: int64
        /// How many events were numbered.
        Sent: int64
        /// How many passages were joined.
        Joined: int
    }

module Bridge =

    let unnumbered = { Held = []; Notes = 0L; Sent = 0L; Joined = 0 }

    /// <summary>
    /// The sounds of a passage as the engine knows them, those it holds already by the number they have.
    /// </summary>
    /// <param name="making">The passage.</param>
    /// <param name="numbering">The numbers given so far.</param>
    /// <returns>All the sounds held, those that are new, and the engine's number of each of the passage's own.</returns>
    let private admitted making numbering =
        making.Timbres
        |> List.fold
            (fun (held, fresh, table) voice ->
                match held |> List.tryFind (fun (known, _) -> known.Ready.Release = voice.Ready.Release && known.Written = voice.Written) with
                | Some(_, number) -> held, fresh, Map.add voice.Local number table
                | None ->
                    let number = DefinitionId(int64 (List.length held) + 1L)
                    let named = { voice.Ready with Named = { voice.Ready.Named with Id = number } }
                    (voice, number) :: held, named :: fresh, Map.add voice.Local number table)
            (numbering.Held, [], Map.empty)

    /// <summary>
    /// An event by the engine's numbers.
    /// </summary>
    /// <param name="sound">The engine's number of a sound.</param>
    /// <param name="note">The engine's number of a note.</param>
    /// <param name="bus">The engine's name of a bus.</param>
    /// <param name="event">The event by the passage's own numbers.</param>
    /// <returns>The event.</returns>
    let private renamed sound note bus event =
        let target found =
            match found with
            | TargetInstance instance -> TargetInstance(note instance)
            | TargetBus name -> TargetBus(bus name)

        let place found =
            match found with
            | Main -> Main
            | Bus name -> Bus(bus name)

        let stamp found =
            match found with
            | Unstamped -> Unstamped
            | Stamped(definition, revision) -> Stamped(sound definition, revision)

        match event with
        | StartInstance(definition, instance, arguments) -> StartInstance(sound definition, note instance, arguments)
        | StartPlaced(definition, instance, arguments, point) -> StartPlaced(sound definition, note instance, arguments, point)
        | SetParameter(instance, parameter, value) -> SetParameter(note instance, parameter, value)
        | RampParameter(instance, parameter, aim, lasting) -> RampParameter(note instance, parameter, aim, lasting)
        | ReleaseInstance instance -> ReleaseInstance(note instance)
        | ReplaceDefinition(definition, key) -> ReplaceDefinition(sound definition, { key with Id = sound key.Id })
        | SetPlace(instance, point) -> SetPlace(note instance, point)
        | RampPlace(instance, point, lasting) -> RampPlace(note instance, point, lasting)
        | SendFlow(instance, parameter, layer, flow, kind, stamped) -> SendFlow(note instance, parameter, layer, flow, kind, stamp stamped)
        | DeclareBus(name, effect, output) -> DeclareBus(bus name, sound effect, place output)
        | RouteInstance(instance, output) -> RouteInstance(note instance, place output)
        | RemoveBus name -> RemoveBus(bus name)
        | RemoveModulation(instance, parameter, layer) -> RemoveModulation(note instance, parameter, layer)
        | WithdrawPending targets -> WithdrawPending(Set.map target targets)
        | SetLevel(found, level) -> SetLevel(target found, level)
        | RampLevel(found, level, lasting) -> RampLevel(target found, level, lasting)

    /// <summary>
    /// The notes an event starts.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>The number of the note, or nought when it starts none.</returns>
    let private started event =
        Targeting.named event
        |> List.map (fun target ->
            match target with
            | TargetInstance(InstanceId number) -> number
            | TargetBus _ -> 0L)
        |> List.fold max 0L

    /// <summary>
    /// A passage joined to all that the engine was sent before it.
    /// </summary>
    /// <remarks>
    /// The temporary bridge over what Fonia has no function for yet: it numbers the notes, sounds and buses of every phrase from one, so a phrase compiled by itself is given the numbers that follow. This file goes when Fonia compiles a phrase into a running engine.
    /// </remarks>
    /// <param name="at">The sample at which its bar starts.</param>
    /// <param name="making">The passage, prepared.</param>
    /// <param name="numbering">The numbers given so far.</param>
    /// <returns>The numbers with the passage's, the sounds the engine does not hold yet, and the events by the engine's numbers and samples.</returns>
    /// <example><code>Bridge.unnumbered |> Bridge.joined 48000L making</code></example>
    let joined at making numbering =
        let held, fresh, table = numbering |> admitted making
        let sound local = table |> Map.tryFind local |> Option.defaultValue local
        let note (InstanceId number) = InstanceId(numbering.Notes + number)
        let bus (BusName name) = BusName $"{name}-{numbering.Joined}"

        let events =
            making.Events
            |> List.map (fun event ->
                { At = max 0L<sample> (event.At + at * 1L<sample>)
                  Sequence = event.Sequence + numbering.Sent
                  Event = renamed sound note bus event.Event })

        { Held = held
          Notes = numbering.Notes + (making.Events |> List.map (_.Event >> started) |> List.fold max 0L)
          Sent = numbering.Sent + (making.Events |> List.map _.Sequence |> List.fold max 0L)
          Joined = numbering.Joined + 1 },
        List.rev fresh,
        events
