namespace Fandango

open Fonia
open Fonia.Music
open Fandango.Kernel

module internal Moving =

    /// <summary>
    /// What a control holds just before an act begins to move it: the value a move starts from, or the act itself when it is not a move with a start.
    /// </summary>
    /// <param name="act">The act.</param>
    /// <returns>The act that holds the value.</returns>
    let private before act =
        match act with
        | Act.Towards(steered, { JourneyStart = Some start }) -> Act.Set(steered, Fonia.Flow.Expression.Constant start)
        | Act.Towards(_, { JourneyStart = None })
        | Act.Set _
        | Act.Modulate _
        | Act.Bend _
        | Act.Unmodulate _ -> act

    /// <summary>
    /// The value a share of the way along a straight move.
    /// </summary>
    /// <param name="share">The share, from nought to one.</param>
    /// <param name="start">Where the move starts.</param>
    /// <param name="aim">Where it ends.</param>
    /// <returns>The value.</returns>
    let private along share start aim =
        match start, aim with
        | Fonia.Flow.Number.Number first, Fonia.Flow.Number.Number last ->
            Fonia.Flow.Number.ofFloat (first + (last - first) * share)

    /// <summary>
    /// What is left of an act that began some beats ago.
    /// </summary>
    /// <param name="elapsed">The beats since it began.</param>
    /// <param name="act">The act.</param>
    /// <returns>A move from where it has got to over the beats that remain, the value it ended at when it is over, or the act itself when it is not a move over beats.</returns>
    let private remaining elapsed act =
        match act with
        | Act.Towards(steered, ({ JourneyStart = Some start; JourneyLasting = Some(Interval.Beats beats) } as journey)) ->
            match beats - elapsed with
            | left when left > 0.0<beat> ->
                Act.Towards(
                    steered,
                    { journey with
                        JourneyStart = Some(along (elapsed / beats) start journey.JourneyAim)
                        JourneyLasting = Some(Interval.Beats left) }
                )
            | _ -> Act.Set(steered, Fonia.Flow.Expression.Constant journey.JourneyAim)
        | Act.Towards _
        | Act.Set _
        | Act.Modulate _
        | Act.Bend _
        | Act.Unmodulate _ -> act

    /// <summary>
    /// Acts as a phrase that starts at nought hears them: those that began before nought are replaced by what is left of the last of them.
    /// </summary>
    /// <param name="acts">The acts in order, each at its beat, which may be below nought.</param>
    /// <returns>The acts, none before nought.</returns>
    let private fromNought acts =
        let earlier, later = acts |> List.partition (fun (at, _) -> at < 0.0<beat>)

        let left =
            earlier
            |> List.tryLast
            |> Option.map (fun (at, act) -> 0.0<beat>, remaining (-at) act)
            |> Option.toList

        left @ later

    /// <summary>
    /// The acts that a phrase is long enough to reach.
    /// </summary>
    /// <param name="phrase">The phrase.</param>
    /// <param name="acts">The acts, each at its beat.</param>
    /// <returns>The acts up to the phrase's end, or all of them when the phrase has no length to compare with.</returns>
    let private reached phrase acts =
        match Phrase.length phrase with
        | Error _ -> acts
        | Ok length ->
            acts
            |> List.filter (fun (at, _) ->
                match Beats.position at with
                | Ok position -> Beats.compare position length <= 0
                | Error _ -> true)

    /// <summary>
    /// The acts of a steering at the beats they are written at, with the first value held from nought when music sounds before the origin.
    /// </summary>
    /// <param name="earliest">The beat of the first note steered.</param>
    /// <param name="steering">The steering.</param>
    /// <returns>The acts, or the fault of a beat too large to be a float.</returns>
    let private placed earliest steering =
        let at beat = Time.toFloat beat |> Result.map (fun found -> found * 1.0<beat>)

        steering.Acts
        |> List.map (fun (after, act) -> at (Rational.add steering.Origin after) |> Result.map (fun beat -> beat, act))
        |> List.foldBack (fun one rest -> Result.bind (fun acts -> one |> Result.map (fun act -> act :: acts)) rest)
        <| Ok []
        |> Result.map (fun acts ->
            match acts with
            | (first, act) :: _ when first > earliest -> (0.0<beat>, before act) :: acts
            | _ -> fromNought acts)

    /// <summary>
    /// The steerings that count, when a control is steered more than once: the outermost.
    /// </summary>
    /// <param name="steerings">The steerings, the innermost first.</param>
    /// <returns>The steerings that no steering outside them replaces, the innermost first.</returns>
    let private counting steerings =
        let controls steering = steering.Acts |> List.map (snd >> Act.steered)

        List.foldBack
            (fun steering kept ->
                match controls steering |> List.exists (fun control -> kept |> List.collect controls |> List.contains control) with
                | true -> kept
                | false -> steering :: kept)
            steerings
            []

    /// <summary>
    /// Notes that share what steers them as one steered phrase, so that a note that begins during a movement takes it up where it is.
    /// </summary>
    /// <param name="steerings">What steers them, the innermost first.</param>
    /// <param name="notes">The notes and hits, each at its beat; at least one.</param>
    /// <returns>The phrase, or the fault of a beat too large to be a float.</returns>
    /// <remarks>An act later than the end of the last note is left out: Fonia refuses it, and a hit has no length to reach it with.</remarks>
    let steered steerings notes =
        let phrase = Phrase.at notes
        let earliest = notes |> List.map fst |> List.min

        counting steerings
        |> List.fold
            (fun carried steering ->
                carried
                |> Result.bind (fun phrase ->
                    placed earliest steering
                    |> Result.map (fun acts -> phrase |> Phrase.steer (reached phrase acts))))
            (Ok phrase)

    /// <summary>
    /// A note with what steers it alone put on it, counted from its own start, and what steers it together with others left to be put on them all.
    /// </summary>
    /// <param name="start">The beat the note is written at.</param>
    /// <param name="steerings">What steers it, the innermost first.</param>
    /// <param name="phrase">The note as a phrase from nought.</param>
    /// <returns>The steerings left and the phrase, or the fault of a beat too large to be a float.</returns>
    /// <remarks>A note moved by a nudge takes its own steerings along this way, wherever it is then placed.</remarks>
    let onItsNote start steerings phrase =
        let own, shared = steerings |> List.partition (fun steering -> steering.Keeping = ToItsNote)

        match counting steerings |> List.filter (fun steering -> List.contains steering own) with
        | [] -> Ok(shared, phrase)
        | heard ->
            steered (heard |> List.map (fun steering -> { steering with Origin = Rational.subtract steering.Origin start })) [ 0.0<beat>, phrase ]
            |> Result.map (fun carried -> shared, carried)
