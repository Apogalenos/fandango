namespace Fandango

open Fonia
open Fonia.Music
open Fandango.Kernel

/// <summary>
/// A stretch of a pedal in beats of the piece.
/// </summary>
type internal Pressed =
    {
        /// The beat it goes down.
        Presses: Rational
        /// The beat it comes up.
        Lifts: Rational
        /// Whether it was down until it was pressed.
        Repressed: bool
        /// Whether it goes down again as it comes up.
        Followed: bool
    }

module internal Manners =

    /// <summary>
    /// The beat an event starts at.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>The beat.</returns>
    let private startOf event =
        let (Span.Bounds(start, _)) = event.Whole
        start

    /// <summary>
    /// The outermost manner that a reading finds something in.
    /// </summary>
    /// <param name="read">The reading of a manner and its origin.</param>
    /// <param name="event">The event.</param>
    /// <returns>What was read, or nothing.</returns>
    let private outermost read event = event.Manners |> List.rev |> List.tryPick read

    /// <summary>
    /// How hard an event is played.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>The share written for the step it starts in, from nought to one, or nothing when none is written.</returns>
    let strength event =
        event
        |> outermost (fun placed ->
            match placed.Manner with
            | Strengths(round, shares) ->
                let into = Time.modulo (Rational.subtract (startOf event) placed.Origin) round
                shares |> List.tryFindBack (fun (at, _) -> Rational.compare at into <= 0) |> Option.bind snd
            | Pedalling _
            | Volume _
            | Placement _
            | Gliding _ -> None)
        |> Option.map (fun share -> float share / 100.0)

    /// <summary>
    /// How many decibels louder an event is than its part would be.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>The decibels, nought when no volume is given.</returns>
    let volume event =
        event
        |> outermost (fun placed ->
            match placed.Manner with
            | Volume decibels -> Some decibels
            | Strengths _
            | Pedalling _
            | Placement _
            | Gliding _ -> None)
        |> Option.defaultValue 0.0

    /// <summary>
    /// Where an event is heard from.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>The voyage its part is on and the beat the voyage began at, or nothing when its part has no place.</returns>
    let placement event =
        event
        |> outermost (fun placed ->
            match placed.Manner with
            | Placement stand -> Some(stand, placed.Origin)
            | Strengths _
            | Pedalling _
            | Volume _
            | Gliding _ -> None)

    /// <summary>
    /// How long the sound of a strike takes to reach a new place.
    /// </summary>
    /// <param name="event">The strike.</param>
    /// <returns>The beats: nought when it is there at once.</returns>
    let glide event =
        event
        |> outermost (fun placed ->
            match placed.Manner with
            | Gliding beats -> Some beats
            | Strengths _
            | Pedalling _
            | Volume _
            | Placement _ -> None)
        |> Option.defaultValue Rational.zero

    /// <summary>
    /// An event that no longer says where it is heard from.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>The event, the same otherwise.</returns>
    let unplaced event =
        { event with
            Manners =
                event.Manners
                |> List.filter (fun placed ->
                    match placed.Manner with
                    | Placement _
                    | Gliding _ -> false
                    | Strengths _
                    | Pedalling _
                    | Volume _ -> true) }

    /// <summary>
    /// Whether a pedal is written for an event.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>True when it is.</returns>
    let isPedalled event =
        event.Manners
        |> List.exists (fun placed ->
            match placed.Manner with
            | Pedalling _ -> true
            | Strengths _
            | Volume _
            | Placement _
            | Gliding _ -> false)

    /// <summary>
    /// The stretches of the pedal written for an event that reach into a stretch of time.
    /// </summary>
    /// <param name="from">The first beat of the time.</param>
    /// <param name="until">The beat it ends at.</param>
    /// <param name="event">The event.</param>
    /// <returns>The stretches, in beats of the piece.</returns>
    let pressed from until event =
        event
        |> outermost (fun placed ->
            match placed.Manner with
            | Pedalling(round, stretches) ->
                let (Length.Duration size) = round
                let roundAt beat = Time.floor (Rational.subtract beat placed.Origin) round

                [ roundAt from .. roundAt until ]
                |> List.collect (fun number ->
                    let origin = Rational.add placed.Origin (Rational.multiply (Rational.ofInteger number) size)

                    stretches
                    |> List.map (fun stretch ->
                        { Presses = Rational.add origin stretch.Down
                          Lifts = Rational.add origin stretch.Up
                          Repressed = stretch.Changed
                          Followed = stretch.Again }))
                |> List.filter (fun found -> Rational.compare found.Presses until < 0 && Rational.compare found.Lifts from > 0)
                |> Some
            | Strengths _
            | Volume _
            | Placement _
            | Gliding _ -> None)
        |> Option.defaultValue []

    /// <summary>
    /// A sound made louder by decibels, or left the very same when there are none.
    /// </summary>
    /// <param name="decibels">The decibels.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound.</returns>
    let louder decibels sound =
        match decibels = 0.0 with
        | true -> sound
        | false -> sound |> Synth.level (10.0 ** (decibels / 20.0))

    /// <summary>
    /// A sound as an event plays it: at the share of its level that is written, and at the volume of its part.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound, the very same when nothing is written.</returns>
    let onSound event sound =
        match strength event with
        | None -> sound
        | Some share -> sound |> Synth.level share
        |> louder (volume event)
