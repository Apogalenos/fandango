namespace Fandango.Kernel

open System
open Fonia.Music

/// <summary>
/// A spot in the room, in metres from the listener.
/// </summary>
type Spot =
    {
        /// How far to the right, negative to the left.
        Right: float
        /// How far in front, negative behind.
        Front: float
        /// How far above the ears, negative below.
        Above: float
    }

/// <summary>
/// How a voyage feels: where it hurries and where it lingers.
/// </summary>
type Feel =
    | Smooth
    | SpeedingUp
    | SlowingDown
    | Bouncing

/// <summary>
/// Where a sound goes about the listener, over beats counted from the moment it begins.
/// </summary>
type Voyage =
    | Staying of Spot
    | Crossing of start: Spot * finish: Spot * lasting: Rational
    | Turning of centre: Spot * start: Spot * lasting: Rational
    | Following of first: Voyage * next: Voyage
    | Felt of Feel * Voyage
    | Reversed of Voyage
    | Repeating of Voyage

/// <summary>
/// Where the notes of some music stand.
/// </summary>
type Stand =
    | Along of Voyage
    | InTurn of Spot list
    | EachAlong of Voyage

/// <summary>
/// The glide of a sound from where it was to where it should be.
/// </summary>
type Arrival =
    {
        /// Where it was.
        From: Spot
        /// The beat it left.
        Since: float
        /// The beats it takes.
        Lasting: float
    }

/// <summary>
/// Where one note is heard from, at any beat of a song.
/// </summary>
type Way =
    {
        /// The voyage.
        Voyage: Voyage
        /// The beat the voyage began.
        Began: float
        /// The glide onto it, or nothing when the sound was there at once.
        Arrival: Arrival option
    }

module Spot =

    /// <summary>
    /// The side on which a straight way passes the listener.
    /// </summary>
    /// <param name="right">How far to the right its nearest point lies.</param>
    /// <param name="front">How far in front its nearest point lies.</param>
    /// <param name="along">The direction of the way, one metre long: to the right and to the front.</param>
    /// <returns>The direction of the nearest point, one metre long. When the way would go through the listener it passes in front, and one from front to back passes on the right.</returns>
    let private side right front along =
        let ahead, sideways = along
        let away = sqrt (right * right + front * front)

        match away > 0.000001, abs ahead > 0.000001 with
        | true, _ -> right / away, front / away
        | false, true -> -sideways * float (sign ahead), abs ahead
        | false, false -> 1.0, 0.0

    /// <summary>
    /// A spot between two others, on the straight way from one to the other. Where that way would come nearer than a metre it bends round the listener, so that a sound goes past and never through.
    /// </summary>
    /// <param name="share">How far it is from the first to the second: nought is the first, one is the second, and more than one is beyond it.</param>
    /// <param name="first">The first spot.</param>
    /// <param name="second">The second spot.</param>
    /// <returns>The spot. A way that begins or ends nearer than a metre bends at that distance.</returns>
    /// <example><code>({ Right = 0.0; Front = 5.0; Above = 0.0 }, { Right = 0.0; Front = 1.0; Above = 0.0 }) ||> Spot.between 0.5</code></example>
    let between share first second =
        let mixed one other = one + (other - one) * share
        let away right front = sqrt (right * right + front * front)
        let right, front = mixed first.Right second.Right, mixed first.Front second.Front
        let length = away (second.Right - first.Right) (second.Front - first.Front)
        let nearest = [ 1.0; away first.Right first.Front; away second.Right second.Front ] |> List.min

        let bent =
            match length > 0.000001 && away right front < nearest with
            | false -> right, front
            | true ->
                let ahead, sideways = (second.Right - first.Right) / length, (second.Front - first.Front) / length
                let gone = right * ahead + front * sideways
                let out = sqrt (nearest * nearest - gone * gone |> max 0.0)
                let towards, before = side (right - gone * ahead) (front - gone * sideways) (ahead, sideways)
                gone * ahead + out * towards, gone * sideways + out * before

        { Right = fst bent
          Front = snd bent
          Above = mixed first.Above second.Above }

    /// <summary>
    /// A spot in words: thousandths of a metre to the right, in front and above.
    /// </summary>
    /// <param name="spot">The spot.</param>
    /// <returns>The three words.</returns>
    /// <example><code>{ Right = -1.0; Front = 0.0; Above = 0.0 } |> Spot.written</code></example>
    let written spot =
        [ spot.Right; spot.Front; spot.Above ] |> List.map ((*) 1000.0 >> round >> int64 >> string)

module Voyage =

    /// <summary>
    /// How long a voyage takes, a round of it when it goes on for ever.
    /// </summary>
    /// <param name="voyage">The voyage.</param>
    /// <returns>The beats: nought for a sound that stays.</returns>
    /// <example><code>Crossing(far, near, Time.ofInt 16) |> Voyage.lasting</code></example>
    let rec lasting voyage =
        match voyage with
        | Staying _ -> 0.0
        | Crossing(_, _, beats)
        | Turning(_, _, beats) -> beats |> Time.toFloat |> Result.defaultValue 0.0
        | Following(first, next) -> lasting first + lasting next
        | Felt(_, inner)
        | Reversed inner
        | Repeating inner -> lasting inner

    /// <summary>
    /// The share of the way a feel has covered at a share of the time.
    /// </summary>
    /// <param name="feel">The feel.</param>
    /// <param name="share">The share of the time, from nought to one.</param>
    /// <returns>The share of the way: nought at the start and one at the end, and beyond one while it bounces.</returns>
    let private covered feel share =
        match feel with
        | Smooth -> share * share * (3.0 - 2.0 * share)
        | SpeedingUp -> share * share
        | SlowingDown -> 1.0 - (1.0 - share) * (1.0 - share)
        | Bouncing -> 1.0 - exp (-4.0 * share) * cos (2.5 * Math.PI * share)

    /// <summary>
    /// The spot a voyage reaches, on the line of its first or last stretch when the time is before its start or after its end.
    /// </summary>
    /// <param name="gone">The beats since it began.</param>
    /// <param name="voyage">The voyage.</param>
    /// <returns>The spot.</returns>
    let rec private along gone voyage =
        let total = lasting voyage

        let share =
            match total > 0.0 with
            | true -> gone / total
            | false -> 1.0

        match voyage with
        | Staying spot -> spot
        | Crossing(start, finish, _) -> (start, finish) ||> Spot.between share
        | Turning(centre, start, _) ->
            let turned = 2.0 * Math.PI * share
            let right, front = start.Right - centre.Right, start.Front - centre.Front

            { Right = centre.Right + right * cos turned + front * sin turned
              Front = centre.Front + front * cos turned - right * sin turned
              Above = start.Above }
        | Following(first, next) ->
            match gone < lasting first with
            | true -> first |> along gone
            | false -> next |> along (gone - lasting first)
        | Felt(feel, inner) -> inner |> along (total * covered feel (share |> max 0.0 |> min 1.0))
        | Reversed inner -> inner |> along (total - gone)
        | Repeating inner -> inner |> along (total * (share - floor share))

    /// <summary>
    /// The spot a voyage reaches.
    /// </summary>
    /// <param name="gone">The beats since it began.</param>
    /// <param name="voyage">The voyage.</param>
    /// <returns>The spot: where it starts before it begins, and where it ends after it is over.</returns>
    /// <example><code>Crossing({ Right = 0.0; Front = 5.0; Above = 0.0 }, { Right = 0.0; Front = 1.0; Above = 0.0 }, Time.ofInt 16) |> Voyage.at 8.0</code></example>
    let at gone voyage =
        match voyage with
        | Repeating _ -> voyage |> along gone
        | Staying _
        | Crossing _
        | Turning _
        | Following _
        | Felt _
        | Reversed _ -> voyage |> along (gone |> max 0.0 |> min (lasting voyage))

    /// <summary>
    /// A voyage made slower or faster.
    /// </summary>
    /// <param name="factor">What its beats are multiplied by.</param>
    /// <param name="voyage">The voyage.</param>
    /// <returns>The voyage through the same spots.</returns>
    /// <example><code>Crossing(far, near, Time.ofInt 16) |> Voyage.stretched (Time.ofInt 2)</code></example>
    let rec stretched factor voyage =
        match voyage with
        | Staying _ -> voyage
        | Crossing(start, finish, beats) -> Crossing(start, finish, Rational.multiply factor beats)
        | Turning(centre, start, beats) -> Turning(centre, start, Rational.multiply factor beats)
        | Following(first, next) -> Following(stretched factor first, stretched factor next)
        | Felt(feel, inner) -> Felt(feel, stretched factor inner)
        | Reversed inner -> Reversed(stretched factor inner)
        | Repeating inner -> Repeating(stretched factor inner)

    /// <summary>
    /// A voyage in words, from which it can be read again.
    /// </summary>
    /// <param name="voyage">The voyage.</param>
    /// <returns>The words. Beats are millionths and metres thousandths, so that no word depends on a decimal mark.</returns>
    /// <example><code>Staying { Right = -1.0; Front = 0.0; Above = 0.0 } |> Voyage.written |> String.concat " "</code></example>
    let rec written voyage =
        let beats length = length |> Time.toFloat |> Result.defaultValue 0.0 |> (*) 1000000.0 |> round |> int64 |> string

        match voyage with
        | Staying spot -> "STAY" :: Spot.written spot
        | Crossing(start, finish, length) -> [ "CROSS"; beats length ] @ Spot.written start @ Spot.written finish
        | Turning(centre, start, length) -> [ "TURN"; beats length ] @ Spot.written centre @ Spot.written start
        | Following(first, next) -> "THEN" :: written first @ written next
        | Felt(Smooth, inner) -> "SMOOTH" :: written inner
        | Felt(SpeedingUp, inner) -> "FASTER" :: written inner
        | Felt(SlowingDown, inner) -> "SLOWER" :: written inner
        | Felt(Bouncing, inner) -> "BOUNCE" :: written inner
        | Reversed inner -> "BACK" :: written inner
        | Repeating inner -> "AGAIN" :: written inner

    /// <summary>
    /// A word that is a whole number.
    /// </summary>
    /// <param name="word">The word.</param>
    /// <returns>The number, or nothing when the word is not one.</returns>
    let private (|Figure|_|) word =
        match Int64.TryParse(string word) with
        | true, figure -> Some figure
        | false, _ -> None

    /// <summary>
    /// Words that begin with a spot.
    /// </summary>
    /// <param name="words">The words.</param>
    /// <returns>The spot and the words after it, or nothing when they begin with none.</returns>
    /// <example><code>match [ "-1000"; "0"; "0" ] with Voyage.Spotted(spot, _) -> Some spot | _ -> None</code></example>
    let (|Spotted|_|) words =
        match words with
        | Figure right :: Figure front :: Figure above :: rest ->
            let metres figure = float figure / 1000.0

            Some(
                { Right = metres right
                  Front = metres front
                  Above = metres above },
                rest
            )
        | _ -> None

    /// <summary>
    /// Words that begin with a number of beats.
    /// </summary>
    /// <param name="words">The words.</param>
    /// <returns>The beats and the words after them, or nothing when they begin with none.</returns>
    /// <example><code>match [ "1000000" ] with Voyage.Beats(beats, _) -> Some beats | _ -> None</code></example>
    let (|Beats|_|) words =
        match words with
        | Figure millionths :: rest -> Some(float millionths / 1000000.0, rest)
        | _ -> None

    /// <summary>
    /// Words that begin with a length of time.
    /// </summary>
    /// <param name="words">The words.</param>
    /// <returns>The length and the words after it, or nothing when they begin with none above nought.</returns>
    let private (|Long|_|) words =
        match words with
        | Figure millionths :: rest when millionths > 0L -> Rational.make (bigint millionths) 1000000I |> Option.map (fun length -> length, rest)
        | _ -> None

    /// <summary>
    /// The voyage some words begin with.
    /// </summary>
    /// <param name="words">The words, as <c>Voyage.written</c> gives them.</param>
    /// <returns>The voyage and the words after it, or nothing when the words are damaged.</returns>
    /// <example><code>[ "STAY"; "-1000"; "0"; "0" ] |> Voyage.read</code></example>
    let rec read words =
        let within make rest = read rest |> Option.map (fun (inner, after) -> make inner, after)

        match words with
        | "STAY" :: Spotted(spot, rest) -> Some(Staying spot, rest)
        | "CROSS" :: Long(length, Spotted(start, Spotted(finish, rest))) -> Some(Crossing(start, finish, length), rest)
        | "TURN" :: Long(length, Spotted(centre, Spotted(start, rest))) -> Some(Turning(centre, start, length), rest)
        | "THEN" :: rest -> read rest |> Option.bind (fun (first, after) -> after |> within (fun next -> Following(first, next)))
        | "SMOOTH" :: rest -> rest |> within (fun inner -> Felt(Smooth, inner))
        | "FASTER" :: rest -> rest |> within (fun inner -> Felt(SpeedingUp, inner))
        | "SLOWER" :: rest -> rest |> within (fun inner -> Felt(SlowingDown, inner))
        | "BOUNCE" :: rest -> rest |> within (fun inner -> Felt(Bouncing, inner))
        | "BACK" :: rest -> rest |> within Reversed
        | "AGAIN" :: rest -> rest |> within Repeating
        | _ -> None

module Way =

    /// <summary>
    /// A way whose voyage began at a beat, with no glide onto it.
    /// </summary>
    /// <param name="began">The beat.</param>
    /// <param name="voyage">The voyage.</param>
    /// <returns>The way.</returns>
    /// <example><code>Staying { Right = -1.0; Front = 0.0; Above = 0.0 } |> Way.begun 0.0</code></example>
    let begun began voyage =
        { Voyage = voyage
          Began = began
          Arrival = None }

    /// <summary>
    /// The spot a way has reached.
    /// </summary>
    /// <param name="beat">The beat.</param>
    /// <param name="way">The way.</param>
    /// <returns>The spot. A glide leaves the old spot gently and lands gently, even on a voyage that is itself under way.</returns>
    /// <example><code>Staying { Right = -1.0; Front = 0.0; Above = 0.0 } |> Way.begun 0.0 |> Way.at 4.0</code></example>
    let at beat way =
        let there = way.Voyage |> Voyage.at (beat - way.Began)

        match way.Arrival with
        | Some arrival when beat < arrival.Since + arrival.Lasting ->
            let share = (beat - arrival.Since) / arrival.Lasting |> max 0.0
            (arrival.From, there) ||> Spot.between (share * share * (3.0 - 2.0 * share))
        | Some _
        | None -> there

    /// <summary>
    /// Whether a way never leaves its spot.
    /// </summary>
    /// <param name="way">The way.</param>
    /// <returns>True when it stays and nothing glides onto it.</returns>
    /// <example><code>Staying { Right = -1.0; Front = 0.0; Above = 0.0 } |> Way.begun 0.0 |> Way.still</code></example>
    let still way =
        match way.Voyage, way.Arrival with
        | Staying _, None -> true
        | _, _ -> false

    /// <summary>
    /// A way moved to other beats.
    /// </summary>
    /// <param name="beats">How many beats later, negative for earlier.</param>
    /// <param name="way">The way.</param>
    /// <returns>The way through the same spots.</returns>
    /// <example><code>Staying { Right = -1.0; Front = 0.0; Above = 0.0 } |> Way.begun 0.0 |> Way.later 4.0</code></example>
    let later beats way =
        { way with
            Began = way.Began + beats
            Arrival = way.Arrival |> Option.map (fun arrival -> { arrival with Since = arrival.Since + beats }) }

    /// <summary>
    /// A way in words, from which it can be read again.
    /// </summary>
    /// <param name="way">The way.</param>
    /// <returns>The words.</returns>
    /// <example><code>Staying { Right = -1.0; Front = 0.0; Above = 0.0 } |> Way.begun 0.0 |> Way.written |> String.concat " "</code></example>
    let written way =
        let micro beats = beats * 1000000.0 |> round |> int64 |> string

        let arrival =
            match way.Arrival with
            | None -> []
            | Some { From = from; Since = since; Lasting = lasting } -> [ "GLIDE"; micro since; micro lasting ] @ Spot.written from

        micro way.Began :: arrival @ Voyage.written way.Voyage

    /// <summary>
    /// The way that words tell.
    /// </summary>
    /// <param name="words">The words, as <c>Way.written</c> gives them.</param>
    /// <returns>The way, or nothing when the words are damaged or go on after it.</returns>
    /// <example><code>[ "0"; "STAY"; "-1000"; "0"; "0" ] |> Way.read</code></example>
    let read words =
        let whole began arrival rest =
            match Voyage.read rest with
            | Some(voyage, []) ->
                Some
                    { Voyage = voyage
                      Began = began
                      Arrival = arrival }
            | Some(_, _ :: _)
            | None -> None

        match words with
        | Voyage.Beats(began, "GLIDE" :: Voyage.Beats(since, Voyage.Beats(lasting, Voyage.Spotted(from, rest)))) when lasting > 0.0 ->
            rest |> whole began (Some { From = from; Since = since; Lasting = lasting })
        | Voyage.Beats(began, rest) -> rest |> whole began None
        | _ -> None
