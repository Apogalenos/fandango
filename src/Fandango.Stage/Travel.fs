namespace Fandango.Stage

open Fonia.Music
open Fandango
open Fandango.Kernel

/// <summary>
/// One note of a part that has a place, and how it is heard from there. Every time is in beats of the song.
/// </summary>
type Call =
    {
        /// Which of the strikes of the song it is, counted from nought.
        Rank: int
        /// The number of the part, counted through all the sections.
        Voice: int
        /// Where the line of the part says its notes stand, and the beat that was said from.
        Asked: Stand * Rational
        /// The beat it is written at.
        Onset: float
        /// The beat it is struck at, a little before or after when it is played as a person would.
        Struck: float
        /// The beat it is over, and its flight with it.
        Over: float
        /// The beats the part takes to reach a new place.
        Glide: float
        /// Where it should be.
        Aim: Way
        /// Where it is, on its way there.
        Way: Way
    }

/// <summary>
/// A stretch of a song in which a part, or one flying note of it, goes along one way.
/// </summary>
type Leg =
    {
        /// The number of the part.
        Part: int
        /// The beat it begins at.
        From: float
        /// The beat it ends at.
        Until: float
        /// The way.
        Along: Way
    }

module Travel =

    /// <summary>
    /// A length of time as a plain number of beats.
    /// </summary>
    /// <param name="length">The length.</param>
    /// <returns>The beats.</returns>
    let private beats length = length |> Time.toFloat |> Result.defaultValue 0.0

    /// <summary>
    /// Whether every note of a call flies by itself.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <returns>True for a part that is launched.</returns>
    let private flies call =
        match fst call.Asked with
        | EachAlong _ -> true
        | Along _
        | InTurn _ -> false

    /// <summary>
    /// The calls of the strikes that stand at one place in the script, in which places in turn are given out.
    /// </summary>
    /// <param name="tempo">The tempo in beats a minute, for a note is moved by milliseconds when it is played as a person would.</param>
    /// <param name="asked">Where the line says the notes stand, and the beat that was said from.</param>
    /// <param name="strikes">The strikes, each with its number and that of its part.</param>
    /// <returns>The calls. Strikes at one beat share a place.</returns>
    let private standing tempo asked strikes =
        let stand, origin = asked

        strikes
        |> List.groupBy (fun (_, (_, event)) -> let (Span.Bounds(start, _)) = event.Whole in start)
        |> List.sortWith (fun (one, _) (other, _) -> Rational.compare one other)
        |> List.mapi (fun turn (start, together) ->
            let onset = beats start

            let aim, lasting =
                match stand with
                | Along(Staying spot) -> Staying spot |> Way.begun 0.0, 0.0
                | Along voyage -> voyage |> Way.begun (beats origin), 0.0
                | InTurn places -> places |> List.item (turn % List.length places) |> Staying |> Way.begun 0.0, 0.0
                | EachAlong voyage -> voyage |> Way.begun onset, Voyage.lasting voyage

            together
            |> List.map (fun (number, (voice, event)) ->
                let (Span.Bounds(_, stop)) = event.Whole

                { Rank = number
                  Voice = voice
                  Asked = asked
                  Onset = onset
                  Struck = onset + beats event.Nudge / 1000.0 * tempo / 60.0 |> max 0.0
                  Over = max (beats stop) (onset + lasting)
                  Glide = event |> Manners.glide |> beats
                  Aim = aim
                  Way = aim }))
        |> List.concat

    /// <summary>
    /// The way of a call, when the part comes from somewhere.
    /// </summary>
    /// <param name="before">The way the part was on, or nothing.</param>
    /// <param name="call">The call.</param>
    /// <returns>The way it was on, when it is the one asked for; otherwise the new one, with a glide onto it when the part glides.</returns>
    let private headed before call =
        match before with
        | Some way when way.Voyage = call.Aim.Voyage && way.Began = call.Aim.Began -> way
        | Some way when call.Glide > 0.0 && not (flies call) ->
            { call.Aim with
                Arrival =
                    Some
                        { From = way |> Way.at call.Onset
                          Since = call.Onset
                          Lasting = call.Glide } }
        | Some _
        | None -> call.Aim

    /// <summary>
    /// The calls of one part, each on its way from where the one before it was.
    /// </summary>
    /// <param name="before">The way the part was on before the first of them, or nothing.</param>
    /// <param name="calls">The calls, in the order they are written.</param>
    /// <returns>The calls.</returns>
    let private followed before calls =
        calls
        |> List.groupBy _.Onset
        |> List.mapFold
            (fun way (_, together) ->
                let headed = together |> List.map (fun call -> { call with Way = headed way call })
                headed, headed |> List.tryHead |> Option.map _.Way)
            before
        |> fst
        |> List.concat

    /// <summary>
    /// The calls of one part from all its strikes.
    /// </summary>
    /// <param name="tempo">The tempo in beats a minute.</param>
    /// <param name="strikes">The strikes, each with its number in the song and that of its part.</param>
    /// <returns>The calls, in the order they are written. None for strikes without a place.</returns>
    /// <example><code>strikes |> List.mapi (fun number event -> number, (0, event)) |> Travel.ofStrikes 120.0</code></example>
    let internal ofStrikes tempo strikes =
        strikes
        |> List.choose (fun (number, (voice, event)) -> event |> Manners.placement |> Option.map (fun asked -> asked, (number, (voice, event))))
        |> List.groupBy fst
        |> List.collect (fun (asked, found) -> found |> List.map snd |> standing tempo asked)
        |> List.sortBy _.Onset
        |> followed None

    /// <summary>
    /// The calls of a part that takes over from another of its name while it plays.
    /// </summary>
    /// <param name="left">The beat at which the old song is left.</param>
    /// <param name="entered">The beat at which the new song is entered.</param>
    /// <param name="old">The calls of the old song.</param>
    /// <param name="calls">The calls of the new song.</param>
    /// <returns>The calls of the new song: from that beat on, each goes on from where the part was.</returns>
    /// <example><code>calls |> Travel.takenOver 8.0 8.0 old</code></example>
    let takenOver left entered old calls =
        let past, coming = calls |> List.partition (fun call -> call.Onset < entered)

        let before =
            old
            |> List.tryFindBack (fun call -> call.Onset < left)
            |> Option.map (_.Way >> Way.later (entered - left))

        past @ followed before coming

    /// <summary>
    /// Calls that follow one another on the same way, together.
    /// </summary>
    /// <param name="calls">The calls, in order.</param>
    /// <returns>The first of each group and its last, with the beat the whole group is over.</returns>
    let private alike calls =
        List.foldBack
            (fun call groups ->
                match groups with
                | (first, last, over) :: rest when first.Way = call.Way -> (call, last, max over call.Over) :: rest
                | _ -> (call, call, call.Over) :: groups)
            calls
            []

    /// <summary>
    /// The stretches in which a part is on one way, for a picture of it.
    /// </summary>
    /// <param name="calls">The calls of the part.</param>
    /// <returns>The stretches. One that stays or travels ends where the next begins, unless a bar of silence lies between; notes that fly by themselves overlap.</returns>
    /// <example><code>strikes |> Travel.ofStrikes 120.0 |> Travel.legs</code></example>
    let legs calls =
        let groups =
            calls
            |> List.groupBy _.Asked
            |> List.collect (snd >> alike)
            |> List.sortBy (fun (first, _, _) -> first.Onset)

        let starts = groups |> List.filter (fun (first, _, _) -> not (flies first)) |> List.map (fun (first, _, _) -> first.Onset)

        groups
        |> List.map (fun (first, last, over) ->
            let next = starts |> List.tryFind (fun start -> start > last.Onset)

            let until =
                match next, flies first with
                | Some start, false when start < over + 4.0 -> start
                | Some _, _
                | None, _ -> over

            { Part = first.Voice
              From = first.Onset
              Until = until
              Along = first.Way })
