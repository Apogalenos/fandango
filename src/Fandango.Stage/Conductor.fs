namespace Fandango.Stage

/// <summary>
/// Whether what a bar needs is prepared.
/// </summary>
type Readiness =
    | Preparing
    | Fit
    | Unfit

/// <summary>
/// A track under way.
/// </summary>
type Course =
    {
        /// The track.
        Track: Track
        /// The sample at which its first bar started, or would have started.
        Begins: int64
        /// The next bar to send.
        Next: int
    }

/// <summary>
/// What is on the stage.
/// </summary>
type Show =
    | Quiet
    | Opening of Track
    | Running of Course * change: Track option

/// <summary>
/// What the stage has to do now.
/// </summary>
type Deed =
    | Start of Course * bars: int list
    | Send of Course * bar: int
    | Land of Course * bar: int
    | Refuse of Track * bars: int list

module Conductor =

    let private opening = 2

    /// <summary>
    /// The samples a track takes for a part of a second, whatever the output's rate.
    /// </summary>
    /// <param name="parts">How many such parts a second has.</param>
    /// <param name="track">The track.</param>
    /// <returns>The samples.</returns>
    let private perSecond parts track = int64 (track.Hertz / parts)

    /// <summary>
    /// The bars that have to be ready before a track is heard.
    /// </summary>
    /// <param name="track">The track.</param>
    /// <returns>The first two bars, or as many as there are.</returns>
    /// <example><code>track |> Conductor.first</code></example>
    let first track = [ 0 .. min opening track.Bars - 1 ]

    /// <summary>
    /// The bars worth preparing: those that have not been sent yet.
    /// </summary>
    /// <param name="show">What is on the stage.</param>
    /// <returns>Each track with its bars, the most urgent first.</returns>
    /// <remarks>A change is prepared from the bar it may land on, which is the one after the bar already sent.</remarks>
    /// <example><code>Conductor.wanted Quiet</code></example>
    let wanted show =
        let ahead from track = track, [ from .. track.Bars - 1 ]

        match show with
        | Quiet -> []
        | Opening track -> [ ahead 0 track ]
        | Running(course, None) -> [ course.Track |> ahead course.Next ]
        | Running(course, Some change) ->
            match course.Next < change.Bars with
            | true -> [ change |> ahead course.Next; course.Track |> ahead course.Next ]
            | false -> [ change |> ahead 0; course.Track |> ahead course.Next ]

    /// <summary>
    /// The bars that are not ready yet, the nearest first.
    /// </summary>
    /// <param name="readiness">How ready a bar of a track is.</param>
    /// <param name="show">What is on the stage.</param>
    /// <returns>Each bar with its track, the most urgent first.</returns>
    /// <remarks>They are found one at a time, as they are asked for, so that a long song costs nothing while its first bars are waited for.</remarks>
    /// <example><code>Quiet |> Conductor.urgent (fun _ _ -> Preparing)</code></example>
    let urgent readiness show =
        wanted show
        |> Seq.collect (fun (track, bars) -> bars |> Seq.map (fun bar -> track, bar))
        |> Seq.filter (fun (track, bar) -> readiness track bar = Preparing)

    /// <summary>
    /// How ready several bars are together.
    /// </summary>
    /// <param name="readiness">How ready one bar of a track is.</param>
    /// <param name="track">The track.</param>
    /// <param name="bars">The bars.</param>
    /// <returns>Unfit when one is, otherwise preparing when one is.</returns>
    let private together readiness track bars =
        let found = bars |> List.map (readiness track)

        match List.contains Unfit found, List.contains Preparing found with
        | true, _ -> Unfit
        | false, true -> Preparing
        | false, false -> Fit

    /// <summary>
    /// A course moved later when its next bar can no longer be on time, so that the music waits instead of losing notes.
    /// </summary>
    /// <param name="rendered">The first sample not yet rendered.</param>
    /// <param name="course">The course.</param>
    /// <returns>The course, moved by as much as it is late.</returns>
    let private onTime rendered course =
        { course with
            Begins = course.Begins + max 0L (rendered + perSecond 10 course.Track - (course.Begins + course.Track.Starts[course.Next])) }

    /// <summary>
    /// The next bar of a course sent, and the course after it.
    /// </summary>
    /// <param name="course">The course.</param>
    /// <returns>The course that goes on after the bar.</returns>
    let private onwards course = { course with Next = course.Next + 1 }

    /// <summary>
    /// What to do at a moment.
    /// </summary>
    /// <param name="rendered">The first sample the engine has not rendered yet.</param>
    /// <param name="readiness">How ready a bar of a track is.</param>
    /// <param name="show">What is on the stage.</param>
    /// <returns>What is on the stage from now on, and what has to be done, if anything.</returns>
    /// <remarks>
    /// A bar is sent half a second before it sounds. A change lands on the first bar line at which its bar is ready, and what was sounding goes on until then. A change whose bar is refused is dropped, and the music goes on.
    /// </remarks>
    /// <example><code>Quiet |> Conductor.next 0L (fun _ _ -> Fit)</code></example>
    let next rendered readiness show =
        match show with
        | Quiet -> Quiet, None
        | Opening track ->
            let bars = first track

            match together readiness track bars with
            | Preparing -> show, None
            | Unfit -> Quiet, Some(Refuse(track, bars))
            | Fit ->
                let course = { Track = track; Begins = perSecond 20 track; Next = List.length bars }
                Running(course, None), Some(Start(course, bars))
        | Running(course, change) ->
            let line = course.Begins + course.Track.Starts[course.Next]

            let along () =
                match course.Next < course.Track.Bars with
                | false -> show, None
                | true ->
                    match readiness course.Track course.Next with
                    | Preparing -> show, None
                    | Fit
                    | Unfit ->
                        let sent = onTime rendered course
                        Running(onwards sent, change), Some(Send(sent, course.Next))

            match line - rendered > perSecond 2 course.Track, change with
            | true, _ -> show, None
            | false, None -> along ()
            | false, Some track ->
                let bar =
                    match course.Next < track.Bars with
                    | true -> course.Next
                    | false -> 0

                match readiness track bar with
                | Preparing -> along ()
                | Unfit -> Running(course, None), Some(Refuse(track, [ bar ]))
                | Fit ->
                    let landed = onTime rendered { Track = track |> Track.takingOver course.Track course.Next bar; Begins = line - track.Starts[bar]; Next = bar }
                    Running(onwards landed, None), Some(Land(landed, bar))

    /// <summary>
    /// The stage once a track is given to it.
    /// </summary>
    /// <param name="track">The track.</param>
    /// <param name="show">What is on the stage.</param>
    /// <returns>The track waiting for its first bars when nothing sounds, otherwise the track waiting for a bar line. It takes the place of one that was waiting.</returns>
    /// <example><code>Quiet |> Conductor.given track</code></example>
    let given track show =
        match show with
        | Quiet
        | Opening _ -> Opening track
        | Running(course, _) -> Running(course, Some track)

    /// <summary>
    /// The stage once the last sound of a track has died away.
    /// </summary>
    /// <param name="show">What is on the stage.</param>
    /// <returns>Nothing, or a change that was still being prepared and now begins.</returns>
    /// <example><code>Conductor.over Quiet</code></example>
    let over show =
        match show with
        | Running(_, Some change) -> Opening change
        | Quiet
        | Opening _
        | Running(_, None) -> Quiet

    /// <summary>
    /// Whether every bar of a track was sent and none is waiting.
    /// </summary>
    /// <param name="show">What is on the stage.</param>
    /// <returns>Whether all was sent.</returns>
    /// <example><code>Conductor.spent Quiet</code></example>
    let spent show =
        match show with
        | Running(course, _) -> course.Next >= course.Track.Bars
        | Quiet
        | Opening _ -> false
