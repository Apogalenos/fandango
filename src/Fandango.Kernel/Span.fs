namespace Fandango.Kernel

open Fonia.Music

/// <summary>
/// A stretch of time from a start up to but not including a stop, in beats.
/// </summary>
type Span = private Span of start: Rational * stop: Rational

module Span =

    /// <summary>
    /// A span from a start to a stop.
    /// </summary>
    /// <param name="start">The start.</param>
    /// <param name="stop">The stop.</param>
    /// <returns>The span, or the fault when the stop is before the start.</returns>
    /// <example><code>Span.make (Time.ofInt 1) (Time.ofInt 3)</code></example>
    let make start stop =
        match Time.below stop start with
        | true -> Error SpanBackwards
        | false -> Ok(Span(start, stop))

    /// <summary>
    /// The start and the stop of a span, to match on.
    /// </summary>
    /// <param name="span">The span.</param>
    /// <returns>The start and the stop.</returns>
    let (|Bounds|) span =
        let (Span(start, stop)) = span
        start, stop

    /// <summary>
    /// The part of a span that lies between a low and a high bound.
    /// </summary>
    /// <param name="low">The bound below which time is cut off.</param>
    /// <param name="high">The bound from which time is cut off.</param>
    /// <param name="span">The span.</param>
    /// <returns>The remaining span, or nothing when no time remains.</returns>
    let internal within low high span =
        let (Span(start, stop)) = span
        let newStart = Time.later start low
        let newStop = Time.earlier stop high

        match Time.below newStart newStop with
        | true -> Some(Span(newStart, newStop))
        | false -> None

    /// <summary>
    /// The time two spans share.
    /// </summary>
    /// <param name="first">The first span.</param>
    /// <param name="second">The second span.</param>
    /// <returns>The shared span, or nothing when they share no time.</returns>
    /// <example><code>Span.make (Time.ofInt 0) (Time.ofInt 2) |> Result.map (fun first -> Span.intersect first first)</code></example>
    let intersect first second =
        let (Span(start, stop)) = second
        within start stop first

    /// <summary>
    /// A span of the given length from a start.
    /// </summary>
    /// <param name="start">The start.</param>
    /// <param name="length">The length.</param>
    /// <returns>The span.</returns>
    let internal startingAt start (Length.Duration length) = Span(start, Time.plus start length)

    /// <summary>
    /// A span moved later by a distance, earlier when it is negative.
    /// </summary>
    /// <param name="distance">The distance.</param>
    /// <param name="span">The span.</param>
    /// <returns>The moved span.</returns>
    let internal shift distance span =
        let (Span(start, stop)) = span
        Span(Time.plus start distance, Time.plus stop distance)

    /// <summary>
    /// A span with every time multiplied by a factor above nought.
    /// </summary>
    /// <param name="factor">The factor, above nought.</param>
    /// <param name="span">The span.</param>
    /// <returns>The scaled span.</returns>
    let internal scale factor span =
        let (Span(start, stop)) = span
        Span(Time.times start factor, Time.times stop factor)

    /// <summary>
    /// A span made wider by a distance on both sides.
    /// </summary>
    /// <param name="distance">The distance, not below nought.</param>
    /// <param name="span">The span.</param>
    /// <returns>The wider span.</returns>
    let internal widen distance span =
        let (Span(start, stop)) = span
        Span(Time.minus start distance, Time.plus stop distance)

    /// <summary>
    /// The part of a span from a bound onwards.
    /// </summary>
    /// <param name="low">The bound below which time is cut off.</param>
    /// <param name="span">The span.</param>
    /// <returns>The remaining span, or nothing when no time remains.</returns>
    let internal notBefore low span =
        let (Span(start, stop)) = span
        let newStart = Time.later start low

        match Time.below newStart stop with
        | true -> Some(Span(newStart, stop))
        | false -> None

    /// <summary>
    /// Two spans that touch as one span.
    /// </summary>
    /// <param name="first">The span that comes first.</param>
    /// <param name="second">The span that begins where the first ends.</param>
    /// <returns>The joined span, or nothing when the second does not begin where the first ends.</returns>
    let internal joined first second =
        let (Span(start, middle)) = first
        let (Span(follow, stop)) = second

        match middle = follow with
        | true -> Some(Span(start, stop))
        | false -> None

    /// <summary>
    /// A span between two times, when the start is before the stop.
    /// </summary>
    /// <param name="start">The start.</param>
    /// <param name="stop">The stop.</param>
    /// <returns>The span, or nothing when it would have no length.</returns>
    let internal between start stop =
        match Time.below start stop with
        | true -> Some(Span(start, stop))
        | false -> None
