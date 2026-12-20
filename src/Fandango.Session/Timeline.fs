namespace Fandango.Session

open Fonia.Music

module Timeline =

    /// <summary>
    /// The value that holds at a beat.
    /// </summary>
    /// <param name="beat">The beat.</param>
    /// <param name="entries">The entries, ascending in the beat.</param>
    /// <returns>The value of the last entry that starts at or before the beat, or nothing when none does.</returns>
    /// <example><code>[ { From = Rational.zero; Holds = 1 } ] |> Timeline.at Rational.zero</code></example>
    let at beat entries =
        entries
        |> List.filter (fun entry -> Beat.atMost entry.From beat)
        |> List.tryLast
        |> Option.map _.Holds

    /// <summary>
    /// A value that holds from a beat on, rewriting everything the entries said from that beat.
    /// </summary>
    /// <param name="from">The beat from which the value holds.</param>
    /// <param name="value">The value.</param>
    /// <param name="entries">The entries, ascending in the beat.</param>
    /// <returns>The entries before the beat, then the new entry; an entry at the same beat or later is gone.</returns>
    /// <example><code>[] |> Timeline.set Rational.zero 1</code></example>
    let set from value entries =
        let kept = entries |> List.filter (fun entry -> Beat.below entry.From from)
        kept @ [ { From = from; Holds = value } ]

    /// <summary>
    /// The beats at which the entries start.
    /// </summary>
    /// <param name="entries">The entries.</param>
    /// <returns>The beats, in the order of the entries.</returns>
    /// <example><code>[ { From = Rational.zero; Holds = 1 } ] |> Timeline.beats</code></example>
    let beats entries = entries |> List.map _.From

    /// <summary>
    /// Whether the entries ascend strictly in the beat.
    /// </summary>
    /// <param name="entries">The entries.</param>
    /// <returns>True when each entry starts after the one before it.</returns>
    /// <example><code>[ { From = Rational.zero; Holds = 1 } ] |> Timeline.ascending</code></example>
    let ascending entries =
        entries |> List.pairwise |> List.forall (fun (before, after) -> Beat.below before.From after.From)
