namespace Fandango.Reading

module PedalReader =

    /// <summary>
    /// Reads one token of a text of pedalling.
    /// </summary>
    /// <param name="first">The first character of the token.</param>
    /// <param name="more">The characters after it.</param>
    /// <returns>The sign, or the kind of mistake.</returns>
    let private word first more =
        match first, more with
        | 'x', [] -> Ok Press
        | '~', [] -> Ok Keep
        | '.', [] -> Ok Lift
        | 'X', [] -> Error(NotAPedalSign, Some "x")
        | _, _ -> Error(NotAPedalSign, None)

    /// <summary>
    /// The fault of a step that keeps down a pedal that is up, for every such step.
    /// </summary>
    /// <param name="bars">The bars read.</param>
    /// <returns>The faults, in the order of the text.</returns>
    let private keptFromNothing bars =
        bars
        |> List.collect _.Steps
        |> List.mapFold
            (fun isDown step ->
                match step.Reading, isDown with
                | Press, _
                | Keep, true -> None, true
                | Lift, _ -> None, false
                | Keep, false -> Some { Fault.Place = step.Place; Token = step.Token; Kind = NothingToKeep; Nearest = Some "x" }, true)
            false
        |> fst
        |> List.choose id

    /// <summary>
    /// Reads a text of pedalling: steps separated by blanks, bars by a vertical bar; x presses the sustaining pedal, ~ keeps it down and a dot lets it up.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>The bars of steps, or every fault found in the whole text, in the order of the text.</returns>
    /// <example><code>"x ~ ~ ~ | x ~ x ~" |> PedalReader.read</code></example>
    let read text =
        Reading.over word text
        |> Result.bind (fun bars ->
            match keptFromNothing bars with
            | [] -> Ok bars
            | faults -> Error faults)
