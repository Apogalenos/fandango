namespace Fandango.Reading

open System

module StrengthsReader =

    /// <summary>
    /// Reads one token of a text of strengths: a whole number from one to a hundred, or a dot.
    /// </summary>
    /// <param name="first">The first character of the token.</param>
    /// <param name="more">The characters after it.</param>
    /// <returns>The strength, nothing for a dot, or the kind of mistake.</returns>
    let private word first more =
        let characters = first :: more

        match characters, characters |> List.forall Char.IsAsciiDigit with
        | [ '.' ], _ -> Ok None
        | _, false -> Error(NotAStrength, None)
        | _, true ->
            match characters |> List.fold (fun total digit -> min 1000 (total * 10 + int digit - int '0')) 0 with
            | share when share >= 1 && share <= 100 -> Ok(Some share)
            | 0 -> Error(StrengthBeyondRange, Some "1")
            | _ -> Error(StrengthBeyondRange, Some "100")

    /// <summary>
    /// Reads a text of strengths: steps separated by blanks, bars by a vertical bar; a step is a whole number from one to a hundred, or a dot where the notes are left as they are.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>The bars of steps, or every fault found in the whole text, in the order of the text.</returns>
    /// <example><code>"55 45 60 90 | 50 40 . 80" |> StrengthsReader.read</code></example>
    let read text = Reading.over word text
