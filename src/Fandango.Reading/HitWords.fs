namespace Fandango.Reading

open System

module internal HitWord =

    /// <summary>
    /// What a character of a step of hits is: an x is a hit and a dot is nothing.
    /// </summary>
    /// <param name="character">The character.</param>
    /// <returns>The subdivision, or nothing for any other character.</returns>
    let private (|Cell|_|) character =
        match character with
        | 'x' -> Some Hit
        | '.' -> Some Gap
        | _ -> None

    /// <summary>
    /// Whether a character belongs to the text of notes: a letter from a to g, a digit or a mark.
    /// </summary>
    /// <param name="character">The character.</param>
    /// <returns>True when it is a sign of the text of notes.</returns>
    let private isNoteSign character =
        Char.IsAsciiDigit character || List.contains character ([ 'a' .. 'g' ] @ [ '!'; '^'; '~' ])

    /// <summary>
    /// The kind of mistake a character is in a text of hits: a sign of the text of notes, or a character of neither.
    /// </summary>
    /// <param name="stray">The character.</param>
    /// <returns>The kind.</returns>
    let private kindOf stray =
        match isNoteSign stray with
        | true -> NoteSignInHits stray
        | false -> StrayCharacter stray

    /// <summary>
    /// Reads one token of a text of hits, without the nearest spelling: the subdivisions it is made of, or the kind of mistake and the candidates.
    /// </summary>
    /// <param name="first">The first character of the token.</param>
    /// <param name="more">The characters after it.</param>
    /// <returns>The subdivisions, or the mistake with its candidates.</returns>
    let private readRaw first more =
        let rec gather cells characters =
            match characters with
            | [] -> Ok(List.rev cells)
            | Cell cell :: rest -> gather (cell :: cells) rest
            | stray :: _ -> Error(kindOf stray, [ String.map Char.ToLowerInvariant (Lexing.textOf (first :: more)) ])

        gather [] (first :: more)

    /// <summary>
    /// Reads one token of a text of hits.
    /// </summary>
    /// <param name="first">The first character of the token.</param>
    /// <param name="more">The characters after it.</param>
    /// <returns>The subdivisions, or the kind of mistake with the nearest spelling the reader itself accepts.</returns>
    /// <remarks>
    /// The one candidate is the token in small letters, so that X is near x.
    /// </remarks>
    let read first more = Reading.withNearest readRaw first more
