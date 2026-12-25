namespace Fandango.Reading

open System
open Fonia.Music

module internal NoteWord =

    /// <summary>
    /// The semitones above the C of its octave of the natural note a letter names, from a to g.
    /// </summary>
    /// <param name="letter">The character.</param>
    /// <returns>The semitones, or nothing for a character that is not a letter from a to g.</returns>
    let private (|NaturalLetter|_|) letter =
        match letter with
        | 'c' -> Some 0
        | 'd' -> Some 2
        | 'e' -> Some 4
        | 'f' -> Some 5
        | 'g' -> Some 7
        | 'a' -> Some 9
        | 'b' -> Some 11
        | _ -> None

    /// <summary>
    /// The sharp or the flat that follows a letter, if one does: after the letter an s is a sharp and a b is a flat, so that bb3 is B flat 3 and b3 is B 3.
    /// </summary>
    /// <param name="characters">The characters after the letter.</param>
    /// <returns>The shift in semitones, one, minus one or nought, and the characters after it.</returns>
    let private (|Shift|) characters =
        match characters with
        | 's' :: rest -> 1, rest
        | 'b' :: rest -> -1, rest
        | _ -> 0, characters

    /// <summary>
    /// The octave that starts a list of characters: its digits, which stop growing at a hundred thousand so that no text can overflow.
    /// </summary>
    /// <param name="characters">The characters after the spelling.</param>
    /// <returns>The octave and the characters after its digits, or nothing when no digit comes first.</returns>
    let private (|Digits|_|) characters =
        match Lexing.splitWhile Char.IsAsciiDigit characters with
        | [], _ -> None
        | digits, rest -> Some(digits |> List.fold (fun total digit -> min 100000 (total * 10 + int digit - int '0')) 0, rest)

    /// <summary>
    /// Whether a character is one of the marks of a note: accent, octave up, held.
    /// </summary>
    /// <param name="character">The character.</param>
    /// <returns>True for a mark.</returns>
    let private isMark character = List.contains character [ '!'; '^'; '~' ]

    /// <summary>
    /// The marks that start a list of characters, in any order and any number.
    /// </summary>
    /// <param name="characters">The characters after the octave.</param>
    /// <returns>Whether the note is accented, how many octaves up, how many steps held, and the characters that are not marks.</returns>
    let private (|Marks|) characters =
        let rec gather accented ups held rest =
            match rest with
            | '!' :: more -> gather true ups held more
            | '^' :: more -> gather accented (ups + 1) held more
            | '~' :: more -> gather accented ups (held + 1) more
            | _ -> accented, ups, held, rest

        gather false 0 0 characters

    /// <summary>
    /// Whether Fonia names a note with this letter and this shift: sharps on c d f g a, flats on d e g a b.
    /// </summary>
    /// <param name="natural">The semitones of the letter.</param>
    /// <param name="shift">The shift, one, minus one or nought.</param>
    /// <returns>True when the spelling exists.</returns>
    let private isSpelling natural shift =
        match shift with
        | 0 -> true
        | 1 -> List.contains natural [ 0; 2; 5; 7; 9 ]
        | _ -> List.contains natural [ 2; 4; 7; 9; 11 ]

    /// <summary>
    /// The marks of a note written out in their one canonical order.
    /// </summary>
    /// <param name="accented">Whether it is accented.</param>
    /// <param name="ups">The octaves up.</param>
    /// <param name="held">The steps held.</param>
    /// <returns>The marks.</returns>
    let private marksText accented ups held =
        let accent =
            match accented with
            | true -> "!"
            | false -> ""

        accent + String.replicate ups "^" + String.replicate held "~"

    let private names = [| "c"; "cs"; "d"; "ds"; "e"; "f"; "fs"; "g"; "gs"; "a"; "as"; "b" |]

    /// <summary>
    /// A note spelled and marked as it was written, made or refused: the note, or the kind of mistake with the spellings that might have been meant, most likely first.
    /// </summary>
    /// <param name="spelling">The letter and its sharp or flat, as written.</param>
    /// <param name="natural">The semitones of the letter.</param>
    /// <param name="shift">The shift of the sharp or flat.</param>
    /// <param name="octave">The octave as written.</param>
    /// <param name="marks">Whether accented, the octaves up and the steps held.</param>
    /// <returns>The step, or the mistake with the candidates.</returns>
    let private spelled spelling natural shift octave marks =
        let accented, ups, held = marks
        let number = (octave + 1) * 12 + natural + shift

        match isSpelling natural shift with
        | false -> Error(NoSuchNote spelling, [ names[number % 12] + string (number / 12 - 1) + marksText accented ups held ])
        | true ->
            match Note.ofNumber number |> Result.bind (Note.shiftOctaves ups) with
            | Ok note -> Ok(Sounds { Note = note; Accented = accented; Held = held })
            | Error _ ->
                let highest =
                    [ 9..-1..0 ]
                    |> List.tryFind (fun lower -> Note.ofNumber ((lower + 1) * 12 + natural + shift) |> Result.isOk)

                Error(NoteBeyondRange, highest |> Option.map (fun lower -> spelling + string lower + marksText accented 0 held) |> Option.toList)

    /// <summary>
    /// The kind of mistake a token that starts with something other than a note or a dot is, and the spelling it may have meant.
    /// </summary>
    /// <param name="token">The token.</param>
    /// <param name="first">Its first character.</param>
    /// <returns>The kind and the candidates.</returns>
    let private unknownStart token first =
        match first with
        | '!'
        | '^'
        | '~' -> MarkWithoutNote first, []
        | 'x' -> HitSignInNotes first, []
        | _ when Char.IsAsciiLetterOrDigit first -> UnknownNoteLetter first, [ String.map Char.ToLowerInvariant token ]
        | _ -> StrayCharacter first, []

    /// <summary>
    /// Reads one token of a text of notes, without the nearest spelling: a rest, or a note, or the kind of mistake and the candidates for the nearest spelling.
    /// </summary>
    /// <param name="first">The first character of the token.</param>
    /// <param name="more">The characters after it.</param>
    /// <returns>The step, or the mistake with its candidates.</returns>
    let private readRaw first more =
        let all = first :: more
        let spellingOf shift = Lexing.textOf (first :: List.truncate (abs shift) more)
        let missingOctave shift rest = Error(MissingOctave, [ spellingOf shift + "3" + Lexing.textOf rest ])

        match first, more with
        | '.', [] -> Ok Silent
        | '.', stray :: _ -> Error(StrayCharacter stray, [ "." ])
        | NaturalLetter natural, Shift(shift, Digits(octave, Marks(accented, ups, held, []))) ->
            spelled (spellingOf shift) natural shift octave (accented, ups, held)
        | NaturalLetter _, Shift(_, Digits(_, Marks(_, _, _, (stray :: _ as leftover)))) ->
            let kept = List.take (List.length all - List.length leftover) all @ List.filter isMark leftover
            Error(UnknownMark stray, [ Lexing.textOf kept ])
        | NaturalLetter _, Shift(shift, rest) when shift <> 0 -> missingOctave shift rest
        | NaturalLetter _, Shift(shift, ([] | ('!' | '^' | '~') :: _ as rest)) -> missingOctave shift rest
        | NaturalLetter _, Shift(_, found :: rest) ->
            Error(UnknownAccidental found, [ 's'; 'b' ] |> List.map (fun sign -> string first + string sign + Lexing.textOf rest))
        | _ -> Error(unknownStart (Lexing.textOf all) first)

    /// <summary>
    /// The letters of a word cut at each plus sign.
    /// </summary>
    /// <param name="characters">The letters.</param>
    /// <returns>The pieces, one more than there are plus signs.</returns>
    let private pieces characters =
        List.foldBack
            (fun character found ->
                match character, found with
                | '+', _ -> [] :: found
                | _, piece :: others -> (character :: piece) :: others
                | _, [] -> [ [ character ] ])
            characters
            [ [] ]

    /// <summary>
    /// One note of a chord read from its piece of the word.
    /// </summary>
    /// <param name="piece">The letters of the piece.</param>
    /// <returns>The note with its marks, or what is wrong and the spellings to try for the piece.</returns>
    let private noteOf piece =
        match piece with
        | [] -> Error(NoteMissing, [])
        | first :: more ->
            match readRaw first more with
            | Ok(Sounds sounding) -> Ok sounding
            | Ok Silent
            | Ok(Stacked _) -> Error(NoteMissing, [])
            | Error found -> Error found

    /// <summary>
    /// A word read as a note, a silence, or a chord of notes joined by plus signs.
    /// </summary>
    /// <param name="first">The first letter.</param>
    /// <param name="more">The other letters.</param>
    /// <returns>Its meaning, or the first thing wrong and the spellings to try.</returns>
    let private readChord first more =
        match pieces (first :: more) with
        | []
        | [ _ ] -> readRaw first more
        | several ->
            let read = several |> List.map noteOf

            match read |> List.indexed |> List.tryPick (fun (index, found) -> match found with Ok _ -> None | Error wrong -> Some(index, wrong)) with
            | None -> Ok(Stacked(read |> List.choose Result.toOption))
            | Some(index, (kind, spellings)) ->
                let around spelling =
                    several |> List.map Lexing.textOf |> List.updateAt index spelling |> String.concat "+"

                let without = several |> List.filter (noteOf >> Result.isOk) |> List.map Lexing.textOf |> String.concat "+"
                Error(kind, (spellings |> List.map around) @ [ without ])

    /// <summary>
    /// Reads one token of a text of notes.
    /// </summary>
    /// <param name="first">The first character of the token.</param>
    /// <param name="more">The characters after it.</param>
    /// <returns>The step, or the kind of mistake with the nearest spelling the reader itself accepts.</returns>
    /// <remarks>
    /// The nearest spelling is the first candidate, in the order given, that this same reader reads without a fault.
    /// </remarks>
    let read first more = Reading.withNearest readChord first more
