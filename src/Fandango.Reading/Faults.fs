namespace Fandango.Reading

/// <summary>
/// What kind of mistake a fault is.
/// </summary>
type FaultKind =
    | EmptyText
    | EmptyBar
    | UnknownNoteLetter of letter: char
    | NoSuchNote of spelling: string
    | UnknownAccidental of found: char
    | MissingOctave
    | NoteBeyondRange
    | UnknownMark of mark: char
    | MarkWithoutNote of mark: char
    | HitSignInNotes of sign: char
    | NoteSignInHits of sign: char
    | StrayCharacter of found: char
    | NotAStrength
    | StrengthBeyondRange
    | NotAPedalSign
    | NothingToKeep
    | NoteMissing
    | RepeatNotLast
    | RepeatBeyondRange
    | NothingToRepeat
    | SameBarNotAlone
    | NoBarBefore

/// <summary>
/// One mistake in a text: where it is, the token that is wrong, what kind of mistake it is and the nearest spelling that would have been right.
/// </summary>
/// <remarks>
/// The place of an empty text is bar 1, step 1, character 1. The place of an empty bar is its number, step 1 and the character of the divider that ends it, or the one after the last character when it ends the text, and its token is the divider or nothing.
/// </remarks>
type Fault =
    {
        /// Where the token stood in the text.
        Place: Place
        /// The token that is wrong, as written.
        Token: string
        /// What kind of mistake it is.
        Kind: FaultKind
        /// The nearest spelling the reader itself would have accepted, when there is one.
        Nearest: string option
    }

module Fault =

    /// <summary>
    /// What is wrong, in plain words, for the kinds of mistake that name a token.
    /// </summary>
    /// <param name="kind">The kind of mistake.</param>
    /// <returns>The words, without a capital letter, a full stop or a place.</returns>
    let private whatIsWrong kind =
        match kind with
        | EmptyText -> "the text is empty"
        | EmptyBar -> "the bar is empty"
        | UnknownNoteLetter letter -> $"no note starts with the letter {letter}"
        | NoSuchNote spelling -> $"no note is spelled {spelling}"
        | UnknownAccidental found -> $"{found} is neither a sharp (s) nor a flat (b)"
        | MissingOctave -> "the octave is missing"
        | NoteBeyondRange -> "the note is out of range"
        | UnknownMark mark -> $"{mark} is not a mark of a note (!, ^ or ~)"
        | MarkWithoutNote mark -> $"the mark {mark} has no note before it"
        | HitSignInNotes sign -> $"{sign} is a hit, and a text of notes holds notes and dots only"
        | NoteSignInHits sign -> $"{sign} belongs to a text of notes, and a text of hits holds x and dots only"
        | StrayCharacter found -> $"{found} belongs to neither a text of notes nor a text of hits"
        | NotAStrength -> "a strength is a whole number from 1 to 100, or a dot"
        | StrengthBeyondRange -> "a strength goes from 1 to 100"
        | NotAPedalSign -> "the pedal is written with x (down), ~ (kept down) and a dot (up)"
        | NothingToKeep -> "the pedal is not down before this step"
        | NoteMissing -> "a + stands between two notes of a chord"
        | RepeatNotLast -> "a repeat ends its bar"
        | RepeatBeyondRange -> "a bar's contents are repeated from 2 to 64 times"
        | NothingToRepeat -> "the bar has nothing before the repeat"
        | SameBarNotAlone -> "a % is a bar of its own"
        | NoBarBefore -> "there is no bar before this one"

    /// <summary>
    /// What stands before the words: the token and a colon, except for a fault of the whole text or of a whole bar, which is not about one token.
    /// </summary>
    /// <param name="fault">The fault.</param>
    /// <returns>The lead, which is empty when the fault names no token.</returns>
    let private lead fault =
        match fault.Kind with
        | EmptyText
        | EmptyBar -> ""
        | UnknownNoteLetter _
        | NoSuchNote _
        | UnknownAccidental _
        | MissingOctave
        | NoteBeyondRange
        | UnknownMark _
        | MarkWithoutNote _
        | HitSignInNotes _
        | NoteSignInHits _
        | StrayCharacter _
        | NotAStrength
        | StrengthBeyondRange
        | NotAPedalSign
        | NothingToKeep
        | NoteMissing
        | RepeatNotLast
        | RepeatBeyondRange
        | NothingToRepeat
        | SameBarNotAlone
        | NoBarBefore -> $"{fault.Token}: "

    /// <summary>
    /// A fault as one plain sentence in British English: the token, what is wrong, the bar, the step and the character, and the nearest spelling when there is one.
    /// </summary>
    /// <param name="fault">The fault.</param>
    /// <returns>The sentence.</returns>
    /// <example><code>faults |> List.map Fault.sentence</code></example>
    /// <remarks>
    /// For example: fz3: z is neither a sharp (s) nor a flat (b) at bar 2, step 2, character 12; did you mean fs3?
    /// </remarks>
    let sentence fault =
        let place = fault.Place
        let words = whatIsWrong fault.Kind
        let head = lead fault + words

        let opening =
            match lead fault with
            | "" -> String.mapi (fun index letter -> match index with | 0 -> System.Char.ToUpperInvariant letter | _ -> letter) head
            | _ -> head

        let suggestion =
            match fault.Nearest with
            | Some nearest -> $"; did you mean {nearest}?"
            | None -> "."

        $"{opening} at bar {place.Bar}, step {place.Step}, character {place.Character}{suggestion}"
