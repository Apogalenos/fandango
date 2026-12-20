namespace Fandango.Reading

open System

/// <summary>
/// A token of a text cut out: where it starts and the characters it is made of, never none.
/// </summary>
type internal Word =
    {
        /// The character where the token starts, counted from one.
        At: int
        /// The first character.
        First: char
        /// The characters after the first.
        More: char list
    }

/// <summary>
/// A bar of a text cut out, before its tokens are read.
/// </summary>
type internal CutBar =
    {
        /// The number of the bar, counted from one.
        Number: int
        /// The tokens of the bar, in order.
        Words: Word list
        /// The character of the divider that ends the bar, or the one after the text when the text ends it.
        Ends: int
        /// The divider that ends the bar, or nothing when the text ends it.
        Closer: string
    }

/// <summary>
/// A piece of a text cut out: a divider of bars, or a token.
/// </summary>
type private Lexeme =
    | Divider of at: int
    | Token of Word

module internal Lexing =

    /// <summary>
    /// Whether a character is part of a token: neither a blank nor the divider of bars.
    /// </summary>
    /// <param name="character">The character.</param>
    /// <returns>True when it belongs to a token.</returns>
    let private inside character = not (Char.IsWhiteSpace character || character = '|')

    /// <summary>
    /// The text of a list of characters.
    /// </summary>
    /// <param name="characters">The characters.</param>
    /// <returns>The text.</returns>
    let textOf characters = characters |> List.map string |> String.concat ""

    /// <summary>
    /// Splits a list at the first element that fails a test.
    /// </summary>
    /// <param name="holds">The test.</param>
    /// <param name="items">The list.</param>
    /// <returns>The longest start of the list whose elements pass, and the rest.</returns>
    let splitWhile holds items =
        let start = List.takeWhile holds items
        start, List.skip (List.length start) items

    /// <summary>
    /// Cuts a list of characters into tokens and dividers, keeping the place where each starts.
    /// </summary>
    /// <param name="at">The place of the first character, counted from one.</param>
    /// <param name="found">The lexemes found so far, last first.</param>
    /// <param name="characters">The characters still to cut.</param>
    /// <returns>The lexemes, in order.</returns>
    let rec private cut at found characters =
        match characters with
        | [] -> List.rev found
        | '|' :: rest -> cut (at + 1) (Divider at :: found) rest
        | first :: after when inside first ->
            let more, rest = splitWhile inside after
            cut (at + 1 + List.length more) (Token { At = at; First = first; More = more } :: found) rest
        | _ :: rest -> cut (at + 1) found rest

    /// <summary>
    /// Gathers lexemes into bars, a divider closing the bar it follows.
    /// </summary>
    /// <param name="length">The number of characters of the text.</param>
    /// <param name="number">The number of the bar being gathered.</param>
    /// <param name="words">The tokens of that bar so far, last first.</param>
    /// <param name="closed">The bars closed so far, last first.</param>
    /// <param name="lexemes">The lexemes still to gather.</param>
    /// <returns>The bars, in order.</returns>
    let rec private gather length number words closed lexemes =
        match lexemes with
        | [] ->
            let last = { Number = number; Words = List.rev words; Ends = length + 1; Closer = "" }
            List.rev (last :: closed)
        | Divider at :: rest ->
            let bar = { Number = number; Words = List.rev words; Ends = at; Closer = "|" }
            gather length (number + 1) [] (bar :: closed) rest
        | Token word :: rest -> gather length number (word :: words) closed rest

    /// <summary>
    /// Cuts a text into bars of tokens: blanks separate tokens, a divider ends a bar, and nothing is read yet.
    /// </summary>
    /// <param name="text">The text; a missing one (null) is read as an empty one.</param>
    /// <returns>No bars at all when the text holds no token and no divider, else every bar, empty ones included.</returns>
    let bars text =
        let written = text |> Option.ofObj |> Option.defaultValue ""

        match cut 1 [] (List.ofSeq written) with
        | [] -> []
        | lexemes -> gather (String.length written) 1 [] [] lexemes
