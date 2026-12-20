namespace Fandango.Reading

module internal Reading =

    /// <summary>
    /// Adds the nearest spelling to the way a token is read: the first candidate that the same reading accepts without a fault.
    /// </summary>
    /// <param name="readRaw">Reads the characters of a token into its meaning, or into the kind of mistake and the candidates, most likely first.</param>
    /// <param name="first">The first character of the token.</param>
    /// <param name="more">The characters after it.</param>
    /// <returns>The meaning, or the kind of mistake with the nearest spelling, if any candidate reads.</returns>
    let withNearest readRaw first more =
        let accepts candidate =
            match List.ofSeq candidate with
            | head :: tail -> readRaw head tail |> Result.isOk
            | [] -> false

        match readRaw first more with
        | Ok meaning -> Ok meaning
        | Error(kind, candidates) -> Error(kind, candidates |> List.tryFind accepts)

    /// <summary>
    /// Reads one token of a bar: the meaning, or the fault with its place.
    /// </summary>
    /// <param name="readWord">Reads the characters of one token into its meaning, or into the kind of mistake and the nearest spelling.</param>
    /// <param name="number">The number of the bar.</param>
    /// <param name="index">The number of the step in the bar.</param>
    /// <param name="word">The token.</param>
    /// <returns>The read step, or the fault.</returns>
    let private step readWord number index word =
        let place = { Bar = number; Step = index; Character = word.At }
        let token = Lexing.textOf (word.First :: word.More)

        match readWord word.First word.More with
        | Ok reading -> Ok { Place = place; Token = token; Reading = reading }
        | Error(kind, nearest) -> Error { Fault.Place = place; Token = token; Kind = kind; Nearest = nearest }

    /// <summary>
    /// Reads one cut bar: every step, or every fault of its steps together, or the one fault of an empty bar.
    /// </summary>
    /// <param name="readWord">Reads the characters of one token.</param>
    /// <param name="cut">The cut bar.</param>
    /// <returns>The read bar, or its faults.</returns>
    let private bar readWord cut =
        match cut.Words with
        | [] ->
            Error
                [ { Fault.Place = { Bar = cut.Number; Step = 1; Character = cut.Ends }
                    Token = cut.Closer
                    Kind = EmptyBar
                    Nearest = None } ]
        | words ->
            let steps = words |> List.mapi (fun index word -> step readWord cut.Number (index + 1) word)

            match steps |> List.choose (function Error fault -> Some fault | Ok _ -> None) with
            | [] -> Ok { Number = cut.Number; Steps = steps |> List.choose Result.toOption }
            | faults -> Error faults

    /// <summary>
    /// Reads a whole text, bar by bar, and gives every fault of the whole text together rather than the first.
    /// </summary>
    /// <param name="readWord">Reads the characters of one token into its meaning, or into the kind of mistake and the nearest spelling.</param>
    /// <param name="text">The text.</param>
    /// <returns>The bars, or every fault in the order of the text.</returns>
    let over readWord text =
        match Lexing.bars text with
        | [] ->
            Error
                [ { Fault.Place = { Bar = 1; Step = 1; Character = 1 }
                    Token = ""
                    Kind = EmptyText
                    Nearest = None } ]
        | cuts ->
            let bars = cuts |> List.map (bar readWord)

            match bars |> List.collect (function Error faults -> faults | Ok _ -> []) with
            | [] -> Ok(bars |> List.choose Result.toOption)
            | faults -> Error faults
