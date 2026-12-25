namespace Fandango.Reading

open System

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
    /// Tells the signs that repeat from the words of a text: a repeat of what its bar says, with its count when that is a number, and the bar before once more.
    /// </summary>
    /// <param name="word">The word.</param>
    /// <returns>Which of them it is.</returns>
    let private (|Again|SameBar|Spoken|) word =
        match word.First, word.More with
        | ':', digits when digits |> List.forall Char.IsAsciiDigit ->
            Again(digits |> List.fold (fun total digit -> min 1000 (total * 10 + int digit - int '0')) 0)
        | '%', [] -> SameBar
        | _ -> Spoken

    /// <summary>
    /// The place of a word.
    /// </summary>
    /// <param name="number">The number of its bar.</param>
    /// <param name="index">The step it is in its bar.</param>
    /// <param name="word">The word.</param>
    /// <returns>The place.</returns>
    let private placeOf number index word =
        { Bar = number; Step = index; Character = word.At }

    /// <summary>
    /// The fault of a word.
    /// </summary>
    /// <param name="number">The number of its bar.</param>
    /// <param name="index">The step it is in its bar.</param>
    /// <param name="word">The word.</param>
    /// <param name="kind">What is wrong with it.</param>
    /// <param name="nearest">What would have been right.</param>
    /// <returns>The fault.</returns>
    let private faultOf number index word kind nearest =
        { Fault.Place = placeOf number index word
          Token = Lexing.textOf (word.First :: word.More)
          Kind = kind
          Nearest = nearest }

    /// <summary>
    /// One word of a bar read as a step.
    /// </summary>
    /// <param name="readWord">Reads the letters of a word.</param>
    /// <param name="number">The number of the bar.</param>
    /// <param name="index">The step it is in the bar, counted from one.</param>
    /// <param name="word">The word.</param>
    /// <returns>The step, or its fault.</returns>
    let private step readWord number index word =
        match word with
        | Again _ -> Error(faultOf number index word RepeatNotLast None)
        | SameBar -> Error(faultOf number index word SameBarNotAlone None)
        | Spoken ->
            match readWord word.First word.More with
            | Ok reading -> Ok { Place = placeOf number index word; Token = Lexing.textOf (word.First :: word.More); Reading = reading }
            | Error(kind, nearest) -> Error(faultOf number index word kind nearest)

    /// <summary>
    /// The words of a bar that are steps, and how many times they are said, or the fault of the repeat that ends the bar.
    /// </summary>
    /// <param name="cut">The bar, which has a word.</param>
    /// <returns>The words and the times.</returns>
    let private timesOf cut =
        let count = List.length cut.Words

        match List.last cut.Words, List.truncate (count - 1) cut.Words with
        | Again _ as last, [] -> [], Error(faultOf cut.Number count last NothingToRepeat None)
        | Again times, written when times >= 2 && times <= 64 -> written, Ok times
        | Again times as last, written ->
            let nearest =
                match times < 2 with
                | true -> ":2"
                | false -> ":64"

            written, Error(faultOf cut.Number count last RepeatBeyondRange (Some nearest))
        | _ -> cut.Words, Ok 1

    /// <summary>
    /// Steps said several times over, numbered on from the first.
    /// </summary>
    /// <param name="number">The number of the bar they are now in.</param>
    /// <param name="times">How many times.</param>
    /// <param name="steps">The steps.</param>
    /// <returns>The steps of the bar; each keeps the character it was written at.</returns>
    let private repeated number times steps =
        List.replicate times steps
        |> List.concat
        |> List.mapi (fun index { Place = place; Token = token; Reading = reading } ->
            { Place = { Bar = number; Step = index + 1; Character = place.Character }; Token = token; Reading = reading })

    /// <summary>
    /// One bar read, given the steps of the bar before it.
    /// </summary>
    /// <param name="readWord">Reads the letters of a word.</param>
    /// <param name="before">The steps of the bar before, none of them when it has a fault, or nothing for the first bar.</param>
    /// <param name="cut">The bar.</param>
    /// <returns>The bar, or its faults.</returns>
    let private bar readWord before cut =
        match cut.Words, before with
        | [], _ ->
            Error
                [ { Fault.Place = { Bar = cut.Number; Step = 1; Character = cut.Ends }
                    Token = cut.Closer
                    Kind = EmptyBar
                    Nearest = None } ]
        | [ SameBar ], Some steps -> Ok { Number = cut.Number; Steps = repeated cut.Number 1 steps }
        | [ SameBar as word ], None -> Error [ faultOf cut.Number 1 word NoBarBefore None ]
        | _ ->
            let words, times = timesOf cut
            let steps = words |> List.mapi (fun index word -> step readWord cut.Number (index + 1) word)

            match steps |> List.choose (function Error fault -> Some fault | Ok _ -> None), times with
            | [], Ok count -> Ok { Number = cut.Number; Steps = steps |> List.choose Result.toOption |> repeated cut.Number count }
            | faults, Ok _ -> Error faults
            | faults, Error fault -> Error(faults @ [ fault ])

    /// <summary>
    /// A whole text read bar by bar, every word by the same function.
    /// </summary>
    /// <param name="readWord">Reads the letters of a word: its meaning, or what is wrong and the nearest spelling.</param>
    /// <param name="text">The text.</param>
    /// <returns>The bars, or every fault of the text in order.</returns>
    /// <remarks>A repeat at the end of a bar and a bar that is the same as the one before are written out here, so no reader of words meets them.</remarks>
    let over readWord text =
        match Lexing.bars text with
        | [] ->
            Error
                [ { Fault.Place = { Bar = 1; Step = 1; Character = 1 }
                    Token = ""
                    Kind = EmptyText
                    Nearest = None } ]
        | cuts ->
            let bars =
                cuts
                |> List.mapFold
                    (fun before cut ->
                        let read = bar readWord before cut
                        read, Some(read |> Result.map _.Steps |> Result.defaultValue []))
                    None
                |> fst

            match bars |> List.collect (function Error faults -> faults | Ok _ -> []) with
            | [] -> Ok(bars |> List.choose Result.toOption)
            | faults -> Error faults
