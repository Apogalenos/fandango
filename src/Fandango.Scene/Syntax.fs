namespace Fandango.Scene

open System.Text.RegularExpressions

/// <summary>
/// What a run of letters in a line of F# is, as far as its colour goes.
/// </summary>
type Word =
    | Keyword
    | Quoted
    | Number
    | Owner
    | Remark

module Syntax =

    let private words =
        [ "(?<remark>//.*)"
          "(?<quoted>\"[^\"]*\"?)"
          "(?<number>\\b\\d[\\d_]*(\\.\\d*)?)"
          "(?<keyword>\\b(let|in|match|with|fun|function|open|if|then|else|rec|and|type|of|module|true|false)\\b|\\|>|>>|->)"
          "(?<owner>\\b[A-Z]\\w*(?=\\.))" ]
        |> String.concat "|"
        |> Regex

    /// <summary>
    /// The coloured runs of one line. What is not named keeps the colour of plain text.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <returns>Where each run begins, how long it is, and what it is.</returns>
    /// <example><code>"let bass = 1" |> Syntax.runs</code></example>
    let runs line =
        [ for found in words.Matches line do
              let named =
                  [ "remark", Remark
                    "quoted", Quoted
                    "number", Number
                    "keyword", Keyword
                    "owner", Owner ]
                  |> List.tryPick (fun (group, word) ->
                      match found.Groups[group].Success with
                      | true -> Some word
                      | false -> None)

              match named with
              | Some word -> found.Index, found.Length, word
              | None -> () ]
