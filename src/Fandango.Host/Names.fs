namespace Fandango.Host

open System
open System.IO
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.EditorServices
open FSharp.Compiler.Text
open FSharp.Compiler.Tokenization

/// <summary>
/// Where the caret stands when names are asked for.
/// </summary>
type Question =
    {
        /// The lines the song needs above it, which the editor does not show.
        Opens: string list
        /// The text of the editor.
        Text: string
        /// The caret, in characters.
        Offset: int
    }

/// <summary>
/// What came back for a question.
/// </summary>
type Answer =
    | Offered of string list
    | Overtaken
    | Unavailable of string

/// <summary>
/// The source of names an editor asks, and how to let it go.
/// </summary>
type Names =
    {
        /// Asks for the names at a caret.
        Ask: Question -> Async<Answer>
        /// Lets the source go.
        Close: unit -> unit
    }

/// <summary>
/// What an editor does about the caret.
/// </summary>
type Wanted =
    | Ready of Row list
    | Asking of start: int
    | Nothing

/// <summary>
/// The F# compiler this program carries.
/// </summary>
type private Reader =
    {
        /// What reads a script.
        Checker: FSharpChecker
    }

/// <summary>
/// What the one reader of questions is sent.
/// </summary>
type private Request =
    | Put of Question * AsyncReplyChannel<Answer>
    | Leave

module Names =

    let private script = Path.Combine(Path.GetTempPath(), "fandango-desk.fsx")

    /// <summary>
    /// The names worth showing for what has been typed: those that begin with it, then those that hold it.
    /// </summary>
    /// <param name="typed">What has been typed of the name.</param>
    /// <param name="names">The names offered.</param>
    /// <returns>The names, each group in the order it came. All of them, when nothing has been typed.</returns>
    /// <example><code>[ "A0"; "Part"; "Parts" ] |> Names.narrowed "par"</code></example>
    let narrowed typed names =
        let near = StringComparison.OrdinalIgnoreCase
        let begins, others = names |> List.partition (fun name -> (string name).StartsWith(string typed, near))
        begins @ (others |> List.filter (fun name -> (string name).Contains(string typed, near)))

    /// <summary>
    /// Whether a typed character opens the list by itself.
    /// </summary>
    /// <param name="character">The character.</param>
    /// <returns>Whether it does.</returns>
    /// <example><code>Names.opens '.'</code></example>
    let opens character =
        Char.IsLetterOrDigit character || character = '.' || character = '"'

    /// <summary>
    /// What an editor does about the caret: shows the signs of a music text, asks for the names of the word begun, or nothing.
    /// </summary>
    /// <param name="text">The text of the editor.</param>
    /// <param name="offset">The caret, in characters.</param>
    /// <returns>What to do. Nothing, inside a number.</returns>
    /// <example><code>Names.wanted "Notes." 6</code></example>
    let wanted text offset =
        match Completion.asked text offset with
        | Music rows -> Ready rows
        | Asked.Names ->
            let start = offset - Completion.typed text offset

            match text |> Seq.tryItem start |> Option.exists Char.IsDigit with
            | true -> Nothing
            | false -> Asking start

    /// <summary>
    /// The rows for the word that began at a place, narrowed by what stands before the caret now.
    /// </summary>
    /// <param name="start">Where the word began when the names were asked for.</param>
    /// <param name="names">The names that came.</param>
    /// <param name="text">The text as it is now.</param>
    /// <param name="caret">The caret as it is now.</param>
    /// <returns>The rows. None, when the caret has left the word.</returns>
    /// <example><code>Names.rows 0 [ "Part"; "Song" ] "Pa" 2</code></example>
    let rows start names text caret =
        let dropped = Completion.typed text caret

        match caret - dropped = start with
        | false -> []
        | true ->
            names
            |> narrowed (text.Substring(start, dropped))
            |> List.map (fun name -> { Shown = name; Written = name; Dropped = dropped; Past = 0; Holes = [] })

    /// <summary>
    /// The names at the caret, as the compiler knows them.
    /// </summary>
    /// <param name="question">The text and the caret.</param>
    /// <param name="reader">The compiler.</param>
    /// <returns>The answer.</returns>
    /// <remarks>Scripts are read against the runtime the program brings, never against an installed one.</remarks>
    let private consulted question reader =
        async {
            let written, shift = Completion.prepared (Completion.references AppContext.BaseDirectory) question.Opens question.Text
            let line, column = Completion.position question.Text question.Offset
            let source = SourceText.ofString written
            let! options, _ = reader.Checker.GetProjectOptionsFromScript(script, source, assumeDotNetFramework = false, useSdkRefs = false)
            let! parsed, answer = reader.Checker.ParseAndCheckFileInProject(script, 0, source, options)

            return
                match answer with
                | FSharpCheckFileAnswer.Aborted -> Unavailable "The names could not be read. They are asked for again at the next letter."
                | FSharpCheckFileAnswer.Succeeded found ->
                    let shown = source.GetLineString(line + shift)
                    let name = QuickParse.GetPartialLongNameEx(shown, column - 1)

                    let words =
                        match name.QualifyingIdents with
                        | [] when name.LastDotPos.IsNone -> FSharpKeywords.KeywordNames
                        | _ -> []

                    found.GetDeclarationListInfo(Some parsed, line + shift + 1, shown, name).Items
                    |> Array.map _.NameInList
                    |> List.ofArray
                    |> fun names -> names @ words |> List.distinct |> Offered
        }

    /// <summary>
    /// The F# compiler this program carries, as a source of names. It is kept until it is let go.
    /// </summary>
    /// <returns>The source.</returns>
    /// <remarks>
    /// Questions wait in one line. One that a later question has overtaken is not put to the compiler, so fast typing
    /// never builds a queue.
    /// </remarks>
    /// <example><code>Names.fromCompiler ()</code></example>
    let fromCompiler () =
        let compiler = lazy { Checker = FSharpChecker.Create() }

        let reader =
            MailboxProcessor.Start(fun inbox ->
                let rec serve () =
                    async {
                        match! inbox.Receive() with
                        | Leave -> ()
                        | Put(_, reply) when inbox.CurrentQueueLength > 0 ->
                            reply.Reply Overtaken
                            return! serve ()
                        | Put(question, reply) ->
                            let! answer = compiler.Value |> consulted question
                            reply.Reply answer
                            return! serve ()
                    }

                serve ())

        { Ask = fun question -> reader.PostAndAsyncReply(fun reply -> Put(question, reply))
          Close = fun () -> reader.Post Leave }
