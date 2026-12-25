#load "tools/SourceRules.fs"

open System
open System.Diagnostics
open System.IO
open System.Text
open System.Text.RegularExpressions
open System.Threading.Tasks
open System.Xml.Linq
open Fandango.Tools.SourceRules

let root =
    Environment.GetEnvironmentVariable "FANDANGO_ROOT"
    |> Option.ofObj
    |> Option.filter (fun value -> value <> "")
    |> Option.defaultValue __SOURCE_DIRECTORY__

/// <summary>
/// The repository path of a path relative to it.
/// </summary>
/// <param name="relative">The path relative to the repository.</param>
/// <returns>The repository path.</returns>
let fullPath relative = Path.Combine(root, relative)

/// <summary>
/// Reads a repository file's text.
/// </summary>
/// <param name="relative">The file's path, relative to the repository.</param>
/// <returns>The file's text.</returns>
let readText relative = File.ReadAllText(fullPath relative)

/// <summary>
/// Splits text into lines.
/// </summary>
/// <param name="text">The text to split.</param>
/// <returns>The lines.</returns>
let lines text = Regex.Split(text, "\r?\n")

/// <summary>
/// Runs a program in the repository and returns its exit code and standard output.
/// </summary>
/// <param name="program">The program to run.</param>
/// <param name="arguments">The program's arguments.</param>
/// <returns>The exit code and the standard output.</returns>
let capture program arguments =
    let info =
        ProcessStartInfo(
            FileName = program, Arguments = arguments, WorkingDirectory = root,
            RedirectStandardOutput = true, RedirectStandardError = true, UseShellExecute = false)
    use started = Process.Start info
    let errors = started.StandardError.ReadToEndAsync()
    let output = started.StandardOutput.ReadToEnd()
    started.WaitForExit()
    errors.Wait()
    started.ExitCode, output

/// <summary>
/// Runs a program in the repository with its output shown.
/// </summary>
/// <param name="program">The program to run.</param>
/// <param name="arguments">The program's arguments.</param>
/// <returns>The program's exit code.</returns>
let run program arguments =
    let info = ProcessStartInfo(FileName = program, Arguments = arguments, WorkingDirectory = root, UseShellExecute = false)
    use started = Process.Start info
    started.WaitForExit()
    started.ExitCode

/// <summary>
/// Runs git with the given arguments and returns its exit code and output.
/// </summary>
/// <param name="arguments">The git arguments.</param>
/// <returns>The exit code and the output.</returns>
let git arguments = capture "git" arguments

/// <summary>
/// The size a git cat-file header announces for a blob.
/// </summary>
/// <param name="header">The header's fields: the object name, its type and its size.</param>
/// <returns>The size when the header is that of a blob, otherwise none.</returns>
let private (|BlobOfSize|_|) header =
    match header with
    | [| _; "blob"; size |] ->
        match Int32.TryParse size with
        | true, length -> Some length
        | _ -> None
    | _ -> None

/// <summary>
/// The committed text of every given file at HEAD, read by one git process.
/// </summary>
/// <param name="paths">The files' paths.</param>
/// <returns>For each path, the text, or None when the file is not at HEAD.</returns>
/// <remarks>
/// One git process answers every request in order; a blob is decoded as the text a git show would print, and anything
/// else, or an answer that stops early, is None.
/// </remarks>
let atHeadAll paths =
    let request = paths |> List.map (fun path -> $"HEAD:{path}\n") |> String.concat ""
    let info =
        ProcessStartInfo(
            FileName = "git", Arguments = "cat-file --batch", WorkingDirectory = root,
            RedirectStandardInput = true, RedirectStandardOutput = true, RedirectStandardError = true, UseShellExecute = false,
            StandardInputEncoding = UTF8Encoding false)
    use started = Process.Start info
    let errors = started.StandardError.ReadToEndAsync()
    let writing = Task.Run(Action(fun () -> started.StandardInput.Write request; started.StandardInput.Close()))
    use buffer = new MemoryStream()
    started.StandardOutput.BaseStream.CopyTo buffer
    writing.Wait()
    started.WaitForExit()
    errors.Wait()
    let answer = buffer.ToArray()
    let textAt start size =
        use reader = new StreamReader(new MemoryStream(answer, start, size), UTF8Encoding false, true)
        reader.ReadToEnd()
    let rec read position remaining =
        match remaining with
        | [] -> []
        | path :: rest ->
            let lineEnd = if position < answer.Length then Array.IndexOf(answer, 10uy, position) else -1
            let header = if lineEnd < 0 then [||] else (Encoding.UTF8.GetString(answer, position, lineEnd - position)).Split ' '
            match lineEnd, header with
            | -1, _ -> remaining |> List.map (fun left -> left, None)
            | _, BlobOfSize size when lineEnd + 1 + size <= answer.Length ->
                (path, Some(textAt (lineEnd + 1) size)) :: read (lineEnd + 1 + size + 1) rest
            | _, BlobOfSize _ -> remaining |> List.map (fun left -> left, None)
            | _ -> (path, None) :: read (lineEnd + 1) rest
    read 0 paths |> Map.ofList

/// <summary>
/// The committed text of a file at HEAD, if it exists there.
/// </summary>
/// <param name="path">The file's path.</param>
/// <returns>The text, or None when the file is not at HEAD.</returns>
let atHead path = atHeadAll [ path ] |> Map.find path

let repositoryFiles =
    snd (git "ls-files --cached --others --exclude-standard")
    |> lines
    |> Array.filter (fun path -> path <> "" && File.Exists(fullPath path))
    |> Array.distinct

/// <summary>
/// Whether the path lies under the folder.
/// </summary>
/// <param name="folder">The folder's name.</param>
/// <param name="path">The path to test.</param>
/// <returns>True when the path lies under the folder.</returns>
let underFolder folder path = Regex($"^{Regex.Escape folder}/").Match(path).Success

let private extension = Regex(@"\.[^./]*$")

/// <summary>
/// Whether the path has one of the given extensions.
/// </summary>
/// <param name="extensions">The extensions to accept.</param>
/// <param name="path">The path to test.</param>
/// <returns>True when the path's extension is one of them.</returns>
let withExtension extensions path = List.contains (extension.Match path).Value extensions

/// <summary>
/// One finding of a check, with its check, location and problem.
/// </summary>
type Finding =
    {
        /// The check that found it.
        Check: string
        /// Where it was found.
        Location: string
        /// What is wrong.
        Problem: string
    }

/// <summary>
/// A finding of a check.
/// </summary>
/// <param name="check">The check that found it.</param>
/// <param name="location">Where it was found.</param>
/// <param name="problem">What is wrong.</param>
/// <returns>The finding.</returns>
let finding check location problem = { Check = check; Location = location; Problem = problem }

/// <summary>
/// The meaningful lines of a guard data file: text after a hash and blank lines removed.
/// </summary>
/// <param name="relative">The data file's path, relative to the repository.</param>
/// <returns>The meaningful lines.</returns>
let dataLines relative =
    File.ReadAllLines(fullPath relative)
    |> Array.map (fun line -> line.Split '#' |> Array.head)
    |> Array.map _.Trim()
    |> Array.filter (fun line -> line <> "")

/// <summary>
/// Source text with comments and string literals blanked, so checks see only code.
/// </summary>
/// <param name="text">The source text.</param>
/// <returns>The text with comments and string literals blanked.</returns>
let codeOnly text =
    let withoutStrings = Regex.Replace(text, "\"\"\".*?\"\"\"|@\"(?:[^\"]|\"\")*\"|\"(?:[^\"\\\\]|\\\\.)*\"", "\"\"")
    Regex.Replace(withoutStrings, "//.*$", "", RegexOptions.Multiline)

let statusLine = Regex(@"^\s*-\s*\*\*Status:\*\*")

/// <summary>
/// The text with its status line removed.
/// </summary>
/// <param name="text">The document's text.</param>
/// <returns>The text without the status line.</returns>
let withoutStatus text = lines text |> Array.filter (fun line -> not (statusLine.IsMatch line))

/// <summary>
/// Findings for accepted documents that changed beyond their status line.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// An accepted ADR may change only in its status line (ADR-0000).
/// </remarks>
let acceptedDocuments () =
    let documents =
        repositoryFiles |> Array.filter (fun path -> Regex.IsMatch(path, @"^docs/adr/\d{4}-.*\.md$")) |> Array.toList
    let committedTexts = atHeadAll documents
    documents
    |> List.collect (fun path ->
        match Map.find path committedTexts with
        | Some committed when committed.Contains "**Status:** Accepted" || committed.Contains "**Status:** accepted" ->
            match withoutStatus committed = withoutStatus (readText path) with
            | true -> []
            | false -> [ finding "Accepted documents" path "an accepted ADR may change only in its status line" ]
        | _ -> [])

/// <summary>
/// Findings for append-only files whose earlier entries changed.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// DIVERGENCES.md and PITFALLS.md are append-only.
/// </remarks>
let appendOnly () =
    [ "DIVERGENCES.md"; "PITFALLS.md" ]
    |> List.collect (fun path ->
        match atHead path, File.Exists(fullPath path) with
        | Some committed, true when (readText path).StartsWith(committed.TrimEnd()) -> []
        | Some _, true -> [ finding "Append-only files" path "earlier entries were changed or removed" ]
        | Some _, false -> [ finding "Append-only files" path "the file was deleted" ]
        | None, _ -> [])

let spellingRules = dataLines "guard/spelling.words" |> Array.map (fun line -> Regex.Split(line, @"\s+"))

/// <summary>
/// The spelling rules of a kind.
/// </summary>
/// <param name="kind">The rule kind.</param>
/// <returns>The rules of that kind.</returns>
let rulesOfKind kind = spellingRules |> Array.filter (fun fields -> fields[0] = kind)

/// <summary>
/// The stems of the spelling rules of a kind.
/// </summary>
/// <param name="kind">The rule kind.</param>
/// <returns>The stems.</returns>
let stemsOf kind = rulesOfKind kind |> Array.map (fun fields -> fields[1])

let izeEnding = "(e|es|ed|ing|ation|ations|er|ers|able)"
let yzeEnding = "(e|es|ed|ing|er|ers)"
let izeWord = Regex($"""^({String.Join("|", stemsOf "stem")})iz{izeEnding}$""", RegexOptions.IgnoreCase)
let yzeWord = Regex($"""^({String.Join("|", stemsOf "yze")})yz{yzeEnding}$""", RegexOptions.IgnoreCase)
let americanWords = rulesOfKind "word" |> Array.map (fun fields -> fields[1], fields[2]) |> Map.ofArray

let allowanceFields = dataLines "guard/spelling.allowed" |> Array.map (fun line -> Regex.Split(line, @"\s+"))
let allowedEverywhere = allowanceFields |> Array.filter (fun fields -> fields.Length = 1) |> Array.map (fun fields -> fields[0]) |> Set.ofArray
let allowedInFile = allowanceFields |> Array.filter (fun fields -> fields.Length = 2) |> Array.map (fun fields -> fields[0], fields[1]) |> Set.ofArray

/// <summary>
/// Whether the token is allowed at the path.
/// </summary>
/// <param name="path">The file's path.</param>
/// <param name="token">The token to check.</param>
/// <returns>True when the token is allowed everywhere or in the file.</returns>
let isAllowed path token = allowedEverywhere.Contains token || allowedInFile.Contains((path, token))

/// <summary>
/// The British form of an American spelling, if the word is one.
/// </summary>
/// <param name="word">The word to check.</param>
/// <returns>The British form, or None when the word is not an American spelling or is in capitals.</returns>
/// <remarks>
/// Words in capitals (SQL keywords) are left alone.
/// </remarks>
let britishFormOf word =
    let lower = word |> String.map Char.ToLowerInvariant
    let capitals = String.length word > 1 && word |> String.forall (fun letter -> not (Char.IsLower letter))
    match capitals, americanWords.TryFind lower, izeWord.IsMatch word, yzeWord.IsMatch word with
    | true, _, _, _ -> None
    | false, Some british, _, _ -> Some british
    | false, None, true, _ -> Some(Regex.Replace(word, $"iz(?={izeEnding}$)", "is", RegexOptions.IgnoreCase))
    | false, None, false, true -> Some(Regex.Replace(word, $"yz(?={yzeEnding}$)", "ys", RegexOptions.IgnoreCase))
    | false, None, false, false -> None

let properNames = dataLines "guard/proper-names.txt" |> Array.map (fun name -> $@"\b{Regex.Escape name}\b")
let protectedInProse =
    Regex(String.Join("|", Array.append [| @"`[^`\n]*`"; @"https?://\S+"; @"\b[\w.-]+/[\w./-]+"; "\"[^\"\\n]{3,200}\""; "“[^”\\n]{3,200}”" |] properNames))
let urls = Regex(@"https?://\S+")

/// <summary>
/// The prose of a Markdown file as (line number, text).
/// </summary>
/// <param name="text">The Markdown text.</param>
/// <returns>The prose lines with their numbers.</returns>
/// <remarks>
/// Code fences and Sources or References sections are left out.
/// </remarks>
let markdownProse text =
    lines text
    |> Array.mapi (fun index line -> index + 1, line)
    |> Array.fold (fun (inFence, sourcesLevel, kept) (number, line) ->
        let fence = Regex.IsMatch(line, @"^\s*```")
        let heading = Regex.Match(line, @"^(#+)\s+(.*)")
        let level = heading.Groups[1].Length
        let opensSources = heading.Success && Regex.IsMatch(heading.Groups[2].Value, @"\b(Sources|References|Bibliography)\b")
        match fence, inFence, heading.Success, sourcesLevel with
        | true, _, _, _ -> not inFence, sourcesLevel, kept
        | false, true, _, _ -> inFence, sourcesLevel, kept
        | false, false, true, _ when opensSources -> inFence, Some level, kept
        | false, false, true, Some sources when level <= sources -> inFence, None, (number, line) :: kept
        | false, false, _, Some _ -> inFence, sourcesLevel, kept
        | false, false, _, None -> inFence, sourcesLevel, (number, line) :: kept) (false, None, [])
    |> fun (_, _, kept) -> List.rev kept

/// <summary>
/// The findings for a misspelt word.
/// </summary>
/// <param name="path">The file's path.</param>
/// <param name="number">The line number.</param>
/// <param name="word">The misspelt word.</param>
/// <returns>The finding, or none when the word is allowed or already British.</returns>
let misspelt path number word =
    match isAllowed path word, britishFormOf word with
    | false, Some british -> [ finding "British spelling" $"{path}:{number}" $"'{word}' should be '{british}'" ]
    | _ -> []

/// <summary>
/// Spelling findings in numbered lines.
/// </summary>
/// <param name="path">The file's path.</param>
/// <param name="numberedLines">The lines with their numbers.</param>
/// <returns>The findings.</returns>
/// <remarks>
/// A token is checked whole against the allowlist, then word by word, so a name owned by others is allowed as that name
/// only, never as a word inside our own identifiers.
/// </remarks>
let spellingInLines path numberedLines =
    numberedLines
    |> List.collect (fun (number, line) ->
        Regex.Matches(line, "[A-Za-z_][A-Za-z0-9_]*")
        |> Seq.toList
        |> List.filter (fun token -> not (isAllowed path token.Value))
        |> List.collect (fun token ->
            Regex.Matches(token.Value, "[A-Z]+(?![a-z])|[A-Z]?[a-z]+")
            |> Seq.toList
            |> List.collect (fun part -> misspelt path number part.Value)))

/// <summary>
/// Spelling findings in a Markdown file.
/// </summary>
/// <param name="path">The file's path.</param>
/// <returns>The findings.</returns>
let spellingInMarkdown path =
    markdownProse (readText path)
    |> List.map (fun (number, line) -> number, protectedInProse.Replace(line, " "))
    |> spellingInLines path

/// <summary>
/// Spelling findings in a source file.
/// </summary>
/// <param name="path">The file's path.</param>
/// <returns>The findings.</returns>
let spellingInSource path =
    lines (readText path)
    |> Array.toList
    |> List.mapi (fun index line -> index + 1, urls.Replace(line, " "))
    |> spellingInLines path

/// <summary>
/// Whether the path is excluded from the spelling check.
/// </summary>
/// <param name="path">The file's path.</param>
/// <returns>True when the path is excluded.</returns>
let spellingExcluded path =
    [ "third_party"; "guard"; "assets" ] |> List.exists (fun folder -> underFolder folder path)
    || path = "LICENSE" || path = "NOTICE"

/// <summary>
/// Spelling findings across the repository's prose and source.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// The check follows the rules.
/// </remarks>
let britishSpelling () =
    repositoryFiles
    |> Array.filter (fun path -> not (spellingExcluded path))
    |> Array.toList
    |> List.collect (fun path ->
        match Path.GetExtension path with
        | ".md" -> spellingInMarkdown path
        | ".fs" | ".fsx" | ".fsi" | ".cs" | ".fsproj" | ".csproj" | ".props" -> spellingInSource path
        | _ -> [])

let definitionLine = Regex(@"^\s*(type|\||abstract|val|inherit|interface|exception|\[<|#)")
let fieldDeclaration = Regex(@"^\s*\{?\s*[A-Z][A-Za-z0-9_]*\s*:")
let annotationColon = Regex(@"(?<!:):(?![:?>=])")

/// <summary>
/// A file's annotations: colons in code that are not definitions, record fields or operators.
/// </summary>
/// <param name="text">The source text.</param>
/// <returns>The number of annotations.</returns>
let annotationCount text =
    lines text
    |> Array.map codeOnly
    |> Array.filter (fun code -> not (definitionLine.IsMatch code || fieldDeclaration.IsMatch code))
    |> Array.sumBy (fun code -> annotationColon.Matches(code).Count)

let annotationBaseline =
    dataLines "guard/annotations.baseline"
    |> Array.map (fun line -> Regex.Split(line, @"\s+") |> Array.toList)
    |> Array.map (fun fields -> fields[0], (int fields[1], String.concat " " fields[2..]))
    |> Map.ofArray

/// <summary>
/// Findings for files whose type annotations exceed their budget.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// A type annotation needs a reason and a place in the budget.
/// </remarks>
let annotations () =
    repositoryFiles
    |> Array.filter (withExtension [ ".fs"; ".fsx"; ".fsi" ])
    |> Array.toList
    |> List.collect (fun path ->
        let budget, reason = annotationBaseline.TryFind path |> Option.defaultValue (0, "")
        match annotationCount (readText path) with
        | 0 -> []
        | found when found > budget ->
            [ finding
                  "Type annotations"
                  path
                  $"{found} annotations, budget {budget} in guard/annotations.baseline: restructure so the type is inferred" ]
        | _ when reason = "" -> [ finding "Type annotations" path "the budget row in guard/annotations.baseline has no reason" ]
        | _ -> [])

let mutationAllowed = dataLines "src/mutation.allowed" |> Set.ofArray
let mutation = Regex(@"\bmutable\b|<-|\bNativePtr\b|\bUnsafe\.|\bNativeMemory\.")

/// <summary>
/// Findings for mutation outside the allowed files.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Mutation is allowed only in the files src/mutation.allowed lists.
/// </remarks>
let mutationOutsideAllowedFiles () =
    repositoryFiles
    |> Array.filter (fun path -> underFolder "src" path && withExtension [ ".fs"; ".cs" ] path && not (mutationAllowed.Contains path))
    |> Array.toList
    |> List.collect (fun path ->
        lines (codeOnly (readText path))
        |> Array.toList
        |> List.mapi (fun index line -> index + 1, line)
        |> List.filter (fun (_, line) -> mutation.IsMatch line)
        |> List.map (fun (number, _) -> finding "Mutation" $"{path}:{number}" "mutation outside src/mutation.allowed"))

let pureComponents = dataLines "guard/pure-components.txt"
let bannedInPureCode =
    [ @"\bDateTime(Offset)?\.(Now|UtcNow|Today)\b", "read time through a port"
      @"\bStopwatch\b", "measure time through a port"
      @"\bnew\s+Random\b|\bRandom\(|\bRandom\.Shared\b|\bGuid\.NewGuid\b", "draw randomness through a port, from a seed"
      @"\bTask\.Run\b|\bThread\b|\bThreadPool\b|\bParallel\.", "threads belong to the edge of the library, not to a pure component"
      @"\bFile\.|\bFileStream\b|\bDirectory\.|\bRandomAccess\b", "use the disk through a port"
      @"\bSocket\b|\bHttpClient\b|\bSystem\.Net\b", "no network in a pure component"
      @"\bEnvironment\.", "take configuration as a value"
      @"System\.Reflection\.Emit|\bDynamicMethod\b|\.Compile\(\)", "no runtime code generation"
      @"\bDllImport\b|\bLibraryImport\b", "no P/Invoke in a pure component"
      @"(?<!override\s.{0,40})\.GetHashCode\(\)", "stable hashes only" ]
    |> List.map (fun (pattern, reason) -> Regex(pattern), reason)

/// <summary>
/// Findings for banned APIs in pure components.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Pure components must be free of effects, code generation and P/Invoke.
/// </remarks>
let bannedApis () =
    repositoryFiles
    |> Array.filter (fun path -> pureComponents |> Array.exists (fun name -> underFolder $"src/{name}" path) && withExtension [ ".fs"; ".cs" ] path)
    |> Array.toList
    |> List.collect (fun path ->
        lines (codeOnly (readText path))
        |> Array.toList
        |> List.mapi (fun index line -> index + 1, line)
        |> List.collect (fun (number, line) ->
            bannedInPureCode
            |> List.filter (fun (pattern, _) -> pattern.IsMatch line)
            |> List.map (fun (_, reason) -> finding "Banned API in a pure component" $"{path}:{number}" reason)))

let printfFamily = @"\b(sprintf|failwithf|printf|printfn|eprintf|kprintf)\b"
let printfCall = Regex printfFamily
let formatSpecifier = Regex("\"[^\"\\n]*%(?<specifier>[AdxXfiO])")
let formattingAllowed = dataLines "guard/format.allowed" |> Array.map (fun line -> (Regex.Split(line, @"\s+")).[0]) |> Set.ofArray

/// <summary>
/// Findings for printf-family formatted strings in the files of src.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// A message is an interpolated string, never a printf-family format (the rules "Modern F#"). The check is general, not
/// specific to sound, so it is kept; the Fonia rule that an error is never shown by ToString is not taken over.
/// </remarks>
let formattedStrings () =
    repositoryFiles
    |> Array.filter (fun path -> underFolder "src" path && withExtension [ ".fs" ] path && not (formattingAllowed.Contains path))
    |> Array.toList
    |> List.collect (fun path ->
        lines (readText path)
        |> Array.toList
        |> List.mapi (fun index line -> index + 1, line)
        |> List.collect (fun (number, line) ->
            let call = printfCall.Match(codeOnly line)
            let specifier = formatSpecifier.Match line
            let specifierName = specifier.Groups["specifier"].Value
            match call.Success, specifier.Success with
            | true, true ->
                [ finding
                      "Formatted strings"
                      $"{path}:{number}"
                      ("'%" + specifierName + "' in a string passed to " + call.Value + ": build the message with an interpolated string (the rules \"Modern F#\")") ]
            | true, false ->
                [ finding
                      "Formatted strings"
                      $"{path}:{number}"
                      $"{call.Value}: build the message with an interpolated string (the rules \"Modern F#\")" ]
            | false, _ -> []))

let sourceFiles = repositoryFiles |> Array.filter (withExtension [ ".fs"; ".fsx"; ".fsi" ]) |> Array.toList

/// <summary>
/// The findings of a rule over every source file.
/// </summary>
/// <param name="check">The check's name.</param>
/// <param name="rule">The rule that finds problems in one file.</param>
/// <returns>The findings.</returns>
let problemsOf check rule =
    sourceFiles
    |> List.collect (fun path ->
        rule (readText path)
        |> List.map (fun problem -> finding check $"{path}:{problem.Line}" problem.Message))

let objectExceptions =
    [ "src/objects.allowed"; "tests/objects.allowed" ]
    |> List.collect (fun path -> dataLines path |> Array.toList)
    |> List.map (fun line -> (Regex.Split(line, @"\s+")).[0])

/// <summary>
/// Findings for object orientation in the files not listed as exceptions.
/// </summary>
/// <returns>The findings.</returns>
let objects () =
    sourceFiles
    |> List.filter (fun path -> not (List.contains path objectExceptions))
    |> List.collect (fun path ->
        objectProblems (readText path)
        |> List.map (fun problem -> finding "Object orientation" $"{path}:{problem.Line}" problem.Message))

/// <summary>
/// Findings for handlers that catch everything, in the files not listed in `guard/exceptions.allowed`.
/// </summary>
/// <returns>The findings.</returns>
let exceptions () =
    let allowed = dataLines "guard/exceptions.allowed" |> Array.toList |> List.map (fun line -> (Regex.Split(line, @"\s+")).[0])
    sourceFiles
    |> List.filter (fun path -> not (List.contains path allowed))
    |> List.collect (fun path ->
        exceptionProblems (readText path)
        |> List.map (fun problem -> finding "Exception handlers" $"{path}:{problem.Line}" problem.Message))

/// <summary>
/// Findings for recursive functions that return themselves from a task, in the files under `src/` not listed in `guard/recursive-tasks.allowed`.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// The scope widens to `tests/` and `tools/` when the sites there are fixed or listed.
/// </remarks>
let recursiveTasks () =
    let allowed = dataLines "guard/recursive-tasks.allowed" |> Array.toList |> List.map (fun line -> (Regex.Split(line, @"\s+")).[0])
    sourceFiles
    |> List.map (fun path -> path, readText path)
    |> recursiveTaskFindings [ "src/"; "tests/"; "tools/" ] allowed
    |> List.map (fun (path, problem) -> finding "Recursive tasks" $"{path}:{problem.Line}" problem.Message)

/// <summary>
/// Findings for comments in the repository's F# files.
/// </summary>
/// <returns>The findings.</returns>
let comments () = problemsOf "Comments" commentProblems

/// <summary>
/// Findings for missing or misplaced documentation in the repository's F# files.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// The check follows the rules. The sample songs under songs and docs/songs are what a user would type, and a user writes no documentation lines: they are left out.
/// </remarks>
let documentation () =
    problemsOf "Documentation" (documentationProblems true)
    |> List.filter (fun found -> [ "songs"; "docs/songs" ] |> List.forall (fun folder -> not (underFolder folder found.Location)))

let testAttribute = Regex(@"\[<\s*(Fact|Theory|Property)\b")
let skippedTest = Regex(@"\bSkip\s*=")

/// <summary>
/// Findings for tests that were removed or skipped.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Tests are never removed or skipped (the rules "Never").
/// </remarks>
let weakenedTests () =
    let testFiles =
        repositoryFiles |> Array.filter (fun path -> underFolder "tests" path && withExtension [ ".fs"; ".cs" ] path) |> Array.toList
    let committedTexts = atHeadAll testFiles
    testFiles
    |> List.collect (fun path ->
        let current = readText path
        let committed = Map.find path committedTexts |> Option.map (fun text -> testAttribute.Matches(text).Count) |> Option.defaultValue 0
        let now = testAttribute.Matches(current).Count
        let skips = skippedTest.Matches(codeOnly current).Count
        [ match now < committed with
          | true -> finding "Tests" path $"{committed - now} tests removed; record a divergence instead of removing a test"
          | false -> ()
          match skips with
          | 0 -> ()
          | count -> finding "Tests" path $"{count} skipped tests" ])
    |> fun found ->
        let removedFiles =
            snd (git "ls-tree -r --name-only HEAD tests")
            |> lines
            |> Array.filter (fun path -> withExtension [ ".fs"; ".cs" ] path && not (File.Exists(fullPath path)))
            |> Array.toList
            |> List.map (fun path -> finding "Tests" path "test file deleted")
        found @ removedFiles

let versionedReference = Regex(@"<PackageReference[^>]*\bVersion\s*=")

/// <summary>
/// Findings for package versions set outside Directory.Packages.props.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Package versions live only in Directory.Packages.props.
/// </remarks>
let packageVersions () =
    repositoryFiles
    |> Array.filter (withExtension [ ".fsproj"; ".csproj" ])
    |> Array.toList
    |> List.filter (fun path -> versionedReference.IsMatch(readText path))
    |> List.map (fun path -> finding "Package versions" path "a version belongs in Directory.Packages.props")

let private xmlComments = Regex(@"<!--.*?-->", RegexOptions.Singleline)
let private tailcallsElement = Regex(@"<Tailcalls\b[^>]*>\s*(?<value>[^<]*?)\s*</Tailcalls>", RegexOptions.IgnoreCase)
let private tailcallsFlag = Regex(@"--tailcalls\+|-p:Tailcalls=true|/p:Tailcalls=true|Tailcalls=true", RegexOptions.IgnoreCase)
let private forFSharpProjects =
    Regex(@"<PropertyGroup[^>]*Condition=""[^""]*\.fsproj[^""]*""[^>]*>(?<body>.*?)</PropertyGroup>", RegexOptions.Singleline)

/// <summary>
/// Whether the value of a Tailcalls element switches tail calls off.
/// </summary>
/// <param name="value">The text of the element.</param>
/// <returns>True when the value is false, in any case and with any spaces around it.</returns>
let private tailcallsOff value = Regex.Match(value, @"^\s*false\s*$", RegexOptions.IgnoreCase).Success

/// <summary>
/// The values of every Tailcalls element in the text of a project file, comments excluded.
/// </summary>
/// <param name="text">The text of the file.</param>
/// <returns>The values.</returns>
let private tailcallsValues text =
    tailcallsElement.Matches(xmlComments.Replace(text, ""))
    |> Seq.map (fun found -> found.Groups["value"].Value)
    |> Seq.toList

/// <summary>
/// Findings for the setting that keeps the compiler from emitting the tail-call prefix.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Directory.Build.props must switch Tailcalls off for every F# project, and no other project file may switch it back
/// on, nor hide the root file with a Directory.Build.props or .targets of its own. The runtime's helper for a tail call
/// with many arguments once made a call silently do nothing under load in the sibling project Fonia, so the setting is kept here.
/// </remarks>
let tailCalls () =
    let propsPath = "Directory.Build.props"
    let propsText = if File.Exists(fullPath propsPath) then xmlComments.Replace(readText propsPath, "") else ""

    let switchedOff =
        forFSharpProjects.Matches propsText
        |> Seq.exists (fun group -> tailcallsValues group.Groups["body"].Value |> List.exists tailcallsOff)

    let missing =
        match switchedOff with
        | true -> []
        | false -> [ finding "Tail calls" propsPath "Directory.Build.props must set <Tailcalls>false</Tailcalls> for the F# projects" ]

    let projectFiles =
        repositoryFiles |> Array.filter (withExtension [ ".fsproj"; ".csproj"; ".props"; ".targets" ]) |> Array.toList

    let switchedOn =
        projectFiles
        |> List.collect (fun path ->
            let text = xmlComments.Replace(readText path, "")

            [ if tailcallsValues text |> List.exists (tailcallsOff >> not) then
                  finding "Tail calls" path "a Tailcalls value other than false"
              if tailcallsFlag.IsMatch text then
                  finding "Tail calls" path "tail calls switched on by a flag" ])

    let hiding =
        projectFiles
        |> List.filter (fun path ->
            let name = Path.GetFileName path
            (name = "Directory.Build.props" || name = "Directory.Build.targets") && path <> propsPath)
        |> List.map (fun path -> finding "Tail calls" path "a nested Directory.Build file could hide the root setting")

    missing @ switchedOn @ hiding

let nativeFileName = Regex(@"\.(so(\.\d+)*|dll|dylib)$|(^|/)runtimes/[^/]+/native/", RegexOptions.IgnoreCase)
let nativeProjectItem = Regex("""(?:Include|Update|PackagePath|Link)\s*=\s*"[^"]*(?:\.(?:so(?:\.\d+)*|dll|dylib)\b|runtimes[/\\][^/\\"]*[/\\]native)""", RegexOptions.IgnoreCase)

/// <summary>
/// Findings for native libraries in the repository and in the items of project files.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// The library is managed code: no file with the extension .so, .dylib or .dll and no runtimes/*/native folder is in the
/// tree, and no item of a project file packs or links one (the rules "Never").
/// </remarks>
let nativeLibraries () =
    let files =
        repositoryFiles
        |> Array.filter nativeFileName.IsMatch
        |> Array.toList
        |> List.map (fun path -> finding "Native libraries" path "a native library in the tree: no native library, no runtimes/*/native folder")

    let items =
        repositoryFiles
        |> Array.filter (withExtension [ ".fsproj"; ".csproj"; ".props"; ".targets"; ".nuspec" ])
        |> Array.toList
        |> List.collect (fun path ->
            lines (xmlComments.Replace(readText path, ""))
            |> Array.toList
            |> List.mapi (fun index line -> index + 1, line)
            |> List.filter (fun (_, line) -> nativeProjectItem.IsMatch line)
            |> List.map (fun (number, _) -> finding "Native libraries" $"{path}:{number}" "a project item that packs or links a native library"))

    files @ items

let copyleftPatterns =
    [ @"github\.com/(?:tidalcycles|uzu/strudel)\b"
      @"githubusercontent\.com/(?:tidalcycles|uzu)/"
      @"codeberg\.org/(?:uzu|tidalcycles)\b"
      @"strudel\.cc/\S*\.(?:mjs|js|hs)\b" ]
    |> List.map (fun pattern -> Regex(pattern, RegexOptions.IgnoreCase))

let copyleftAllowed = dataLines "guard/copyleft.allowed" |> Array.map (fun line -> (Regex.Split(line, @"\s+")).[0]) |> Set.ofArray

/// <summary>
/// Findings for links to the source repositories of TidalCycles and Strudel.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Both projects are copyleft, so nothing is pasted from them. No file outside docs/research and guard/copyleft.allowed holds
/// a URL to their repositories or to a source file on the Strudel site; documentation pages and papers may be cited in
/// docs/research.
/// </remarks>
let copyleftSources () =
    repositoryFiles
    |> Array.filter (fun path -> not (underFolder "docs/research" path) && not (copyleftAllowed.Contains path))
    |> Array.toList
    |> List.collect (fun path ->
        let bytes = File.ReadAllBytes(fullPath path)

        match Array.contains 0uy bytes with
        | true -> []
        | false ->
            lines (Encoding.UTF8.GetString bytes)
            |> Array.toList
            |> List.mapi (fun index line -> index + 1, line)
            |> List.collect (fun (number, line) ->
                copyleftPatterns
                |> List.filter (fun pattern -> pattern.IsMatch line)
                |> List.map (fun pattern ->
                    finding "Copyleft sources" $"{path}:{number}" $"a link into the source of TidalCycles or Strudel ({pattern.Match(line).Value}): nothing is pasted from them; cite documentation in docs/research or list the file in guard/copyleft.allowed")))
let solutionPath = "Fandango.slnx"

/// <summary>
/// The projects the solution lists.
/// </summary>
/// <returns>The paths of the projects, with forward slashes; none when the solution is empty or missing.</returns>
let solutionProjects () =
    match File.Exists(fullPath solutionPath) with
    | false -> []
    | true ->
        XDocument.Load(fullPath solutionPath).Descendants "Project"
        |> Seq.choose (fun project -> project.Attribute "Path" |> Option.ofObj)
        |> Seq.map (fun path -> path.Value.Replace('\\', '/'))
        |> Seq.toList

/// <summary>
/// Findings for project files the solution does not list.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// A project the solution does not list is never built and, when it holds tests, never run, and no run of zero tests
/// can say so: the build and the tests go by the solution alone (the rules "A test filter that runs zero tests is a failure").
/// </remarks>
let unlistedProjects () =
    let listed = solutionProjects () |> Set.ofList
    repositoryFiles
    |> Array.filter (withExtension [ ".fsproj"; ".csproj" ])
    |> Array.filter (fun path -> not (listed.Contains path))
    |> Array.toList
    |> List.map (fun path -> finding "Solution" path $"the project is not listed in {solutionPath}: it is never built and its tests never run")

let checks =
    [ "Accepted documents", acceptedDocuments
      "Append-only files", appendOnly
      "British spelling", britishSpelling
      "Type annotations", annotations
      "Mutation", mutationOutsideAllowedFiles
      "Banned APIs in pure components", bannedApis
      "Formatted strings", formattedStrings
      "Comments", comments
      "Object orientation", objects
      "Exception handlers", exceptions
      "Recursive tasks", recursiveTasks
      "Documentation", documentation
      "Tests", weakenedTests
      "Package versions", packageVersions
      "Tail calls", tailCalls
      "Native libraries", nativeLibraries
      "Copyleft sources", copyleftSources
      "Solution", unlistedProjects ]

/// <summary>
/// Runs every check and reports the findings.
/// </summary>
/// <returns>Zero when the guard passed, otherwise one.</returns>
let guard () =
    let results = checks |> List.map (fun (name, check) -> name, check ())
    results
    |> List.iter (fun (name, found) ->
        match found with
        | [] -> printfn $"  ok    {name}"
        | _ ->
            printfn $"  FAIL  {name} ({found.Length})"
            found |> List.iter (fun item -> printfn $"          {item.Location}: {item.Problem}"))
    match results |> List.sumBy (fun (_, found) -> found.Length) with
    | 0 ->
        printfn "Guard passed."
        0
    | total ->
        printfn $"Guard refused: {total} findings. Fix them; never bypass the guard."
        1

/// <summary>
/// Runs a program in the repository, showing its standard output as it comes and keeping it.
/// </summary>
/// <param name="program">The program to run.</param>
/// <param name="arguments">The program's arguments.</param>
/// <returns>The exit code and the lines of standard output.</returns>
let runAndKeep program arguments =
    let info = ProcessStartInfo(FileName = program, Arguments = arguments, WorkingDirectory = root, RedirectStandardOutput = true, UseShellExecute = false)
    use started = Process.Start info
    let output =
        Seq.initInfinite (fun _ -> started.StandardOutput.ReadLine())
        |> Seq.takeWhile (fun line -> not (isNull line))
        |> Seq.map (fun line ->
            printfn $"{line}"
            line)
        |> Seq.toList
    started.WaitForExit()
    started.ExitCode, output

/// <summary>
/// Builds the solution in Release; while the solution lists no project it says so and builds nothing.
/// </summary>
/// <returns>The build's exit code, or zero when there was nothing to build.</returns>
let build () =
    match solutionProjects () with
    | [] ->
        printfn $"{solutionPath} lists no project yet: nothing to build, nothing was built."
        0
    | _ -> run "dotnet" $"build {solutionPath} -c Release -nologo"

let noTestRan = Regex(@"No test is available|Zero tests ran|No tests? (?:were )?found", RegexOptions.IgnoreCase)

/// <summary>
/// Runs the tests without rebuilding. While the solution lists no project it says so and runs no test. Once it lists
/// projects, a solution with no project under tests, or a run that reports that a project ran no test, is refused.
/// </summary>
/// <returns>The test run's exit code, or zero when there was no project at all.</returns>
let test () =
    match solutionProjects () with
    | [] ->
        printfn $"{solutionPath} lists no project yet: no test exists and no test ran. This is not a pass of any test."
        0
    | projects when not (projects |> List.exists (underFolder "tests")) ->
        printfn $"{solutionPath} lists projects but none under tests/: no test ran, which is refused."
        1
    | _ ->
        match runAndKeep "dotnet" $"test {solutionPath} -c Release --no-build -nologo" with
        | 0, output when output |> List.exists noTestRan.IsMatch ->
            printfn "A project ran no test: refused. A test run that runs zero tests is not a pass."
            1
        | code, _ -> code

let hookScript =
    [ "#!/bin/sh"
      "# Fandango guard, installed by `dotnet fsi build.fsx install-hook`. Never bypass it with --no-verify."
      "# The guard judges the index being committed, materialised in a temporary tree, not the working copy."
      "gitdir=$(git rev-parse --absolute-git-dir) || exit 1"
      "common=$(cd \"$(git rev-parse --git-common-dir)\" && pwd) || exit 1"
      "index=${GIT_INDEX_FILE:-$gitdir/index}"
      "case $index in /*) ;; *) index=$PWD/$index ;; esac"
      "parent=${FANDANGO_GUARD_TREES:-$(dirname \"$(dirname \"$common\")\")/Fandango-lanes/guard-trees}"
      "mkdir -p \"$parent\" || exit 1"
      "tree=$(mktemp -d \"$parent/tree.XXXXXX\") || exit 1"
      "trap 'rm -rf \"$tree\"' EXIT HUP INT TERM"
      "GIT_INDEX_FILE=$index git checkout-index --all --prefix=\"$tree/\" || exit 1"
      "cd \"$tree\" || exit 1"
      "GIT_DIR=$gitdir GIT_WORK_TREE=$tree GIT_INDEX_FILE=$index dotnet fsi build.fsx guard"
      "" ]
    |> String.concat "\n"

/// <summary>
/// Installs the guard as the pre-commit hook, in the hooks folder every worktree of the repository shares.
/// </summary>
/// <returns>Zero when the hook was installed.</returns>
let installHook () =
    let hook =
        match git "rev-parse --path-format=absolute --git-path hooks/pre-commit" with
        | 0, path -> path.Trim()
        | _ -> fullPath ".git/hooks/pre-commit"
    File.WriteAllText(hook, hookScript)
    match OperatingSystem.IsWindows() with
    | true -> ()
    | false ->
        File.SetUnixFileMode(
            hook,
            UnixFileMode.UserRead ||| UnixFileMode.UserWrite ||| UnixFileMode.UserExecute
            ||| UnixFileMode.GroupRead ||| UnixFileMode.GroupExecute ||| UnixFileMode.OtherRead ||| UnixFileMode.OtherExecute)
    printfn $"Installed {hook}"
    0

/// <summary>
/// Runs the steps in order, stopping at the first that fails.
/// </summary>
/// <param name="steps">The steps to run.</param>
/// <returns>The first non-zero exit code, or zero.</returns>
let inSequence steps = steps |> List.fold (fun code step -> match code with 0 -> step () | failed -> failed) 0

let exitCode =
    match fsi.CommandLineArgs |> Array.tryItem 1 |> Option.defaultValue "all" with
    | "guard" -> guard ()
    | "build" -> build ()
    | "test" -> test ()
    | "all" -> inSequence [ guard; build; test ]
    | "install-hook" -> installHook ()
    | other ->
        eprintfn $"Unknown target '{other}'. Targets: guard, build, test, all, install-hook."
        2

exit exitCode
