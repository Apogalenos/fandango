namespace Fandango.Scene

open System
open System.Text.RegularExpressions

/// <summary>
/// One piece of a script, as far as completion needs to tell them apart.
/// </summary>
[<RequireQualifiedAccess>]
type Piece =
    | Named of string
    | Counted of string
    | Text of text: string * closed: bool
    | Remark
    | Pipe
    | Equals
    | Opened of string
    | Closed
    | Apart
    | Break of lines: int * indent: int
    | Other

/// <summary>
/// A piece and where it stands in the script.
/// </summary>
type Placed =
    {
        /// The piece.
        Piece: Piece
        /// Its first character, from nought.
        Opens: int
        /// The character after its last.
        Shuts: int
    }

/// <summary>
/// The kind of thing an expression gives. A text that is neither notes nor hits has no writing.
/// </summary>
[<RequireQualifiedAccess>]
type Kind =
    | Text of Writing option
    | Figure
    | Part
    | Section
    | Sound
    | Song
    | Note
    | Filed
    | Many of Kind
    | Nothing
    | Unsaid

/// <summary>
/// What an expression of a script gives, with its length in bars where it has one.
/// </summary>
[<RequireQualifiedAccess>]
type Holds =
    | Text of writing: Writing option * bars: int
    | Figure of bars: int
    | Part of bars: int
    | Section of bars: int
    | Sound
    | Song
    | Note
    | Filed
    | Many of Holds list
    | Unsaid

/// <summary>
/// One statement of a script: a name bound to something, or an expression by itself.
/// </summary>
type Statement =
    {
        /// The name it binds, or nothing when it is an expression by itself.
        Name: string option
        /// Its text.
        Text: string
        /// Where it begins in the script.
        Start: int
        /// The pieces after the equals sign, or all of them when there is no name.
        Body: Placed list
        /// Whether its equals sign is written, or none is needed.
        Bound: bool
        /// The names bound before it that it uses.
        Needs: string list
        /// The names bound before it, with what each gives.
        Before: Map<string, Holds>
        /// What it gives.
        Holds: Holds
    }

module Script =

    let private words =
        [ "(?<remark>//[^\\r\\n]*)"
          "(?<text>\"(\\\\.|[^\"\\\\\\r\\n])*(?<shut>\")?)"
          "(?<break>(\\r?\\n[ \\t]*)+)"
          "(?<pipe>\\|>)"
          "(?<name>[A-Za-z_][\\w']*(\\.[A-Za-z_][\\w']*)*\\.?)"
          "(?<count>\\d+(\\.\\d*)?(<[^>\\r\\n]*>?)?)"
          "(?<open>[\\[({])"
          "(?<close>[\\])}])"
          "(?<apart>;)"
          "(?<equals>=)"
          "(?<other>\\S)" ]
        |> String.concat "|"
        |> Regex

    /// <summary>
    /// The pieces of a script, in order. Blank space is left out, and the breaks between two lines are one piece.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <returns>The pieces.</returns>
    /// <example><code>"let bass = 1" |> Script.pieces</code></example>
    let pieces text =
        [ for found in words.Matches(string text) do
              let has group = found.Groups[string group].Success

              let piece =
                  match found.Value with
                  | _ when has "remark" -> Piece.Remark
                  | value when has "text" && has "shut" -> Piece.Text(value.Substring(1, value.Length - 2), true)
                  | value when has "text" -> Piece.Text(value.Substring 1, false)
                  | value when has "break" ->
                      Piece.Break(value |> Seq.filter ((=) '\n') |> Seq.length, value.Length - 1 - value.LastIndexOf '\n')
                  | _ when has "pipe" -> Piece.Pipe
                  | value when has "name" -> Piece.Named value
                  | value when has "count" -> Piece.Counted value
                  | value when has "open" -> Piece.Opened value
                  | _ when has "close" -> Piece.Closed
                  | _ when has "apart" -> Piece.Apart
                  | _ when has "equals" -> Piece.Equals
                  | _ -> Piece.Other

              { Piece = piece
                Opens = found.Index
                Shuts = found.Index + found.Length } ]

    /// <summary>
    /// The name a piece is.
    /// </summary>
    /// <param name="placed">The piece.</param>
    /// <returns>The name, or nothing for any other piece.</returns>
    /// <example><code>Script.pieces "bass" |> List.choose Script.named</code></example>
    let named placed =
        match placed.Piece with
        | Piece.Named name -> Some name
        | Piece.Counted _
        | Piece.Text _
        | Piece.Remark
        | Piece.Pipe
        | Piece.Equals
        | Piece.Opened _
        | Piece.Closed
        | Piece.Apart
        | Piece.Break _
        | Piece.Other -> None

    /// <summary>
    /// The number a piece is, as it is written.
    /// </summary>
    /// <param name="placed">The piece.</param>
    /// <returns>The number with its unit, or nothing for any other piece.</returns>
    /// <example><code>Script.pieces "8&lt;bar&gt;" |> List.choose Script.digits</code></example>
    let digits placed =
        match placed.Piece with
        | Piece.Counted digits -> Some digits
        | Piece.Named _
        | Piece.Text _
        | Piece.Remark
        | Piece.Pipe
        | Piece.Equals
        | Piece.Opened _
        | Piece.Closed
        | Piece.Apart
        | Piece.Break _
        | Piece.Other -> None

    /// <summary>
    /// The text between quotes a piece is.
    /// </summary>
    /// <param name="placed">The piece.</param>
    /// <returns>The text, and whether its closing quote is written. Nothing for any other piece.</returns>
    /// <example><code>Script.pieces "\"a1\"" |> List.choose Script.quoted</code></example>
    let quoted placed =
        match placed.Piece with
        | Piece.Text(text, closed) -> Some(text, closed)
        | Piece.Named _
        | Piece.Counted _
        | Piece.Remark
        | Piece.Pipe
        | Piece.Equals
        | Piece.Opened _
        | Piece.Closed
        | Piece.Apart
        | Piece.Break _
        | Piece.Other -> None

    /// <summary>
    /// How far the line after a break is set in.
    /// </summary>
    /// <param name="placed">The piece.</param>
    /// <returns>The blanks it begins with, or nothing when the piece is no break.</returns>
    /// <example><code>Script.pieces "a\n  b" |> List.choose Script.indented</code></example>
    let indented placed =
        match placed.Piece with
        | Piece.Break(_, indent) -> Some indent
        | Piece.Named _
        | Piece.Counted _
        | Piece.Text _
        | Piece.Remark
        | Piece.Pipe
        | Piece.Equals
        | Piece.Opened _
        | Piece.Closed
        | Piece.Apart
        | Piece.Other -> None

    /// <summary>
    /// Whether a piece is only the space between lines, or a remark.
    /// </summary>
    /// <param name="placed">The piece.</param>
    /// <returns>Whether it is.</returns>
    let private spacing placed =
        placed.Piece = Piece.Remark || Option.isSome (indented placed)

    /// <summary>
    /// The pieces without the breaks between lines and without remarks.
    /// </summary>
    /// <param name="placed">The pieces.</param>
    /// <returns>The pieces that say something.</returns>
    /// <example><code>Script.pieces "a\nb" |> Script.bare</code></example>
    let bare placed =
        placed |> List.filter (fun piece -> not (spacing piece))

    /// <summary>
    /// How deep in brackets each piece stands, counted before it.
    /// </summary>
    /// <param name="placed">The pieces.</param>
    /// <returns>Each piece with its depth.</returns>
    let private depths placed =
        placed
        |> List.mapFold
            (fun depth piece ->
                match piece.Piece with
                | Piece.Opened _ -> (depth, piece), depth + 1
                | Piece.Closed -> (depth - 1, piece), depth - 1
                | Piece.Named _
                | Piece.Counted _
                | Piece.Text _
                | Piece.Remark
                | Piece.Pipe
                | Piece.Equals
                | Piece.Apart
                | Piece.Break _
                | Piece.Other -> (depth, piece), depth)
            0
        |> fst

    /// <summary>
    /// The groups of pieces between the edges that stand outside every bracket.
    /// </summary>
    /// <param name="edge">Tells an edge.</param>
    /// <param name="placed">The pieces.</param>
    /// <returns>The groups, at least one, which may be empty.</returns>
    let private between edge placed =
        List.foldBack
            (fun (depth, piece) groups ->
                match depth = 0 && edge piece, groups with
                | true, _ -> [] :: groups
                | false, group :: rest -> (piece :: group) :: rest
                | false, [] -> [ [ piece ] ])
            (depths placed)
            [ [] ]

    /// <summary>
    /// The steps of an expression: what it begins with, then what follows each pipe.
    /// </summary>
    /// <param name="placed">The pieces of the expression.</param>
    /// <returns>The steps, without the breaks between lines at their own level.</returns>
    /// <example><code>Script.pieces "a |> b" |> Script.steps</code></example>
    let steps placed =
        placed |> between (fun placed -> placed.Piece = Piece.Pipe)

    /// <summary>
    /// The elements of a list.
    /// </summary>
    /// <param name="placed">The pieces between its brackets.</param>
    /// <returns>The elements. None that is empty.</returns>
    /// <example><code>Script.pieces "a; b" |> Script.elements</code></example>
    let elements placed =
        placed
        |> between (fun placed -> placed.Piece = Piece.Apart || Option.isSome (indented placed))
        |> List.filter (bare >> List.isEmpty >> not)

    /// <summary>
    /// What a bracket holds, when a group of pieces is one closed bracket and nothing else.
    /// </summary>
    /// <param name="bracket">The bracket that opens it.</param>
    /// <param name="placed">The pieces.</param>
    /// <returns>The pieces inside.</returns>
    /// <example><code>Script.pieces "[ a ]" |> Script.inside "["</code></example>
    let inside bracket placed =
        let held = placed |> List.skipWhile spacing |> List.rev |> List.skipWhile spacing |> List.rev

        match held |> List.tryHead |> Option.map _.Piece, held |> depths |> List.filter (fun (depth, _) -> depth = 0) with
        | first, [ _; (_, last) ] when first = Some(Piece.Opened bracket) && last.Piece = Piece.Closed ->
            Some held[1 .. List.length held - 2]
        | _ -> None

    /// <summary>
    /// The brackets that are open at the end of some pieces.
    /// </summary>
    /// <param name="placed">The pieces.</param>
    /// <returns>The brackets, the innermost first.</returns>
    /// <example><code>Script.pieces "[ (" |> Script.unclosed</code></example>
    let unclosed placed =
        placed
        |> List.fold
            (fun opened piece ->
                match piece.Piece with
                | Piece.Opened _ -> piece :: opened
                | Piece.Closed -> opened |> List.skip (min 1 (List.length opened))
                | Piece.Named _
                | Piece.Counted _
                | Piece.Text _
                | Piece.Remark
                | Piece.Pipe
                | Piece.Equals
                | Piece.Apart
                | Piece.Break _
                | Piece.Other -> opened)
            []

    /// <summary>
    /// The verb a step begins with, and what is given to it.
    /// </summary>
    /// <param name="step">The pieces of the step.</param>
    /// <returns>The verb and the rest of the step, or nothing when it does not begin with a name.</returns>
    /// <example><code>Script.pieces "Part.swing 56&lt;pct&gt;" |> Script.called</code></example>
    let called step =
        match bare step with
        | [] -> None
        | first :: given -> named first |> Option.map (fun verb -> verb, given)

    /// <summary>
    /// How many bars a text of music writes.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>The bars, at least one.</returns>
    /// <example><code>"a1 | c2" |> Script.bars</code></example>
    let bars text =
        1 + (text |> Seq.filter ((=) '|') |> Seq.length)

    let private notes = Regex "(^|[\\s|])[a-g][sb]?\\d"

    let private hits = Regex "^[x.\\s|]*x[x.\\s|]*$"

    let private pitch = Regex "^[A-G][sb]?\\d$"

    /// <summary>
    /// Which writing a text is in.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>Notes or hits, or nothing when it is only words.</returns>
    /// <example><code>"x . x ." |> Script.writing</code></example>
    let writing text =
        match notes.IsMatch(string text), hits.IsMatch(string text) with
        | true, _ -> Some NoteText
        | false, true -> Some HitText
        | false, false -> None

    /// <summary>
    /// The bars something lasts.
    /// </summary>
    /// <param name="holds">What it is.</param>
    /// <returns>The bars. One, when it has no length of its own.</returns>
    /// <example><code>Holds.Figure 4 |> Script.long</code></example>
    let rec long holds =
        match holds with
        | Holds.Text(_, bars)
        | Holds.Figure bars
        | Holds.Part bars
        | Holds.Section bars -> bars
        | Holds.Many held -> held |> List.sumBy long |> max 1
        | Holds.Sound
        | Holds.Song
        | Holds.Note
        | Holds.Filed
        | Holds.Unsaid -> 1

    /// <summary>
    /// The kind of something, without its length.
    /// </summary>
    /// <param name="holds">What it is.</param>
    /// <returns>The kind. A list is as its first element is.</returns>
    /// <example><code>Holds.Many [ Holds.Part 1 ] |> Script.kind</code></example>
    let rec kind holds =
        match holds with
        | Holds.Text(writing, _) -> Kind.Text writing
        | Holds.Figure _ -> Kind.Figure
        | Holds.Part _ -> Kind.Part
        | Holds.Section _ -> Kind.Section
        | Holds.Sound -> Kind.Sound
        | Holds.Song -> Kind.Song
        | Holds.Note -> Kind.Note
        | Holds.Filed -> Kind.Filed
        | Holds.Many(first :: _) -> Kind.Many(kind first)
        | Holds.Many [] -> Kind.Nothing
        | Holds.Unsaid -> Kind.Unsaid

    /// <summary>
    /// The whole number an argument begins with.
    /// </summary>
    /// <param name="placed">The arguments.</param>
    /// <returns>The first number among them, or one. One too, for a number longer than any song.</returns>
    let private counted placed =
        placed
        |> List.tryPick digits
        |> Option.map (Seq.takeWhile Char.IsDigit >> Seq.toArray >> String)
        |> Option.filter (fun number -> String.length number <= 6)
        |> Option.map int
        |> Option.defaultValue 1

    /// <summary>
    /// What a verb gives.
    /// </summary>
    /// <param name="verb">The verb.</param>
    /// <param name="given">Its own arguments.</param>
    /// <param name="held">What is piped into it.</param>
    /// <returns>What comes out.</returns>
    let private applied verb given held =
        let verb = string verb

        match verb, held with
        | "Notes.read", _ -> Holds.Figure(long held)
        | "Notes.inOrder", _ -> Holds.Figure(long held)
        | "Notes.on", _
        | "Hits.on", _
        | "Bars.inOrder", _ -> Holds.Part(long held)
        | "Chord.on", _ -> Holds.Part 1
        | "String.concat", Holds.Many(Holds.Text(writing, _) :: _) -> Holds.Text(writing, long held)
        | "Bars.together", _ -> Holds.Section(counted given)
        | "Song.inOrder", _ -> Holds.Song
        | "Song.toWav", _ -> Holds.Filed
        | _ when verb.StartsWith "Part." -> Holds.Part(long held)
        | _ when verb.StartsWith "Synth." || verb.StartsWith "Filter." -> Holds.Sound
        | _ -> Holds.Unsaid

    /// <summary>
    /// What an expression gives.
    /// </summary>
    /// <param name="known">What the names before it give.</param>
    /// <param name="placed">Its pieces.</param>
    /// <returns>What it gives. Unsaid, where that cannot be told.</returns>
    /// <example><code>Script.pieces "\"a1\" |> Notes.read" |> Script.value Map.empty</code></example>
    let rec value known placed = placed |> steps |> chained known

    /// <summary>
    /// What steps give, each piped into the next.
    /// </summary>
    /// <param name="known">What the names before them give.</param>
    /// <param name="steps">The steps.</param>
    /// <returns>What the last of them gives.</returns>
    /// <example><code>Script.pieces "\"a1\" |> Notes.read" |> Script.steps |> Script.chained Map.empty</code></example>
    and chained known steps =
        match steps with
        | [] -> Holds.Unsaid
        | first :: rest ->
            rest
            |> List.fold
                (fun held step ->
                    match called step with
                    | Some(verb, given) -> applied verb given held
                    | None -> Holds.Unsaid)
                (origin known first)

    /// <summary>
    /// What the first step of an expression gives.
    /// </summary>
    /// <param name="known">What the names before it give.</param>
    /// <param name="placed">Its pieces.</param>
    /// <returns>What it gives.</returns>
    and private origin known placed =
        match inside "[" placed, inside "(" placed, called placed with
        | Some held, _, _ -> elements held |> List.map (value known) |> Holds.Many
        | None, Some held, _ -> value known held
        | None, None, Some(name, []) ->
            match Map.tryFind name known, pitch.IsMatch name with
            | Some held, _ -> held
            | None, true -> Holds.Note
            | None, false -> Holds.Unsaid
        | None, None, Some(verb, given) ->
            given
            |> List.tryPick quoted
            |> Option.map (fun (text, _) -> Holds.Text(writing text, bars text * counted given))
            |> Option.defaultWith (fun () -> applied verb given Holds.Unsaid)
        | None, None, None ->
            match placed |> bare |> List.map quoted with
            | [ Some(text, _) ] -> Holds.Text(writing text, bars text)
            | _ -> Holds.Unsaid

    /// <summary>
    /// The pieces of each statement: one begins at every line that starts at the margin and does not go on with a pipe.
    /// </summary>
    /// <param name="placed">The pieces of the script.</param>
    /// <returns>The groups.</returns>
    let private parted placed =
        let begins =
            List.pairwise placed
            |> List.choose (fun (before, after) ->
                match indented before = Some 0, List.contains after.Piece [ Piece.Pipe; Piece.Closed ] with
                | true, false -> Some after.Opens
                | true, true
                | false, _ -> None)
            |> Set.ofList

        List.foldBack
            (fun piece groups ->
                match groups with
                | group :: rest when Set.contains piece.Opens begins -> [] :: (piece :: group) :: rest
                | group :: rest -> (piece :: group) :: rest
                | [] -> [ [ piece ] ])
            placed
            [ [] ]
        |> List.filter (bare >> List.isEmpty >> not)

    /// <summary>
    /// What names give, once a statement is read.
    /// </summary>
    /// <param name="known">What the names before it give.</param>
    /// <param name="statement">The statement.</param>
    /// <returns>What the names give now.</returns>
    /// <example><code>Script.read "let a = \"a1\"" |> List.fold Script.binding Map.empty</code></example>
    let binding known statement =
        match statement.Name with
        | Some name -> Map.add name statement.Holds known
        | None -> known

    /// <summary>
    /// The statements of a script, in order, each knowing what came before it.
    /// </summary>
    /// <param name="text">The script. It may be unfinished anywhere.</param>
    /// <returns>The statements.</returns>
    /// <example><code>"let bass = Synth.saw Port.pitch" |> Script.read</code></example>
    let read text =
        let text = string text

        pieces text
        |> parted
        |> List.mapFold
            (fun known placed ->
                let said = bare placed

                let name, body, bound =
                    match said |> List.map named with
                    | Some "let" :: Some name :: _ ->
                        match placed |> List.tryFindIndex (fun piece -> piece.Piece = Piece.Equals) with
                        | Some index -> Some name, List.skip (index + 1) placed, true
                        | None -> Some name, [], false
                    | Some "let" :: _ -> None, [], false
                    | _ -> None, placed, true

                let needs =
                    said
                    |> List.choose named
                    |> List.filter (fun name -> Map.containsKey name known)
                    |> List.distinct

                let start = said |> List.head |> _.Opens

                let statement =
                    { Name = name
                      Text = text.Substring(start, (List.last said).Shuts - start)
                      Start = start
                      Body = body
                      Bound = bound
                      Needs = needs
                      Before = known
                      Holds = value known body }

                statement, binding known statement)
            Map.empty
        |> fst
