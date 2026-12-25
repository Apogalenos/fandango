namespace Fandango.Scene

open System

/// <summary>
/// One thing that may be written next.
/// </summary>
type Guess =
    {
        /// What the list shows.
        Label: string
        /// What is written.
        Adds: string
        /// How many characters before the caret the writing replaces.
        Drops: int
        /// How many characters after the caret it replaces too.
        Past: int
    }

/// <summary>
/// What guesses are made from: habits, and whole statements to take over.
/// </summary>
type Learnt =
    {
        /// What usually follows what.
        Habits: Habits
        /// The statements of the example songs.
        Stock: Statement list
        /// The example songs, the shortest first.
        Songs: string list
    }

/// <summary>
/// Where the caret stands in a script.
/// </summary>
type private Stand =
    {
        /// The script up to the caret.
        Head: string
        /// The script from the caret.
        Rest: string
        /// What the habits are, those of this script among them.
        Ways: Habits
        /// The statements before the caret's own.
        Behind: Statement list
        /// Every name the script binds, but the one being written.
        Taken: Set<string>
        /// The names used anywhere in the script.
        Used: Set<string>
        /// What the names bound before the caret give.
        Known: Map<string, Holds>
    }

/// <summary>
/// Where the caret stands in an expression.
/// </summary>
type private Spot =
    {
        /// The statement the expression belongs to.
        Statement: Statement
        /// How many lists are open around the caret.
        Deep: int
        /// The elements before the caret's own in the innermost of them.
        Held: Placed list list
        /// The element at the caret, or the whole expression outside a list.
        Element: Placed list
        /// Whether a blank stands before the caret, or nothing at all.
        Blank: bool
    }

module Foresight =

    let private most = 6

    /// <summary>
    /// What a set of songs teaches.
    /// </summary>
    /// <param name="songs">The scripts.</param>
    /// <returns>What is learnt.</returns>
    /// <example><code>Lesson.songs |> Foresight.from</code></example>
    let from songs =
        { Habits = songs |> List.fold (fun habits song -> habits |> Habits.adding 1 (Habits.ofScript song)) Habits.none
          Stock = songs |> List.collect Script.read |> List.distinctBy _.Text
          Songs = songs |> List.sortBy String.length }

    /// <summary>
    /// What is learnt with the habits of the person added, which count three times.
    /// </summary>
    /// <param name="habits">The habits.</param>
    /// <param name="learnt">What was learnt.</param>
    /// <returns>What is learnt.</returns>
    /// <example><code>Foresight.from [] |> Foresight.knowing Habits.none</code></example>
    let knowing habits learnt =
        { learnt with
            Learnt.Habits = learnt.Habits |> Habits.adding 3 habits }

    /// <summary>
    /// How many characters of a name stand before the caret.
    /// </summary>
    /// <param name="head">The script up to the caret.</param>
    /// <returns>The count.</returns>
    let private begun head =
        head
        |> Seq.rev
        |> Seq.takeWhile (fun letter -> Char.IsLetterOrDigit letter || letter = '_')
        |> Seq.length

    /// <summary>
    /// The guess that finishes what has been typed, when what has been typed is its beginning.
    /// </summary>
    /// <param name="typed">What has been typed of it, up to the caret.</param>
    /// <param name="whole">The whole of it.</param>
    /// <returns>The guess. Nothing, when it begins otherwise or adds nothing.</returns>
    /// <remarks>The word at the caret may be typed in small or in capital letters. What stands before it must be the same.</remarks>
    let private finishing typed whole =
        let typed, whole = string typed, string whole
        let word = begun typed
        let settled = String.length typed - word

        match
            String.length whole > String.length typed
            && whole.StartsWith(typed, StringComparison.OrdinalIgnoreCase)
            && whole.StartsWith(typed.Substring(0, settled), StringComparison.Ordinal)
        with
        | false -> None
        | true ->
            let written = whole.Substring settled
            let lines = whole.Trim().Split '\n'

            let shown =
                match lines with
                | [| line |] -> line
                | _ -> lines[0].TrimEnd() + " …"

            Some { Label = shown; Adds = written; Drops = word; Past = 0 }

    /// <summary>
    /// The things counted, the most frequent first.
    /// </summary>
    /// <param name="counts">The things with their counts.</param>
    /// <returns>The things.</returns>
    let private ranked counts =
        counts |> Map.toList |> List.sortByDescending snd |> List.map fst

    /// <summary>
    /// The steps that may follow a value, the likeliest first. Nothing written stands for the end of the expression.
    /// </summary>
    /// <param name="stand">Where the caret stands.</param>
    /// <param name="holds">The value.</param>
    /// <param name="verb">The verb that gave it, or nothing written for a value that began the expression.</param>
    /// <returns>The verbs.</returns>
    let private following stand holds verb =
        let kind = Script.kind holds
        let exact = stand.Ways |> Habits.after (Cue.After(kind, verb))

        stand.Ways
        |> Map.toList
        |> List.collect (fun (cue, found) ->
            match cue with
            | Cue.After(other, _) when other = kind -> Map.toList found
            | Cue.After _
            | Cue.Given _
            | Cue.Sounded _
            | Cue.Next _ -> [])
        |> List.groupBy fst
        |> List.map (fun (step, counts) ->
            let direct = exact |> Map.tryFind step |> Option.defaultValue 0
            step, 5 * direct + List.sumBy snd counts)
        |> List.filter (fun (step, _) -> step <> verb || step = "")
        |> List.sortByDescending snd
        |> List.map fst

    /// <summary>
    /// The sounds the script has, the likeliest for a name first.
    /// </summary>
    /// <param name="stand">Where the caret stands.</param>
    /// <param name="name">The name being bound.</param>
    /// <returns>The names of the sounds.</returns>
    let private sounds stand name =
        let usual = stand.Ways |> Habits.after (Cue.Sounded(Option.defaultValue "" name))

        stand.Behind
        |> List.filter (fun statement -> statement.Holds = Holds.Sound)
        |> List.choose _.Name
        |> List.distinct
        |> List.sortByDescending (fun sound ->
            let fresh =
                match Set.contains sound stand.Used with
                | true -> 0
                | false -> 1

            10 * (usual |> Map.tryFind sound |> Option.defaultValue 0) + fresh)

    let private instruments = [ "Synths.warmBass"; "Acoustic.acousticGrandPiano"; "Acoustic.marimba" ]

    /// <summary>
    /// What may be written after a verb, the likeliest first.
    /// </summary>
    /// <param name="stand">Where the caret stands.</param>
    /// <param name="name">The name being bound.</param>
    /// <param name="holds">What is piped into the verb.</param>
    /// <param name="verb">The verb.</param>
    /// <returns>The arguments, each with a space before it. One that is empty, when the verb takes none.</returns>
    let private arguments stand name holds verb =
        match Set.contains verb Habits.soundVerbs, verb, stand.Ways |> Habits.after (Cue.Given verb) |> ranked with
        | true, ("Notes.on" | "Chord.on"), given ->
            sounds stand name @ (given |> List.filter _.Contains('.')) @ instruments
            |> List.distinct
            |> List.map (fun sound -> " " + sound)
        | true, _, _ -> sounds stand name |> List.map (fun sound -> " " + sound)
        | false, "Bars.together", _ ->
            let long =
                match holds with
                | Holds.Many held -> held |> List.map Script.long |> List.fold max 1
                | single -> Script.long single

            [ $" {long}<bar>" ]
        | false, _, [] -> [ "" ]
        | false, _, given -> given |> List.map (fun argument -> " " + argument)

    /// <summary>
    /// The names of what is bound before the caret and gives a certain kind of thing.
    /// </summary>
    /// <param name="kinds">The kinds.</param>
    /// <param name="stand">Where the caret stands.</param>
    /// <returns>The names, in the order they were bound.</returns>
    let private named kinds stand =
        stand.Behind
        |> List.filter (fun statement -> List.contains (Script.kind statement.Holds) kinds)
        |> List.choose _.Name
        |> List.distinct

    /// <summary>
    /// The end of the song: every part together, and the tempo.
    /// </summary>
    /// <param name="stand">Where the caret stands.</param>
    /// <returns>The text. Nothing, when there is no part or the script already ends in a song.</returns>
    let private ending stand =
        let parts = named [ Kind.Part ] stand

        let closed =
            stand.Behind
            |> List.exists (fun statement -> statement.Holds = Holds.Song || statement.Holds = Holds.Filed)

        match parts, closed with
        | [], _
        | _, true -> []
        | _, false ->
            let first verb usual =
                stand.Ways |> Habits.after (Cue.Given verb) |> ranked |> List.tryHead |> Option.defaultValue usual

            let long = parts |> List.map (fun part -> Script.long stand.Known[part]) |> List.fold max 1
            let together = String.concat "; " parts
            let tempo = first "Song.inOrder" "120.0<bpm>"
            [ $"[ [ {together} ] |> Bars.together {long}<bar> ]\n|> Song.inOrder {tempo}" ]

    /// <summary>
    /// The figures no part uses yet, chained and given to a sound no part uses yet.
    /// </summary>
    /// <param name="learnt">What was learnt.</param>
    /// <param name="stand">Where the caret stands.</param>
    /// <returns>The statement, when there are at least two such figures and a sound.</returns>
    let private chained learnt stand =
        let idle kind = named [ kind ] stand |> List.filter (fun name -> not (Set.contains name stand.Used))

        match idle Kind.Figure, idle Kind.Sound @ named [ Kind.Sound ] stand with
        | (_ :: _ :: _ as figures), sound :: _ ->
            learnt.Stock
            |> List.filter (fun statement ->
                Script.kind statement.Holds = Kind.Part && List.contains sound statement.Needs)
            |> List.choose _.Name
            |> List.tryFind (fun name -> not (Set.contains name stand.Taken))
            |> Option.map (fun name ->
                let held = String.concat "; " figures
                $"let {name} = [ {held} ] |> Notes.inOrder |> Notes.on {sound}")
            |> Option.toList
        | _ -> []

    /// <summary>
    /// A line for each sound of the script that no example song has: an example's line, with the sound changed.
    /// </summary>
    /// <param name="learnt">What was learnt.</param>
    /// <param name="stand">Where the caret stands.</param>
    /// <returns>The statements.</returns>
    let private borrowed learnt stand =
        let taught = learnt.Stock |> List.filter (fun statement -> statement.Holds = Holds.Sound) |> List.choose _.Name

        named [ Kind.Sound ] stand
        |> List.filter (fun sound -> not (Set.contains sound stand.Used || List.contains sound taught))
        |> List.collect (fun sound ->
            learnt.Stock
            |> List.filter (fun statement -> Script.kind statement.Holds = Kind.Part)
            |> List.choose (fun statement ->
                match statement.Name, statement.Needs with
                | Some name, [ other ] when not (Set.contains name stand.Taken) && statement.Text.EndsWith("on " + other) ->
                    Some(statement.Text.Substring(0, statement.Text.Length - other.Length) + sound)
                | _ -> None)
            |> List.truncate 2)

    /// <summary>
    /// The statements that may be written next, the likeliest first.
    /// </summary>
    /// <param name="learnt">What was learnt.</param>
    /// <param name="stand">Where the caret stands.</param>
    /// <returns>The texts of the statements.</returns>
    /// <remarks>A statement of an example song is offered once the names it uses are bound and while its own name is free.</remarks>
    let private statements learnt stand =
        let previous = stand.Behind |> List.tryLast |> Option.bind _.Name |> Option.defaultValue ""
        let next = stand.Ways |> Habits.after (Cue.Next previous)
        let bound = stand.Behind |> List.choose _.Name |> Set.ofList
        let frequent name = next |> Map.tryFind name |> Option.defaultValue 0

        let waiting =
            named [ Kind.Sound ] stand
            |> List.filter (fun sound -> not (Set.contains sound stand.Used))
            |> List.length

        let stock =
            learnt.Stock
            |> List.choose (fun statement ->
                match statement.Name with
                | Some name when
                    not (Set.contains name stand.Taken)
                    && statement.Needs |> List.forall (fun need -> Set.contains need bound)
                    ->
                    let ready =
                        match statement.Needs |> List.exists (fun need -> not (Set.contains need stand.Used)) with
                        | true -> 2
                        | false -> 0

                    Some(name, statement.Text, 4 * frequent name + ready)
                | Some _
                | None -> None)
            |> List.sortByDescending (fun (_, _, score) -> score)
            |> List.distinctBy (fun (name, _, _) -> name)
            |> List.map (fun (_, text, score) -> text, score)

        let finish =
            match waiting with
            | 0 -> 1000
            | _ -> 4 * frequent ""

        (borrowed learnt stand |> List.map (fun text -> text, 900))
        @ (chained learnt stand |> List.map (fun text -> text, 500))
        @ (ending stand |> List.map (fun text -> text, finish))
        @ stock
        |> List.sortByDescending snd
        |> List.map fst

    /// <summary>
    /// The guesses for a new statement at the margin, or for the beginning of one.
    /// </summary>
    /// <param name="learnt">What was learnt.</param>
    /// <param name="stand">Where the caret stands.</param>
    /// <param name="typed">What has been typed of it.</param>
    /// <returns>The guesses.</returns>
    let private beginnings learnt stand typed =
        let whole =
            match stand.Behind, String.IsNullOrWhiteSpace stand.Rest, typed with
            | [], true, "" ->
                learnt.Songs
                |> List.truncate 1
                |> List.map (fun song -> { Label = "A small song"; Adds = song; Drops = 0; Past = 0 })
            | _ -> []

        match statements learnt stand |> List.choose (finishing typed) with
        | first :: rest -> first :: whole @ rest
        | [] -> whole

    /// <summary>
    /// The guesses for what a name is bound to, when no example song binds that name.
    /// </summary>
    /// <param name="learnt">What was learnt.</param>
    /// <param name="stand">Where the caret stands.</param>
    /// <param name="typed">What has been typed of the statement.</param>
    /// <returns>The guesses.</returns>
    let private bodies learnt stand typed =
        let typed = string typed
        let equals = typed.IndexOf '='

        match equals with
        | -1 -> []
        | _ ->
            let start = typed.Substring(0, equals + 1)

            statements learnt { stand with Taken = Set.empty }
            |> List.filter (fun text -> text.StartsWith "let " && text.Contains '=')
            |> List.map (fun text -> start + text.Substring(text.IndexOf '=' + 1))
            |> List.choose (finishing typed)
            |> List.map (fun guess -> { guess with Label = guess.Label.Substring(start.Length).TrimStart() })

    /// <summary>
    /// The finished texts of one writing in a script.
    /// </summary>
    /// <param name="writing">The writing.</param>
    /// <param name="script">The script.</param>
    /// <returns>The texts, in order.</returns>
    let private texts writing script =
        Script.pieces script
        |> List.choose Script.quoted
        |> List.filter (fun (text, closed) -> closed && Script.writing text = Some writing)
        |> List.map fst

    /// <summary>
    /// Where the caret stands in the expression of a statement.
    /// </summary>
    /// <param name="stand">Where it stands in the script.</param>
    /// <param name="statement">The statement at the caret.</param>
    /// <returns>The spot.</returns>
    let private spotted stand statement =
        let lists = statement.Body |> Script.unclosed |> List.filter (fun placed -> placed.Piece = Piece.Opened "[")

        let held, element =
            match lists with
            | [] -> [], statement.Body
            | bracket :: _ ->
                let inner = statement.Body |> List.filter (fun placed -> placed.Opens > bracket.Opens)
                let ended = inner |> List.tryLast |> Option.exists (fun last -> last.Piece = Piece.Apart || Option.isSome (Script.indented last))

                match ended, Script.elements inner |> List.rev with
                | true, _ -> Script.elements inner, []
                | false, last :: earlier -> List.rev earlier, last
                | false, [] -> [], []

        { Statement = statement
          Deep = List.length lists
          Held = held
          Element = element
          Blank = stand.Head = "" || Char.IsWhiteSpace stand.Head[String.length stand.Head - 1] }

    /// <summary>
    /// The blank to write before the next word, unless one is there.
    /// </summary>
    /// <param name="spot">Where the caret stands.</param>
    /// <returns>A blank, or nothing written.</returns>
    let private space spot =
        match spot.Blank with
        | true -> ""
        | false -> " "

    /// <summary>
    /// What to write before the next pipe: a new line set in as the others are, or a blank.
    /// </summary>
    /// <param name="spot">Where the caret stands.</param>
    /// <returns>The blank space.</returns>
    let private onward spot =
        let hanging = spot.Statement.Body |> List.tryPick Script.indented |> Option.defaultValue 0

        match spot.Blank, spot.Deep, spot.Statement.Name with
        | true, _, _ -> ""
        | false, 0, Some _ when hanging > 0 -> "\n" + String.replicate hanging " "
        | false, 0, None -> "\n"
        | false, _, _ -> " "

    /// <summary>
    /// The names of some kinds that a list does not hold yet.
    /// </summary>
    /// <param name="kinds">The kinds.</param>
    /// <param name="stand">Where the caret stands.</param>
    /// <param name="elements">The elements the list holds.</param>
    /// <returns>The names.</returns>
    let private spare kinds stand elements =
        let used = elements |> List.collect Script.bare |> List.choose Script.named
        named kinds stand |> List.filter (fun name -> not (List.contains name used))

    /// <summary>
    /// The guesses after something finished: another step, the end of the list, or the next statement.
    /// </summary>
    /// <param name="learnt">What was learnt.</param>
    /// <param name="stand">Where the caret stands in the script.</param>
    /// <param name="spot">Where it stands in the expression.</param>
    /// <param name="holds">What is finished.</param>
    /// <param name="verb">The verb that gave it, or nothing written.</param>
    /// <returns>The guesses.</returns>
    let private after learnt stand spot holds verb =
        let last = String.IsNullOrWhiteSpace stand.Rest && not spot.Blank && holds <> Holds.Filed && holds <> Holds.Song

        let next () =
            { stand with
                Behind = stand.Behind @ [ spot.Statement ]
                Known = Script.binding stand.Known { spot.Statement with Holds = holds } }
            |> statements learnt
            |> List.truncate 2
            |> List.map (fun text ->
                match text.Contains '\n' || spot.Statement.Text.Contains '\n' with
                | true -> "\n\n" + text
                | false -> "\n" + text)

        following stand holds verb
        |> List.collect (fun step ->
            match step, spot.Deep, last with
            | "", 0, true -> next ()
            | "", 0, false -> []
            | "", _, _ -> [ space spot + "]" ]
            | verb, _, _ ->
                arguments stand spot.Statement.Name holds verb
                |> List.truncate 1
                |> List.map (fun argument -> onward spot + "|> " + verb + argument))
        |> List.choose (finishing "")

    /// <summary>
    /// The guesses for an element of a list before any of it is typed.
    /// </summary>
    /// <param name="learnt">What was learnt.</param>
    /// <param name="stand">Where the caret stands in the script.</param>
    /// <param name="spot">Where it stands in the expression.</param>
    /// <returns>The guesses: every name that fits, each of them, or a first bar where a list of figures begins without any.</returns>
    let private chosen learnt stand spot =
        let figures = spot.Held = [] && spot.Deep = 1 && Option.isSome spot.Statement.Name

        let kinds =
            match spot.Held, figures with
            | first :: _, _ -> [ Script.value stand.Known first |> Script.kind ]
            | [], true -> [ Kind.Figure ]
            | [], false -> [ Kind.Part; Kind.Section ]

        let written =
            match spare kinds stand spot.Held, figures with
            | [], true ->
                ""
                |> Tunes.next NoteText { Own = []; Others = learnt.Songs |> List.collect (texts NoteText) } false
                |> List.truncate 1
                |> List.map (fun (_, bar) -> $"\"{bar}\" |> Notes.read")
            | [], false -> []
            | names, _ -> String.concat "; " names + " ]" :: names

        written |> List.choose (fun text -> finishing "" (space spot + text))

    /// <summary>
    /// The guesses where an element is only a name so far.
    /// </summary>
    /// <param name="learnt">What was learnt.</param>
    /// <param name="stand">Where the caret stands in the script.</param>
    /// <param name="spot">Where it stands in the expression.</param>
    /// <param name="name">The name.</param>
    /// <param name="typed">The name as it is typed, with what follows it.</param>
    /// <returns>The guesses: more of the list, a step after the name, or the names it may be the beginning of.</returns>
    let private afterName learnt stand spot name typed =
        let longer = stand.Known |> Map.keys |> Seq.toList |> List.choose (finishing typed)

        match Map.tryFind name stand.Known, spot.Deep > 1 || spot.Deep = 1 && spot.Held <> [] with
        | Some holds, true ->
            let more =
                match spare [ Script.kind holds ] stand (spot.Element :: spot.Held) with
                | [] -> []
                | first :: _ as names -> [ "; " + String.concat "; " names + " ]"; "; " + first ]

            more @ [ space spot + "]" ] |> List.choose (finishing "")
        | Some holds, false -> longer @ after learnt stand spot holds ""
        | None, _ -> longer

    /// <summary>
    /// The guesses for a step after a pipe, and for what follows it once it is whole.
    /// </summary>
    /// <param name="learnt">What was learnt.</param>
    /// <param name="stand">Where the caret stands in the script.</param>
    /// <param name="spot">Where it stands in the expression.</param>
    /// <param name="earlier">The steps before it, at least one.</param>
    /// <param name="step">What is written of it.</param>
    /// <returns>The guesses.</returns>
    let private stepping learnt stand spot earlier step =
        let holds = Script.chained stand.Known earlier
        let given verb = arguments stand spot.Statement.Name holds verb
        let wholly verb = given verb |> List.map ((+) verb)

        let before =
            match earlier with
            | [ _ ] -> None
            | _ -> earlier |> List.last |> Script.called |> Option.map fst

        let verbs = before |> Option.defaultValue "" |> following stand holds |> List.filter ((<>) "")

        let typed =
            match step with
            | first :: _ -> stand.Head.Substring first.Opens
            | [] -> ""

        let lead =
            match step, spot.Blank with
            | [], false -> " "
            | [], true
            | _ :: _, _ -> ""

        let wholes =
            match Script.called step with
            | Some(verb, arguments) when arguments <> [] || List.contains verb verbs -> wholly verb
            | Some _
            | None -> verbs |> List.collect (wholly >> List.truncate 1)

        let filling = wholes |> List.choose (fun whole -> finishing typed (lead + whole))

        let whole (verb, arguments) =
            let wanted = given verb |> List.tryHead |> Option.map (Script.pieces >> List.length) |> Option.defaultValue 0

            let growing =
                match arguments |> List.tryLast |> Option.bind Script.digits, spot.Blank with
                | Some digits, false -> not (digits.EndsWith '>' || List.contains (typed.TrimEnd()) wholes)
                | Some _, true
                | None, _ -> false

            let settled = wanted > 0 || Script.value stand.Known spot.Element <> Holds.Unsaid
            List.length arguments >= wanted && not growing && settled

        match Script.called step |> Option.filter whole with
        | Some(verb, _) -> filling @ after learnt stand spot (Script.value stand.Known spot.Element) verb
        | None -> filling

    /// <summary>
    /// The guesses inside an expression.
    /// </summary>
    /// <param name="learnt">What was learnt.</param>
    /// <param name="stand">Where the caret stands.</param>
    /// <param name="statement">The statement at the caret.</param>
    /// <returns>The guesses.</returns>
    let private within learnt stand statement =
        let spot = spotted stand statement

        match spot.Deep, spot.Element |> Script.steps |> List.map Script.bare |> List.rev with
        | 0, ([] | [ [] ]) -> bodies learnt stand statement.Text
        | _, ([] | [ [] ]) -> chosen learnt stand spot
        | _, [ first :: _ as step ] ->
            match Script.called step with
            | Some(name, []) -> stand.Head.Substring first.Opens |> afterName learnt stand spot name
            | called ->
                called
                |> Option.map fst
                |> Option.defaultValue ""
                |> after learnt stand spot (Script.chained stand.Known [ step ])
        | _, step :: earlier -> stepping learnt stand spot (List.rev earlier) step

    /// <summary>
    /// The guesses inside a text between quotes.
    /// </summary>
    /// <param name="learnt">What was learnt.</param>
    /// <param name="stand">Where the caret stands.</param>
    /// <param name="statement">The statement at the caret.</param>
    /// <param name="inside">The text from its opening quote to the caret.</param>
    /// <returns>The guesses.</returns>
    let private sung learnt stand statement inside =
        let line = stand.Rest |> Seq.takeWhile ((<>) '\n') |> Seq.toArray |> String
        let shut = line.TrimStart().StartsWith '"'

        let before =
            statement.Body
            |> Script.steps
            |> List.tryLast
            |> Option.bind Script.called
            |> Option.map fst
            |> Option.defaultValue ""

        let usual =
            learnt.Stock
            |> List.tryFind (fun other -> other.Name = statement.Name && Script.kind other.Holds = Kind.Part)
            |> Option.map (fun other ->
                match other.Text.Contains "Hits.on" with
                | true -> HitText
                | false -> NoteText)

        let writing =
            match before, line.Contains "Hits.", line.Contains "Notes.", Script.writing inside, usual with
            | "Part.rhythm", _, _, _, _
            | "", true, _, _, _
            | "", false, false, Some HitText, _
            | "", false, false, None, Some HitText -> Some HitText
            | "", _, _, _, _ -> Some NoteText
            | _ -> None

        match writing with
        | None -> []
        | Some writing ->
            let behind = stand.Head.Substring(0, String.length stand.Head - String.length inside - 1)

            let heard =
                { Own = texts writing behind
                  Others = learnt.Songs |> List.collect (texts writing) }

            inside
            |> Tunes.next writing heard shut
            |> List.map (fun (dropped, added) -> { Label = added.Trim(); Adds = added; Drops = dropped; Past = 0 })

    /// <summary>
    /// What may be written next at the caret, the likeliest first.
    /// </summary>
    /// <param name="learnt">What was learnt.</param>
    /// <param name="text">The script.</param>
    /// <param name="caret">The caret, in characters.</param>
    /// <returns>The guesses, six at most. None in a remark, nor before something already written on the line.</returns>
    /// <remarks>The same script and caret always give the same guesses.</remarks>
    /// <example><code>Foresight.at (Foresight.from []) "" 0</code></example>
    let at learnt text caret =
        let text = string text
        let caret = caret |> max 0 |> min (String.length text)
        let head, rest = text.Substring(0, caret), text.Substring caret
        let line = rest |> Seq.takeWhile ((<>) '\n') |> Seq.filter (fun letter -> not (Char.IsWhiteSpace letter)) |> Seq.toArray |> String
        let placed = Script.pieces head
        let remarking = placed |> List.tryLast |> Option.exists (fun last -> last.Piece = Piece.Remark)

        let singing =
            match placed |> List.tryLast |> Option.bind Script.quoted with
            | Some(inside, false) -> Some inside
            | Some(_, true)
            | None -> None

        match remarking || singing = None && line.TrimEnd(']', ')') <> "" with
        | true -> []
        | false ->
            let atMargin = head = "" || head.EndsWith '\n'
            let statementsHere = Script.read head

            let behind, current =
                match atMargin, List.rev statementsHere with
                | false, current :: earlier -> List.rev earlier, Some current
                | false, []
                | true, _ -> statementsHere, None

            let whole = Script.read text
            let own = current |> Option.bind _.Name |> Option.toList

            let begins = current |> Option.map _.Start |> Option.defaultValue caret

            let stand =
                { Head = head
                  Rest = rest
                  Ways = learnt.Habits |> Habits.adding 3 (Habits.ofScript (head.Substring(0, begins)))
                  Behind = behind
                  Taken = whole |> List.choose _.Name |> List.except own |> Set.ofList
                  Used = whole |> List.collect _.Needs |> Set.ofList
                  Known = behind |> List.fold Script.binding Map.empty }

            let guesses =
                match singing, current, List.tryLast behind with
                | Some inside, Some statement, _ -> sung learnt stand statement inside
                | Some _, None, _ -> []
                | None, None, Some({ Name = None } as open') when not (head.EndsWith "\n\n") && open'.Holds <> Holds.Filed && open'.Holds <> Holds.Song ->
                    within learnt { stand with Behind = List.truncate (List.length behind - 1) behind } open'
                | None, None, _ -> beginnings learnt stand ""
                | None, Some statement, _ ->
                    let typed = head.Substring statement.Start

                    match statement.Name, statement.Bound, statement.Body |> Script.bare with
                    | Some _, _, [] -> beginnings learnt stand typed @ bodies learnt stand typed
                    | _, false, _ -> beginnings learnt stand typed
                    | None, true, [ _ ]
                    | None, true, [ _; _ ] -> beginnings learnt stand typed @ within learnt stand statement
                    | _ -> within learnt stand statement

            guesses |> List.distinctBy _.Adds |> List.truncate most
