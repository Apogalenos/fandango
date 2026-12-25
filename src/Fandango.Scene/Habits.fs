namespace Fandango.Scene

open System

/// <summary>
/// What a habit answers.
/// </summary>
[<RequireQualifiedAccess>]
type Cue =
    | After of kind: Kind * verb: string
    | Given of verb: string
    | Sounded of name: string
    | Next of name: string

/// <summary>
/// How often each thing followed each cue.
/// </summary>
type Habits = Map<Cue, Map<string, int>>

module Habits =

    let none = Map.empty

    let soundVerbs = set [ "Notes.on"; "Hits.on"; "Chord.on" ]

    /// <summary>
    /// What was seen, counted.
    /// </summary>
    /// <param name="seen">Each cue with what followed it.</param>
    /// <returns>The habits.</returns>
    let private counted seen =
        seen
        |> List.groupBy fst
        |> List.map (fun (cue, found) -> cue, found |> List.countBy snd |> Map.ofList)
        |> Map.ofList

    /// <summary>
    /// What follows what in an expression, and in the elements of the list it begins with.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="statement">The statement the expression belongs to.</param>
    /// <param name="placed">The pieces of the expression.</param>
    /// <returns>Each cue with what followed it. Nothing written follows the last step.</returns>
    let rec private followed text statement placed =
        let steps = Script.steps placed |> List.map Script.bare

        let verbs = steps |> List.skip 1 |> List.choose Script.called

        let kinds =
            [ 1 .. List.length steps ]
            |> List.map (fun count -> steps |> List.truncate count |> Script.chained statement.Before |> Script.kind)

        let chain =
            match List.length kinds = List.length verbs + 1 with
            | false -> []
            | true -> List.zip3 kinds ("" :: List.map fst verbs) (List.map fst verbs @ [ "" ])

        [ for kind, before, verb in chain do
              Cue.After(kind, before), verb

          for verb, given in verbs do
              match given, given |> List.map Script.named with
              | [], _ -> ()
              | _, [ Some sound ] when Map.tryFind sound statement.Before = Some Holds.Sound ->
                  match statement.Name with
                  | Some name -> Cue.Sounded name, sound
                  | None -> ()
              | first :: _, _ -> Cue.Given verb, (string text).Substring(first.Opens, (List.last given).Shuts - first.Opens)

          match placed |> Script.steps |> List.tryHead |> Option.bind (Script.inside "[") with
          | Some held ->
              for element in Script.elements held do
                  yield! followed text statement element
          | None -> () ]

    /// <summary>
    /// The habits one script shows.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <returns>The habits.</returns>
    /// <example><code>"let bass = Synth.saw Port.pitch" |> Habits.ofScript</code></example>
    let ofScript text =
        let statements = Script.read text
        let names = statements |> List.map (_.Name >> Option.defaultValue "")

        (statements |> List.collect (fun statement -> followed text statement statement.Body))
        @ (List.pairwise names |> List.map (fun (before, after) -> Cue.Next before, after))
        |> counted

    /// <summary>
    /// Two sets of habits made one.
    /// </summary>
    /// <param name="weigh">The count, from the count of the first and of the second.</param>
    /// <param name="first">The first.</param>
    /// <param name="second">The second.</param>
    /// <returns>The habits, without what counts for nothing.</returns>
    let private merged weigh first second =
        Seq.append (Map.keys first) (Map.keys second)
        |> Seq.distinct
        |> Seq.map (fun cue ->
            let one = first |> Map.tryFind cue |> Option.defaultValue Map.empty
            let other = second |> Map.tryFind cue |> Option.defaultValue Map.empty

            cue,
            Seq.append (Map.keys one) (Map.keys other)
            |> Seq.distinct
            |> Seq.map (fun step ->
                step,
                weigh (one |> Map.tryFind step |> Option.defaultValue 0) (other |> Map.tryFind step |> Option.defaultValue 0))
            |> Seq.filter (fun (_, count) -> count > 0)
            |> Map.ofSeq)
        |> Seq.filter (fun (_, found) -> not (Map.isEmpty found))
        |> Map.ofSeq

    /// <summary>
    /// Habits with others added, each of them counting several times.
    /// </summary>
    /// <param name="times">How many times each of the others counts.</param>
    /// <param name="others">The others.</param>
    /// <param name="habits">The habits.</param>
    /// <returns>The habits together.</returns>
    /// <example><code>Habits.none |> Habits.adding 3 (Habits.ofScript "let a = 1")</code></example>
    let adding times others habits =
        merged (fun count more -> count + times * more) habits others

    /// <summary>
    /// What a script shows beyond what an earlier state of it showed.
    /// </summary>
    /// <param name="earlier">The habits of the earlier state.</param>
    /// <param name="habits">The habits of the script now.</param>
    /// <returns>The habits that are new.</returns>
    /// <remarks>A script played twice is so learnt from once.</remarks>
    /// <example><code>Habits.none |> Habits.beyond Habits.none</code></example>
    let beyond earlier habits = merged (-) habits earlier

    /// <summary>
    /// How often something followed a cue.
    /// </summary>
    /// <param name="cue">The cue.</param>
    /// <param name="habits">The habits.</param>
    /// <returns>Each thing with its count.</returns>
    /// <example><code>Habits.none |> Habits.after (Cue.Given "Part.swing")</code></example>
    let after cue habits =
        habits |> Map.tryFind cue |> Option.defaultValue Map.empty

    /// <summary>
    /// The word a kind is kept under.
    /// </summary>
    /// <param name="kind">The kind.</param>
    /// <returns>The word.</returns>
    let rec private worded kind =
        match kind with
        | Kind.Text(Some NoteText) -> "notes"
        | Kind.Text(Some HitText) -> "hits"
        | Kind.Text None -> "words"
        | Kind.Figure -> "figure"
        | Kind.Part -> "part"
        | Kind.Section -> "section"
        | Kind.Sound -> "sound"
        | Kind.Song -> "song"
        | Kind.Note -> "note"
        | Kind.Filed -> "file"
        | Kind.Many first -> "many " + worded first
        | Kind.Nothing -> "nothing"
        | Kind.Unsaid -> "unsaid"

    let private simple =
        [ Kind.Text(Some NoteText)
          Kind.Text(Some HitText)
          Kind.Text None
          Kind.Figure
          Kind.Part
          Kind.Section
          Kind.Sound
          Kind.Song
          Kind.Note
          Kind.Filed
          Kind.Nothing
          Kind.Unsaid ]
        |> List.map (fun kind -> worded kind, kind)
        |> Map.ofList

    /// <summary>
    /// The kind kept under a word.
    /// </summary>
    /// <param name="word">The word.</param>
    /// <returns>The kind, or nothing when no kind has that word.</returns>
    let rec private kindOf word =
        let word = string word

        match word.StartsWith "many " with
        | true -> word.Substring 5 |> kindOf |> Option.map Kind.Many
        | false -> Map.tryFind word simple

    /// <summary>
    /// The habits as lines of text, one for each thing that followed a cue.
    /// </summary>
    /// <param name="habits">The habits.</param>
    /// <returns>The lines.</returns>
    /// <example><code>Habits.none |> Habits.lines</code></example>
    let lines habits =
        [ for KeyValue(cue, found) in habits do
              for KeyValue(step, count) in found |> Map.filter (fun step _ -> step |> String.forall (Char.IsControl >> not)) do
                  let told =
                      match cue with
                      | Cue.After(kind, verb) -> [ "after"; worded kind; verb ]
                      | Cue.Given verb -> [ "given"; verb; "" ]
                      | Cue.Sounded name -> [ "sounded"; name; "" ]
                      | Cue.Next name -> [ "next"; name; "" ]

                  told @ [ step; string count ] |> String.concat "\t" ]

    /// <summary>
    /// The habits told by lines of text. A line that cannot be read is left out.
    /// </summary>
    /// <param name="lines">The lines.</param>
    /// <returns>The habits.</returns>
    /// <example><code>[ "given\tPart.swing\t\t56&lt;pct&gt;\t2" ] |> Habits.ofLines</code></example>
    let ofLines lines =
        lines
        |> List.choose (fun line ->
            match (string line).Split '\t' with
            | [| told; first; second; step; count |] ->
                let cue =
                    match told with
                    | "after" -> kindOf first |> Option.map (fun kind -> Cue.After(kind, second))
                    | "given" -> Some(Cue.Given first)
                    | "sounded" -> Some(Cue.Sounded first)
                    | "next" -> Some(Cue.Next first)
                    | _ -> None

                match cue, Int32.TryParse count with
                | Some cue, (true, count) when count > 0 -> Some(cue, (step, count))
                | _ -> None
            | _ -> None)
        |> List.groupBy fst
        |> List.map (fun (cue, found) -> cue, found |> List.map snd |> Map.ofList)
        |> Map.ofList
