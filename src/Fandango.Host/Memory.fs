namespace Fandango.Host

open System
open System.IO
open System.Text.Json
open System.Text.Json.Nodes
open Fandango.Scene

/// <summary>
/// Where the habits of the person at this computer are kept between two sessions.
/// </summary>
type Memory =
    {
        /// The habits kept so far.
        Recall: unit -> Habits
        /// Adds habits to those kept.
        Keep: Habits -> unit
        /// Reads the names in which notes were last shown.
        Reads: unit -> Notation
        /// Keeps the names in which notes are shown.
        Choose: Notation -> unit
        /// Reads which sliders of a song are kept on show, by their names.
        Kept: string -> string list
        /// Keeps the sliders of a song that are on show, in place of those kept before.
        Hold: string -> string list -> unit
    }

/// <summary>
/// What the guesses of one session are made from.
/// </summary>
type Pupil =
    {
        /// What the example songs and the person taught.
        Learnt: Learnt
        /// The habits of the script when it was last learnt from.
        Seen: Lazy<Habits>
    }

module Memory =

    /// <summary>
    /// Reads something, and counts what cannot be reached or understood as nothing.
    /// </summary>
    /// <param name="nothing">What stands for nothing.</param>
    /// <param name="act">What reads it.</param>
    /// <returns>What was read, or nothing.</returns>
    let private readable nothing act =
        try
            act ()
        with
        | :? IOException
        | :? JsonException
        | :? UnauthorizedAccessException -> nothing

    /// <summary>
    /// Writes a file, in a folder that is made when it is missing. One that cannot be written is left alone.
    /// </summary>
    /// <param name="path">The file.</param>
    /// <param name="told">Tells its text.</param>
    let private store path told =
        try
            match Path.GetDirectoryName(string path) |> Option.ofObj |> Option.defaultValue "" with
            | "" -> ()
            | folder -> Directory.CreateDirectory folder |> ignore

            File.WriteAllText(path = string path, contents = string (told ()))
        with
        | :? IOException
        | :? UnauthorizedAccessException -> ()

    /// <summary>
    /// The sliders that a text of JSON tells of.
    /// </summary>
    /// <param name="json">An object with an array of names for each song.</param>
    /// <returns>The names of the sliders by song. What is no such array, and in it what is no text, is left out.</returns>
    let private slidersOf json =
        use whole = JsonDocument.Parse(string json)

        match whole.RootElement.ValueKind with
        | JsonValueKind.Object ->
            [ for song in whole.RootElement.EnumerateObject() do
                  match song.Value.ValueKind with
                  | JsonValueKind.Array ->
                      song.Name,
                      [ for slider in song.Value.EnumerateArray() do
                            match slider.ValueKind with
                            | JsonValueKind.String -> slider.GetString()
                            | _ -> () ]
                  | _ -> () ]
            |> Map.ofList
        | _ -> Map.empty

    /// <summary>
    /// The sliders kept on show, song by song, in a file of JSON.
    /// </summary>
    /// <param name="path">The file. It need not be there yet.</param>
    /// <param name="memory">The memory they are added to.</param>
    /// <returns>The memory, which reads and writes them there.</returns>
    /// <remarks>A song without sliders is not kept in the file.</remarks>
    /// <example><code>Memory.inFile "habits.txt" |> Memory.withSliders "sliders.json"</code></example>
    let withSliders path memory =
        let all () =
            readable Map.empty (fun () ->
                match File.Exists path with
                | true -> File.ReadAllText path |> slidersOf
                | false -> Map.empty)

        { memory with
            Kept = fun song -> all () |> Map.tryFind song |> Option.defaultValue []
            Hold =
                fun song sliders ->
                    let next =
                        match sliders with
                        | [] -> all () |> Map.remove song
                        | sliders -> all () |> Map.add song sliders

                    store path (fun () ->
                        let whole = JsonObject()

                        for KeyValue(song, sliders) in next do
                            whole.Add(song, JsonArray [| for slider in sliders -> JsonNode.op_Implicit slider |])

                        whole.ToString()) }

    /// <summary>
    /// A memory in a file of plain lines.
    /// </summary>
    /// <param name="path">The file of the habits. It need not be there yet. The names of the notes are kept beside it, in notation.txt, and the sliders in sliders.json.</param>
    /// <returns>The memory.</returns>
    /// <remarks>A file that cannot be read counts as empty, and one that cannot be written is left alone: the guesses then come from the example songs and the open script.</remarks>
    /// <example><code>Memory.inFile "habits.txt"</code></example>
    let inFile path =
        let folder = Path.GetDirectoryName(string path) |> Option.ofObj |> Option.defaultValue ""
        let notation = Path.Combine(folder, "notation.txt")

        let lines file =
            readable [] (fun () ->
                match File.Exists file with
                | true -> File.ReadAllLines file |> Array.toList
                | false -> [])

        let told lines = lines |> List.map (fun line -> line + Environment.NewLine) |> String.concat ""
        let recall () = lines path |> Habits.ofLines

        { Recall = recall
          Keep = fun habits -> store path (fun () -> recall () |> Habits.adding 1 habits |> Habits.lines |> told)
          Reads = fun () -> lines notation |> List.tryHead |> Option.map Notation.titled |> Option.defaultValue Notation.English
          Choose = fun chosen -> store notation (fun () -> told [ Notation.title chosen ])
          Kept = fun _ -> []
          Hold = fun _ _ -> () }
        |> withSliders (Path.Combine(folder, "sliders.json"))

    /// <summary>
    /// The memory of the person using this computer. It never leaves the computer.
    /// </summary>
    /// <returns>The memory.</returns>
    /// <remarks>The sliders are in the folder this system keeps for the data of programs: the library on a Mac, and the roaming application data on Windows.</remarks>
    /// <example><code>(Memory.ofThisPerson ()).Recall()</code></example>
    let ofThisPerson () =
        let within folder name =
            Path.Combine(Environment.GetFolderPath folder, "Fandango", name)

        within Environment.SpecialFolder.LocalApplicationData "habits.txt"
        |> inFile
        |> withSliders (within Environment.SpecialFolder.ApplicationData "sliders.json")

module Pupil =

    let private taught = lazy (Lesson.songs |> Foresight.from)

    /// <summary>
    /// A pupil who knows the example songs and what a memory holds.
    /// </summary>
    /// <param name="memory">The memory.</param>
    /// <returns>The pupil.</returns>
    /// <example><code>Memory.ofThisPerson () |> Pupil.taughtBy</code></example>
    let taughtBy memory =
        { Learnt = taught.Value |> Foresight.knowing (memory.Recall())
          Seen = lazy Habits.none }

    /// <summary>
    /// The pupil when a script is opened that the person did not write.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="pupil">The pupil.</param>
    /// <returns>The pupil, to whom that script teaches nothing.</returns>
    /// <example><code>pupil |> Pupil.opened "let a = 1"</code></example>
    let opened text pupil =
        { pupil with
            Pupil.Seen = lazy (Habits.ofScript text) }

    /// <summary>
    /// The pupil once a script is played, and the habits it shows that the last one did not.
    /// </summary>
    /// <param name="text">The script.</param>
    /// <param name="pupil">The pupil.</param>
    /// <returns>The pupil and the new habits, which are worth keeping.</returns>
    /// <example><code>pupil |> Pupil.played "let a = 1"</code></example>
    let played text pupil =
        let habits = Habits.ofScript text
        let fresh = habits |> Habits.beyond (pupil.Seen.Force())

        { Learnt = pupil.Learnt |> Foresight.knowing fresh
          Seen = lazy habits },
        fresh
