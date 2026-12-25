namespace Fandango.Host

open System
open System.Diagnostics
open System.IO
open System.Threading.Tasks
open Fandango.Scene

/// <summary>
/// What sounds a script, as an editor sees it.
/// </summary>
type Player =
    {
        /// Sounds a song: from its beginning when nothing sounds, otherwise from the next bar line in place of what is sounding.
        Play: Score -> unit
        /// Gives the player room for as many voices as this machine can sound, from the next time a song begins.
        Carry: int -> unit
        /// Stops the sound.
        Stop: unit -> unit
        /// Stops the sound and lets the player go.
        Close: unit -> unit
    }

/// <summary>
/// A song the child session is evaluating.
/// </summary>
type private Evaluation =
    {
        /// The script that was sent.
        Script: string
        /// The song in it.
        Song: Score
        /// Where the script was written.
        Path: string
        /// The error output since it was sent, the newest line first.
        Complaints: string list
    }

/// <summary>
/// The child session that is open, and what it was asked.
/// </summary>
type private Run =
    {
        /// The number of the child session.
        Number: int
        /// The child session, when one is open.
        Child: Process option
        /// How many voices this machine can sound, once that is known.
        Able: int option
        /// How many songs were sent.
        Sent: int
        /// The scripts sent to this child session that may still begin to be heard, by their numbers.
        Given: Map<int, string>
        /// The song being evaluated.
        Evaluating: Evaluation option
        /// The song to send after it.
        Waiting: Score option
        /// How many times the child session was asked to stop the sound and has not said that it did.
        Hushing: int
    }

/// <summary>
/// What the one keeper of the child session is sent.
/// </summary>
type private Order =
    | Sound of Score
    | Able of voices: int
    | Hush
    | Leave of AsyncReplyChannel<unit>
    | Line of run: int * line: string
    | Complaint of run: int * line: string
    | Over of run: int

module Player =

    /// <summary>
    /// Deletes a script that was evaluated.
    /// </summary>
    /// <param name="evaluation">The song that was sent.</param>
    let private forgotten evaluation =
        try
            File.Delete evaluation.Path
        with
        | :? IOException
        | :? UnauthorizedAccessException -> ()

    /// <summary>
    /// Ends the child session this player opened.
    /// </summary>
    /// <param name="run">The run.</param>
    /// <returns>The run, with no child and nothing asked of it.</returns>
    let private ended run =
        run.Child
        |> Option.iter (fun child ->
            try
                child.Kill true
            with :? InvalidOperationException ->
                ())

        run.Evaluating |> Option.iter forgotten
        { run with Child = None; Given = Map.empty; Evaluating = None; Waiting = None; Hushing = 0 }

    /// <summary>
    /// Passes on every line of a child session's output until it ends.
    /// </summary>
    /// <param name="next">Reads the next line.</param>
    /// <param name="heard">Hears each line.</param>
    /// <returns>The work of reading.</returns>
    let private followed next heard =
        Task.Run(fun () ->
            let rec listen () =
                match next () with
                | null -> ()
                | line ->
                    heard line
                    listen ()

            listen ())

    /// <summary>
    /// Tells a child session something to evaluate.
    /// </summary>
    /// <param name="lines">The lines.</param>
    /// <param name="run">The run.</param>
    /// <remarks>A session that has ended is told nothing: its end is heard by itself.</remarks>
    let private fed lines run =
        run.Child
        |> Option.iter (fun child ->
            try
                child.StandardInput.WriteLine $"{lines}"
                child.StandardInput.Flush()
            with :? IOException ->
                ())

    /// <summary>
    /// A run with a child session open, warming itself.
    /// </summary>
    /// <param name="post">Sends an order to the keeper.</param>
    /// <param name="run">The run, with no child.</param>
    /// <returns>The run with a child session, or why none was opened.</returns>
    let private opened post run =
        let directory = AppContext.BaseDirectory
        let number = run.Number + 1

        try
            let child = directory |> Compiler.started |> Process.Start
            let printed = followed child.StandardOutput.ReadLine (fun line -> post (Line(number, line)))
            let complained = followed child.StandardError.ReadLine (fun line -> post (Complaint(number, line)))
            Task.WhenAll(printed, complained).ContinueWith(fun _ -> post (Over number)) |> ignore

            let begun = { run with Number = number; Child = Some child }
            begun |> fed (Submit.assemblies directory |> Submit.opening)
            begun.Able |> Option.iter (fun voices -> begun |> fed (Submit.carrying voices))
            Ok begun
        with :? ComponentModel.Win32Exception ->
            Error "The song cannot be played: its session could not be started."

    /// <summary>
    /// A song sent to the child session, or kept until the one before it is evaluated.
    /// </summary>
    /// <param name="score">The song.</param>
    /// <param name="run">The run, with a child session.</param>
    /// <returns>The run, or why the song was not sent.</returns>
    let private submitted score run =
        match run.Evaluating with
        | Some _ -> Ok { run with Waiting = Some score }
        | None ->
            let number = run.Sent + 1
            let path = Path.Combine(Path.GetTempPath(), $"fandango-play-{Environment.ProcessId}-{run.Number}-{number}.fsx")
            let script = Submit.script (Submit.assemblies AppContext.BaseDirectory) score.Opens score.Body

            try
                File.WriteAllText(path, script)
                run |> fed (Submit.loading number path)

                Ok
                    { run with
                        Sent = number
                        Given = run.Given |> Map.add number score.Body
                        Waiting = None
                        Evaluating = Some { Script = script; Song = score; Path = path; Complaints = [] } }
            with
            | :? IOException
            | :? UnauthorizedAccessException -> Error "The song cannot be played: its script could not be written."

    /// <summary>
    /// Tells what the child session complained of while it evaluated a song, if it did.
    /// </summary>
    /// <param name="tell">Hears what the session reports.</param>
    /// <param name="evaluation">The song that was sent.</param>
    let private complained tell evaluation =
        match evaluation.Complaints |> List.rev |> String.concat "\n" with
        | nothing when String.IsNullOrWhiteSpace nothing -> ()
        | errors -> errors |> Submit.mistake evaluation.Script evaluation.Song.Body |> Report.Failed |> tell

    /// <summary>
    /// A player that compiles and sounds scripts in a session of its own, so that a mistake in one cannot harm the editor. The session stays open, and what sounds goes on while the next script is compiled.
    /// </summary>
    /// <param name="tell">Hears what the session reports. It is called from another thread.</param>
    /// <returns>The player.</returns>
    /// <remarks>
    /// The session is opened at once, so that it is ready when the first song is played. What it still had to say is dropped as soon as the sound is stopped. A script that is still being evaluated when the sound is stopped ends with its session, and another is opened.
    /// </remarks>
    /// <example><code>Player.inChildSession ignore</code></example>
    let inChildSession tell =
        let keeper =
            MailboxProcessor.Start(fun inbox ->
                let reopened run = run |> opened inbox.Post |> Result.defaultValue run

                let refused run reason =
                    tell (Report.Failed reason)
                    tell Report.Ended
                    run

                let sound score run =
                    match run.Child with
                    | Some _ -> Ok run
                    | None -> run |> opened inbox.Post
                    |> Result.bind (submitted score)
                    |> Result.defaultWith (refused run)

                let evaluated run =
                    run.Evaluating
                    |> Option.iter (fun evaluation ->
                        evaluation |> complained tell
                        evaluation |> forgotten)

                    let free = { run with Evaluating = None }

                    match run.Waiting with
                    | Some score -> free |> sound score
                    | None ->
                        match Submit.assemblies AppContext.BaseDirectory with
                        | [] -> tell Report.Ended
                        | _ :: _ -> run |> fed Submit.settling

                        free

                let rec keep run =
                    async {
                        match! inbox.Receive() with
                        | Leave gone ->
                            run |> ended |> ignore
                            gone.Reply()
                        | Hush ->
                            match run.Evaluating, run.Child with
                            | _, None -> return! keep run
                            | Some _, Some _ -> return! run |> ended |> reopened |> keep
                            | None, Some _ ->
                                run |> fed Submit.hushing
                                return! keep { run with Hushing = run.Hushing + 1 }
                        | Sound score -> return! run |> sound score |> keep
                        | Able voices ->
                            run |> fed (Submit.carrying voices)
                            return! keep { run with Able = Some voices }
                        | Line(number, "@@ HUSHED") when number = run.Number -> return! keep { run with Hushing = max 0 (run.Hushing - 1) }
                        | Line(number, line) when number = run.Number && run.Hushing = 0 ->
                            match Submit.begun line with
                            | None ->
                                tell (Submit.read line)
                                return! keep run
                            | Some begun ->
                                run.Given |> Map.tryFind begun |> Option.iter (Report.Given >> tell)
                                return! keep { run with Given = run.Given |> Map.filter (fun given _ -> given >= begun) }
                        | Complaint(number, line) when number = run.Number ->
                            match line = $"@@ DONE {run.Sent}", run.Evaluating with
                            | true, _ -> return! run |> evaluated |> keep
                            | false, Some evaluation -> return! keep { run with Evaluating = Some { evaluation with Complaints = line :: evaluation.Complaints } }
                            | false, None -> return! keep run
                        | Over number when number = run.Number ->
                            run.Evaluating |> Option.iter (complained tell)
                            tell Report.Ended
                            return! run |> ended |> keep
                        | Line _
                        | Complaint _
                        | Over _ -> return! keep run
                    }

                { Number = 0
                  Child = None
                  Able = None
                  Sent = 0
                  Given = Map.empty
                  Evaluating = None
                  Waiting = None
                  Hushing = 0 }
                |> reopened
                |> keep)

        { Play = fun score -> keeper.Post(Sound score)
          Carry = fun voices -> keeper.Post(Able voices)
          Stop = fun () -> keeper.Post Hush
          Close = fun () -> keeper.PostAndReply Leave }
