namespace Fandango.Host

open System
open System.Diagnostics
open System.IO
open System.Threading.Tasks
open Fandango.Scene
open Fandango.Stage

/// <summary>
/// What sounds a script, as an editor sees it.
/// </summary>
type Player =
    {
        /// Sounds a song: from its beginning when nothing sounds, otherwise from the next bar line in place of what is sounding.
        Play: Score -> unit
        /// Prepares a song that may be played next, in the background, in place of the one before it. Nothing drops it.
        Prepare: Score option -> unit
        /// Gives the player room for as many voices as this machine can sound, from the next time a song begins.
        Carry: int -> unit
        /// Finds the notes that a volume or a place belongs to: it is given the song that sounds, with what Stage.sought or Stage.elsewhere says in its place, and how many there are is reported.
        Reach: Score -> unit
        /// Plays the notes found last at another volume or from another spot at once. Nothing is done while they are being looked for.
        Move: Held -> unit
        /// Stops the sound.
        Stop: unit -> unit
        /// Stops the sound and lets the player go.
        Close: unit -> unit
    }

/// <summary>
/// Why a song is evaluated.
/// </summary>
type private Purpose =
    | Heard
    | Consulted
    | Foreseen

/// <summary>
/// A song the child session is evaluating.
/// </summary>
type private Evaluation =
    {
        /// The script that was sent.
        Script: string
        /// The song in it.
        Song: Score
        /// What it is evaluated for. One that is not to be heard complains to nobody.
        Purpose: Purpose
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
        /// The song to prepare, once nothing is evaluated and it is known how many voices this machine can sound.
        Ahead: Score option
        /// The song the child session holds prepared, which sounds without being evaluated again.
        Ready: Score option
        /// The song to ask for the notes of what is held, once nothing is evaluated.
        Asking: Score option
        /// The number of the script that asks for them, and that of the one the child session was asked last.
        Asked: int option * int option
        /// Where a volume or a place that is held was moved to since the song being evaluated was sent.
        Moved: Held option
        /// How many times the child session was asked to stop the sound and has not said that it did.
        Hushing: int
    }

/// <summary>
/// What the one keeper of the child session is sent.
/// </summary>
type private Order =
    | Sound of Score
    | Prepare of Score option
    | Able of voices: int
    | Find of Score
    | Move of Held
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
        { run with Child = None; Given = Map.empty; Evaluating = None; Waiting = None; Ahead = None; Ready = None; Asking = None; Asked = None, None; Moved = None; Hushing = 0 }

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
    /// <param name="purpose">What it is evaluated for.</param>
    /// <param name="score">The song.</param>
    /// <param name="run">The run, with a child session.</param>
    /// <returns>The run, or why the song was not sent.</returns>
    let private submitted purpose score run =
        match run.Evaluating, purpose with
        | Some _, Heard -> Ok { run with Waiting = Some score }
        | Some _, Consulted -> Ok { run with Asking = Some score; Asked = None, None }
        | Some _, Foreseen -> Ok { run with Ahead = Some score }
        | None, Heard when run.Ready = Some score ->
            let number = run.Sent + 1
            run |> fed (Submit.starting number)
            run |> fed Submit.settling
            Ok { run with Sent = number; Given = run.Given |> Map.add number score.Body; Waiting = None; Moved = None }
        | None, _ ->
            let number = run.Sent + 1
            let path = Path.Combine(Path.GetTempPath(), $"fandango-play-{Environment.ProcessId}-{run.Number}-{number}.fsx")

            let script, order =
                match purpose with
                | Heard -> Submit.script, Submit.loading
                | Consulted -> Submit.reaching, Submit.consulting
                | Foreseen -> Submit.foreseeing, Submit.preparing
                |> fun (written, order) -> written (Submit.assemblies AppContext.BaseDirectory) score.Opens score.Body, order

            try
                File.WriteAllText(path, script)
                run |> fed (order number path)

                let sent = { run with Sent = number; Evaluating = Some { Script = script; Song = score; Purpose = purpose; Path = path; Complaints = [] } }

                match purpose with
                | Heard -> Ok { sent with Given = run.Given |> Map.add number score.Body; Waiting = None; Ready = None; Ahead = None; Moved = None }
                | Consulted -> Ok { sent with Asking = None; Asked = Some number, None }
                | Foreseen -> Ok { sent with Ahead = None; Ready = None }
            with
            | :? IOException
            | :? UnauthorizedAccessException -> Error "The song cannot be played: its script could not be written."

    /// <summary>
    /// Tells what the child session complained of while it evaluated a song, if it did.
    /// </summary>
    /// <param name="tell">Hears what the session reports.</param>
    /// <param name="evaluation">The song that was sent.</param>
    let private complained tell evaluation =
        match evaluation.Complaints |> List.rev |> String.concat "\n", evaluation.Purpose with
        | nothing, _ when String.IsNullOrWhiteSpace nothing -> ()
        | _, (Consulted | Foreseen) -> ()
        | errors, Heard -> errors |> Submit.mistake evaluation.Script evaluation.Song.Body |> Report.Failed |> tell

    /// <summary>
    /// A player that compiles and sounds scripts in a session of its own, so that a mistake in one cannot harm the editor. The session stays open, and what sounds goes on while the next script is compiled.
    /// </summary>
    /// <param name="tell">Hears what the session reports. It is called from another thread.</param>
    /// <returns>The player.</returns>
    /// <remarks>
    /// A volume or a place moved while a song was being evaluated is told to the stage again after that song, whose own is older than the hand's.
    /// A song is prepared only once this machine's voices are counted, so that neither slows the other. One that is prepared and played unchanged is not evaluated again.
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
                    |> Result.bind (submitted Heard score)
                    |> Result.defaultWith (refused run)

                let foreseeing run =
                    match run.Child, run.Able, run.Evaluating, run.Ahead with
                    | Some _, Some _, None, Some score -> run |> submitted Foreseen score |> Result.defaultValue { run with Ahead = None }
                    | _, _, _, _ -> run

                let evaluated run =
                    run.Evaluating
                    |> Option.iter (fun evaluation ->
                        evaluation |> complained tell
                        evaluation |> forgotten

                        match evaluation.Purpose, run.Moved with
                        | Heard, Some held -> run |> fed (Submit.moving held)
                        | Heard, None
                        | (Consulted | Foreseen), _ -> ())

                    let prepared = run.Evaluating |> Option.filter (fun evaluation -> evaluation.Purpose = Foreseen)

                    let free =
                        { run with
                            Evaluating = None
                            Ready =
                                match prepared with
                                | Some evaluation -> evaluation.Complaints |> List.tryHead |> Option.fold (fun _ _ -> None) (Some evaluation.Song)
                                | None -> run.Ready }

                    match run.Waiting, run.Asking, prepared with
                    | Some score, _, _ -> free |> sound score
                    | None, Some score, _ -> free |> submitted Consulted score |> Result.defaultValue free
                    | None, None, Some _ -> foreseeing free
                    | None, None, None ->
                        match Submit.assemblies AppContext.BaseDirectory with
                        | [] -> tell Report.Ended
                        | _ :: _ -> run |> fed Submit.settling

                        foreseeing free

                let rec keep run =
                    async {
                        match! inbox.Receive() with
                        | Leave gone ->
                            run |> ended |> ignore
                            gone.Reply()
                        | Hush ->
                            match run.Evaluating, run.Child with
                            | _, None -> return! keep run
                            | Some { Purpose = (Heard | Consulted) }, Some _ -> return! run |> ended |> reopened |> keep
                            | (None | Some { Purpose = Foreseen }), Some _ ->
                                run |> fed Submit.hushing
                                return! keep { run with Hushing = run.Hushing + 1; Waiting = None }
                        | Sound score -> return! run |> sound score |> keep
                        | Prepare(Some score) -> return! { run with Ahead = Some score } |> foreseeing |> keep
                        | Prepare None ->
                            run |> fed Submit.forgetting
                            return! keep { run with Ahead = None; Ready = None }
                        | Find score ->
                            match run.Child with
                            | Some _ -> return! run |> submitted Consulted score |> Result.defaultValue run |> keep
                            | None -> return! keep run
                        | Move held ->
                            match run.Asked with
                            | Some wanted, Some asked when wanted = asked ->
                                run |> fed (Submit.moving held)
                                return! keep { run with Moved = Some held }
                            | _, _ -> return! keep run
                        | Able voices ->
                            run |> fed (Submit.carrying voices)
                            return! { run with Able = Some voices } |> foreseeing |> keep
                        | Line(number, "@@ HUSHED") when number = run.Number -> return! keep { run with Hushing = max 0 (run.Hushing - 1) }
                        | Line(number, line) when number = run.Number && run.Hushing = 0 ->
                            match Submit.begun line, Submit.consulted line with
                            | None, Some asked -> return! keep { run with Asked = fst run.Asked, Some asked }
                            | None, None ->
                                match Submit.read line, run.Asked with
                                | Report.Reached _, (Some wanted, Some asked) when wanted <> asked -> ()
                                | Report.Reached _, ((None, _) | (_, None)) -> ()
                                | report, _ -> tell report

                                return! keep run
                            | Some begun, _ ->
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
                  Ahead = None
                  Ready = None
                  Asking = None
                  Asked = None, None
                  Moved = None
                  Hushing = 0 }
                |> reopened
                |> keep)

        { Play = fun score -> keeper.Post(Sound score)
          Prepare = fun score -> keeper.Post(Prepare score)
          Carry = fun voices -> keeper.Post(Able voices)
          Reach = fun score -> keeper.Post(Find score)
          Move = fun held -> keeper.Post(Move held)
          Stop = fun () -> keeper.Post Hush
          Close = fun () -> keeper.PostAndReply Leave }
