module Fandango.Session.Smoke.Tests.ChildSession

open System
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open System.Threading.Tasks

/// <summary>
/// A child dotnet fsi started by a test.
/// </summary>
type Child =
    {
        /// The process, started by the test and stopped by its own process id.
        Process: Process
        /// What the child prints on its error output, read as it comes so that the pipe never fills.
        Errors: Task<string>
    }

/// <summary>
/// How a wait for a line of the child ended.
/// </summary>
type Waited =
    | Reached of lines: string list
    | Ended of lines: string list
    | TimedOut of lines: string list

/// <summary>
/// How a child's life ended.
/// </summary>
type Ending =
    | Finished of exitCode: int * lines: string list * errors: string
    | Overran of processId: int * lines: string list * errors: string

let repository = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "..", ".."))

/// <summary>
/// Starts dotnet fsi on the smoke script, with the simulated device of 48000 hertz, with its standard input open.
/// </summary>
/// <returns>The child.</returns>
let start () =
    let info =
        ProcessStartInfo(
            "dotnet",
            "fsi --nologo --quiet --use:tools/session-smoke.fsx",
            WorkingDirectory = repository,
            RedirectStandardInput = true,
            RedirectStandardOutput = true,
            RedirectStandardError = true
        )

    info.Environment["FONIA_DEVICE"] <- "simulated:48000"
    let started = Process.Start info
    { Process = started; Errors = started.StandardError.ReadToEndAsync() }

/// <summary>
/// Sends text to the child's standard input.
/// </summary>
/// <param name="text">The submissions, each ended by two semicolons.</param>
/// <param name="child">The child.</param>
let submit text child =
    child.Process.StandardInput.Write(String.concat "" [ text; "\n" ])
    child.Process.StandardInput.Flush()

let private said = Regex(@"^@@ (?<name>\S+) (?<value>.*)$")

/// <summary>
/// Reads a line the script said: the marker, a name and a value.
/// </summary>
/// <param name="line">A line of the child's output.</param>
/// <returns>The name and the value as printed, or none when the line is not one the script said.</returns>
let (|Said|_|) line =
    match said.Match line with
    | found when found.Success -> Some(found.Groups["name"].Value, found.Groups["value"].Value)
    | _ -> None

/// <summary>
/// What the child said under a name: the value of the last line the script said with it.
/// </summary>
/// <param name="name">The name the script said.</param>
/// <param name="lines">The lines the child printed.</param>
/// <returns>The value as printed, or none when the child never said the name.</returns>
let valueOf name lines =
    lines
    |> List.choose (fun line ->
        match line with
        | Said(found, value) when found = name -> Some value
        | _ -> None)
    |> List.tryLast

/// <summary>
/// Reads the child's output line by line until the child says a name, the output ends or the limit passes for a single line.
/// </summary>
/// <param name="name">The name to wait for.</param>
/// <param name="limitSeconds">The longest wait for one line, a bound on a wait and never a measure.</param>
/// <param name="child">The child.</param>
/// <returns>All the lines read, with how the wait ended.</returns>
let until name limitSeconds child =
    let rec read lines =
        let pending = child.Process.StandardOutput.ReadLineAsync()

        match pending.Wait(limitSeconds * 1000) with
        | false -> TimedOut(List.rev lines)
        | true ->
            match pending.Result with
            | null -> Ended(List.rev lines)
            | Said(found, _) as line when found = name -> Reached(List.rev (line :: lines))
            | line -> read (line :: lines)

    read []

/// <summary>
/// Reads what is left of the child's output up to its end.
/// </summary>
/// <param name="limitSeconds">The longest wait for one line.</param>
/// <param name="child">The child.</param>
/// <returns>The lines, or none when a line did not come in time.</returns>
let rest limitSeconds child =
    match until "" limitSeconds child with
    | Ended lines -> Some lines
    | Reached lines -> Some lines
    | TimedOut _ -> None

/// <summary>
/// Collects the end of a child that has closed its output: its exit code and error output, or kills it by its process id when it does not end.
/// </summary>
/// <param name="limitSeconds">The longest wait for the process to exit.</param>
/// <param name="lines">The lines read so far.</param>
/// <param name="child">The child.</param>
/// <returns>How the child ended.</returns>
let ending limitSeconds lines child =
    let id = child.Process.Id

    match child.Process.WaitForExit(limitSeconds * 1000) with
    | true -> Finished(child.Process.ExitCode, lines, child.Errors.Result)
    | false ->
        child.Process.Kill true
        child.Process.WaitForExit()
        Overran(id, lines, child.Errors.Result)

/// <summary>
/// Closes the child's standard input, as a user does at the end of a session, and waits for the child to end.
/// </summary>
/// <param name="limitSeconds">The longest wait for one line and for the exit.</param>
/// <param name="lines">The lines read so far.</param>
/// <param name="child">The child.</param>
/// <returns>How the child ended.</returns>
let close limitSeconds lines child =
    child.Process.StandardInput.Close()

    match rest limitSeconds child with
    | Some more -> ending limitSeconds (lines @ more) child
    | None ->
        child.Process.Kill true
        child.Process.WaitForExit()
        Overran(child.Process.Id, lines, child.Errors.Result)

/// <summary>
/// Waits for the child to end by itself, with its standard input still open.
/// </summary>
/// <param name="limitSeconds">The longest wait for one line and for the exit.</param>
/// <param name="lines">The lines read so far.</param>
/// <param name="child">The child.</param>
/// <returns>How the child ended.</returns>
let dies limitSeconds lines child =
    match rest limitSeconds child with
    | Some more -> ending limitSeconds (lines @ more) child
    | None ->
        child.Process.Kill true
        child.Process.WaitForExit()
        Overran(child.Process.Id, lines, child.Errors.Result)

/// <summary>
/// Feeds the child its steps one at a time, each a submission and the name its answer is waited for under.
/// </summary>
/// <param name="limitSeconds">The longest wait for one line of the answer.</param>
/// <param name="steps">The submissions and the names to wait for.</param>
/// <param name="child">The child.</param>
/// <returns>The lines of all the answers, or why a step did not answer, with the lines so far.</returns>
let converse limitSeconds steps child =
    let step progress (text, name) =
        match progress with
        | Error _ -> progress
        | Ok lines ->
            submit text child

            match until name limitSeconds child with
            | Reached more -> Ok(lines @ more)
            | Ended more -> Error(Ended(lines @ more))
            | TimedOut more -> Error(TimedOut(lines @ more))

    List.fold step (Ok []) steps

/// <summary>
/// The text a failed test shows when a step of a conversation did not answer; the child is stopped by its process id.
/// </summary>
/// <param name="waited">How the step ended.</param>
/// <param name="child">The child.</param>
/// <returns>The lines and the error output.</returns>
let failure waited child =
    let id = child.Process.Id
    child.Process.Kill true
    child.Process.WaitForExit()

    match waited with
    | Reached lines -> $"the child {id} answered: {lines}"
    | Ended lines -> $"the child {id} ended before it answered: {lines}; errors {child.Errors.Result}"
    | TimedOut lines -> $"the child {id} did not answer in time: {lines}; errors {child.Errors.Result}"
