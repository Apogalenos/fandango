namespace Fandango.Host

open System
open System.ComponentModel
open System.Diagnostics
open System.IO

module Machine =

    let asked = "voices"

    /// <summary>
    /// How this program is started again: by itself, or by the runtime where that runs it.
    /// </summary>
    /// <param name="running">The full path of the program that runs now.</param>
    /// <param name="directory">The folder its assemblies are in.</param>
    /// <returns>What is started, and what it is told before anything else.</returns>
    /// <remarks>A published program brings its own runtime, and its assembly cannot be run by another.</remarks>
    /// <example><code>Machine.again "/opt/fandango/Fandango.Host" "/opt/fandango"</code></example>
    let again running directory =
        match Path.GetFileNameWithoutExtension(string running) with
        | "dotnet"
        | "testhost" -> "dotnet", [ Path.Combine(directory, "Fandango.Host.dll") ]
        | _ -> running, []

    /// <summary>
    /// Has another run of this program find how many voices this machine can sound in time.
    /// </summary>
    /// <returns>The number, or nothing when the run could not be started or said none. No thread waits for it.</returns>
    /// <remarks>The trial has a process of its own, since in one it shares memory and locks with what the person is waiting for: a song then loaded some seconds later, and the number came out far too low.</remarks>
    /// <example><code>Machine.measured () |> Async.RunSynchronously</code></example>
    let measured () =
        async {
            let program, before = AppContext.BaseDirectory |> again Environment.ProcessPath

            try
                use run =
                    ProcessStartInfo(program, before @ [ asked ], RedirectStandardOutput = true, UseShellExecute = false, CreateNoWindow = true)
                    |> Process.Start

                let! told = run.StandardOutput.ReadToEndAsync() |> Async.AwaitTask

                return
                    match told.Trim() |> Int32.TryParse with
                    | true, voices -> Some voices
                    | false, _ -> None
            with
            | :? Win32Exception
            | :? IOException -> return None
        }

    /// <summary>
    /// Finds how many voices this machine can sound in time, away from everything else.
    /// </summary>
    /// <param name="tell">Hears the number, once, or nothing when it could not be found. It is called from another thread.</param>
    /// <remarks>It returns at once.</remarks>
    /// <example><code>Machine.weighed (fun voices -> printfn $"{voices} voices")</code></example>
    let weighed tell =
        async {
            let! found = measured ()
            found |> Option.iter tell
        }
        |> Async.Start
