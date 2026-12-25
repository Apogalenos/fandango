namespace Fandango.Host

open System
open System.Collections.Generic
open System.Diagnostics
open FSharp.Compiler.Interactive.Shell

module Compiler =

    let asked = "session"

    let private told =
        [| "fandango"; "--nologo"; "--quiet"; "--gui-"; "--readline-"; "--usesdkrefs-" |]

    /// <summary>
    /// Evaluates what it is sent on its input until that ends, as F# Interactive does, with the F# compiler this program carries.
    /// </summary>
    /// <returns>The process code.</returns>
    /// <remarks>Nothing of .NET has to be installed, and what is installed is not used: scripts are compiled against the runtime the program brings.</remarks>
    /// <example><code>Compiler.session ()</code></example>
    let session () =
        use evaluating =
            FsiEvaluationSession.Create(FsiEvaluationSession.GetDefaultConfiguration(), told, Console.In, Console.Out, Console.Error)

        evaluating.Run()
        0

    /// <summary>
    /// How another run of this program is started that evaluates what it is sent.
    /// </summary>
    /// <param name="directory">The folder the program is running from.</param>
    /// <returns>What to start. Its input, output and error output are for whoever starts it.</returns>
    /// <remarks>It collects its memory as a server does, as F# Interactive itself does: songs load some seconds sooner.</remarks>
    /// <example><code>AppContext.BaseDirectory |> Compiler.started |> Process.Start</code></example>
    let started directory =
        let program, before = directory |> Machine.again Environment.ProcessPath

        let info =
            ProcessStartInfo(
                program,
                before @ [ asked ],
                WorkingDirectory = Submit.root directory,
                RedirectStandardInput = true,
                RedirectStandardOutput = true,
                RedirectStandardError = true,
                UseShellExecute = false,
                CreateNoWindow = true
            )

        info.Environment.TryAdd("DOTNET_gcServer", "1") |> ignore
        info
