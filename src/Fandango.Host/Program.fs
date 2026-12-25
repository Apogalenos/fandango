namespace Fandango.Host

open System
open System.Runtime.InteropServices
open Avalonia

module Program =

    [<DllImport "kernel32">]
    extern bool private AllocConsole()

    /// <summary>
    /// Runs the text version. Windows gives a program with windows no terminal, so there it opens one first.
    /// </summary>
    /// <returns>The process code.</returns>
    let private written () =
        match OperatingSystem.IsWindows() with
        | true -> AllocConsole() |> ignore
        | false -> ()

        TextDesk.run ()

    /// <summary>
    /// Starts the window, in the Fluent theme.
    /// </summary>
    /// <param name="arguments">The arguments Avalonia reads.</param>
    /// <returns>The process code Avalonia returns.</returns>
    let private windowed arguments =
        Environment.SetEnvironmentVariable("AVALONIA_TELEMETRY_OPTOUT", "1")

        AppBuilder
            .Configure<DeskApp>()
            .UsePlatformDetect()
            .StartWithClassicDesktopLifetime(arguments)

    /// <summary>
    /// Starts the window, or the text version when the first argument is <c>text</c>. This program itself starts it with <c>voices</c>, which prints how many voices this machine can sound and ends, and with <c>session</c>, which compiles and sounds the songs.
    /// </summary>
    /// <param name="arguments">The word <c>text</c>, <c>voices</c> or <c>session</c>, or the arguments Avalonia reads.</param>
    /// <returns>The process code.</returns>
    /// <remarks>
    /// The telemetry opt-out is set before Avalonia builds the program. The text version loads nothing of Avalonia.
    /// </remarks>
    /// <example><code>Program.main [| |]</code></example>
    [<EntryPoint>]
    let main arguments =
        match List.ofArray arguments with
        | "text" :: _ -> written ()
        | asked :: _ when asked = Machine.asked ->
            Fandango.Stage.Stage.possible () |> Option.iter (fun voices -> Console.Out.WriteLine $"{voices}")
            0
        | asked :: _ when asked = Compiler.asked -> Compiler.session ()
        | _ -> windowed arguments
