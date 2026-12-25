#r "nuget: Fonia, 1.0.0-beta.3"
#r "nuget: Fonia.Instruments, 1.0.0-beta.3"
#r "../tests/Fandango.Playing.Tests/bin/Release/net10.0/Fandango.Kernel.dll"
#r "../tests/Fandango.Playing.Tests/bin/Release/net10.0/Fandango.Reading.dll"
#r "../tests/Fandango.Playing.Tests/bin/Release/net10.0/Fandango.Written.dll"
#r "../tests/Fandango.Playing.Tests/bin/Release/net10.0/Fandango.Session.dll"
#r "../tests/Fandango.Playing.Tests/bin/Release/net10.0/Fandango.Playing.dll"

open Fonia
open Fonia.Music
open Fonia.Primitives
open Fandango
open Fandango.Session
open Fandango.Playing

/// <summary>
/// Prints a line the test reads: a marker, a name and a value on one line.
/// </summary>
/// <param name="name">What the line is about.</param>
/// <param name="value">What was found.</param>
let say name value =
    let text = (sprintf "%A" value).Replace("\n", " ")
    printfn "@@ %s %s" name (System.Text.RegularExpressions.Regex.Replace(text, @"\s+", " "))

let tone = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck

/// <summary>
/// How many commands the session in use has accepted.
/// </summary>
/// <returns>The number of moments of its take.</returns>
let moments () = (Home.current ()).Cell.Read().Take.Moments |> List.length
