namespace Fandango.Host

open System
open Fonia
open Fonia.Device
open Fonia.Output
open Fonia.Place
open Fandango.Scene

module Loudspeakers =

    /// <summary>
    /// The places of a number of channels, as the standard layout of that number has them.
    /// </summary>
    /// <param name="count">The number.</param>
    /// <returns>The marks. A channel no standard layout places is kept, without a place.</returns>
    /// <example><code>Loudspeakers.placed 6</code></example>
    let placed count =
        let layout =
            match count with
            | 1 -> StandardLayout.mono |> Result.toOption
            | 2 -> StandardLayout.stereo |> Result.toOption
            | 4 -> StandardLayout.quadraphonic |> Result.toOption
            | 6 -> StandardLayout.fivePointOne |> Result.toOption
            | 8 when OperatingSystem.IsWindows() -> StandardLayout.sevenPointOneWindows |> Result.toOption
            | 8 -> StandardLayout.sevenPointOneCoreAudio |> Result.toOption
            | 12 -> StandardLayout.sevenPointOneFour |> Result.toOption
            | _ -> None

        match layout with
        | Some known -> (Fandango.Session.Session.empty (Fandango.Kernel.Seed 0UL) |> Scene.at known).Marks
        | None -> List.init (max 0 count) (fun channel -> { Channel = channel; Where = Unstated })

    let none =
        { Channels = []
          Rate = 0
          Bits = 0
          Floating = false
          Speed = 0L
          Device = ""
          Hardware = "" }

    /// <summary>
    /// The chip behind an output, or how the output is connected when the system does not say which chip it has.
    /// </summary>
    /// <param name="description">What Fonia tells of the output.</param>
    /// <returns>The words. Empty, when neither is stated.</returns>
    let private chip description =
        match description.Chip, description.Connection with
        | ChipNamed(maker, model), _ -> $"{maker} {model}"
        | ChipNumbered(maker, number), _ -> $"Chip {maker:X4}:{number:X4}"
        | ChipNotStated, Usb -> "USB"
        | ChipNotStated, DisplayPort -> "DisplayPort"
        | ChipNotStated, Hdmi -> "HDMI"
        | ChipNotStated, Bluetooth -> "Bluetooth"
        | ChipNotStated, AirPlay -> "AirPlay"
        | ChipNotStated, Thunderbolt -> "Thunderbolt"
        | ChipNotStated, Pci -> "PCI"
        | ChipNotStated, (BuiltIn | Virtual | Aggregate | OtherConnection _ | ConnectionNotStated) -> ""

    /// <summary>
    /// The output as the board shows it.
    /// </summary>
    /// <param name="description">What Fonia tells of the output.</param>
    /// <returns>
    /// The output, with the hardware's own format, or the one a program is given when the hardware's is not stated.
    /// </returns>
    /// <example><code>Fonia.Output.describe () |> Result.map Loudspeakers.described</code></example>
    let described description =
        let given = description.Program

        let bits, floating =
            match description.HardwareSamples, given |> Option.map _.ProgramSamples with
            | WholeSamples bits, _
            | SampleFormatNotStated, Some(WholeSamples bits) -> bits, false
            | FloatingSamples bits, _
            | SampleFormatNotStated, Some(FloatingSamples bits) -> bits, true
            | SampleFormatNotStated, (Some SampleFormatNotStated | None) -> 0, false

        { Channels = given |> Option.map _.ProgramChannels |> Option.orElse description.HardwareChannels |> Option.defaultValue 0 |> placed
          Rate = description.Frequency |> Option.orElse (given |> Option.map _.ProgramFrequency) |> Option.map int |> Option.defaultValue 0
          Bits = bits
          Floating = floating
          Speed = description |> OutputDescription.bitRate |> Option.defaultValue 0L
          Device = description.DeviceName |> Option.defaultValue ""
          Hardware = chip description }

    /// <summary>
    /// Tells the default output of this system now, and again each time it changes.
    /// </summary>
    /// <param name="tell">Hears what the output is. It is called from another thread.</param>
    /// <returns>What stops the telling.</returns>
    /// <remarks>Nothing is opened and nothing is heard. Where changes cannot be followed, the output is told once.</remarks>
    /// <example><code>let stop = Loudspeakers.ofThisSystem (fun output -> printfn $"{Board.format output}")</code></example>
    let ofThisSystem tell =
        let known = Result.map described >> Result.defaultValue none

        let following =
            Threading.Tasks.Task.Run(fun () ->
                Fonia.Output.describe () |> known |> tell
                Fonia.Output.follow (known >> tell))

        fun () -> following.Result |> Result.iter (fun stop -> stop ())
