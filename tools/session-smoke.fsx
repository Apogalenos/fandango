#r "nuget: Fonia, 1.0.0-alpha.1"

open System
open Fonia.Engine
open Fonia
open Fonia.Music
open Fonia.Output
open Fonia.Device
open Fonia.Place
open Fonia.Primitives

/// <summary>
/// Prints a line the test reads: a marker, a name and a value.
/// </summary>
/// <param name="name">What the line is about.</param>
/// <param name="value">What was found.</param>
let say name value = printfn $"@@ {name} %A{value}"

let tone = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck

let compiled =
    Phrase.note tone A4 1.0<beat>
    |> Phrase.tempo 120.0<bpm>
    |> Score.compile 48000<Hz>
    |> Result.defaultWith (fun faults -> failwith $"compile: {faults}")

/// <summary>
/// The engine of the one-note piece with its events entered, and the number of samples of the piece and its tail.
/// </summary>
/// <returns>The engine and the length.</returns>
let prepared () =
    Score.prepare 0.5<s> compiled
    |> Result.defaultWith (fun fault -> failwith $"prepare: {fault}")
    |> fun (engine, length, _) -> engine, length

/// <summary>
/// The settings of a player of one channel.
/// </summary>
/// <param name="ring">The frames of the ring between the render thread and the device.</param>
/// <returns>The settings.</returns>
let monoSettings ring =
    StandardLayout.mono
    |> Result.defaultWith (fun fault -> failwith $"layout: {fault}")
    |> fun layout -> Player.settings layout ring 512

/// <summary>
/// Starts a player with the piece's engine on a device the running system offers; with FONIA_DEVICE set it is simulated.
/// </summary>
/// <returns>The player.</returns>
let startedPlayer () =
    let opened =
        (Backends.forThisSystem 1.0f).Open(Request.automatic 7UL)
        |> Result.defaultWith (fun fault -> failwith $"open: {fault}")

    Player.start (monoSettings 4096) (LateStage.identity ()) (fst (prepared ())) opened.Playing
    |> Result.defaultWith (fun fault -> failwith $"start: {fault}")

/// <summary>
/// An event to start a second instance of the piece's only definition, scheduled at a sample.
/// </summary>
/// <param name="sample">The sample the event is for.</param>
/// <returns>The scheduled event.</returns>
let secondStart sample =
    { At = sample * 1L<sample>
      Sequence = 99L
      Event = Fonia.Engine.Score.start 1 2 [] }

/// <summary>
/// Waits, polling a condition, for at most a number of attempts of twenty milliseconds each.
/// </summary>
/// <param name="attempts">How many times the condition may be asked.</param>
/// <param name="ready">The condition.</param>
/// <returns>True when the condition became true, false when the attempts ran out.</returns>
let rec waited attempts ready =
    match ready (), attempts with
    | true, _ -> true
    | false, 0 -> false
    | false, _ ->
        Threading.Thread.Sleep 20
        waited (attempts - 1) ready

/// <summary>
/// Plays the piece on a simulated device of one channel that asks for just enough blocks, and takes what the device was handed.
/// </summary>
/// <returns>Whether the device asked every block, the result of stopping the player, the length of the piece in samples and the samples the source gave the device, in the order they came, without the silence the device was handed when the source had nothing.</returns>
let receivedFromDevice () =
    let engine, length = prepared ()
    let blocks = List.replicate ((length + 511) / 512) 512

    let script =
        { Offer =
            { RatesOffered = OnlyRate 48000
              NaturalRate = 48000
              ChannelsOffered = 1
              NaturalChannels = 1
              EncodingsOffered = [ FloatingPoint32 ]
              NaturalEncoding = FloatingPoint32 }
          Blocks = blocks
          Driving = OnOwnThread
          Presence = Stays
          Acceptance = AcceptsFormat }

    let simulation =
        SimulatedDevice.create script (Request.automatic 7UL)
        |> Result.defaultWith (fun fault -> failwith $"simulated device: {fault}")

    let player =
        Player.start (monoSettings 65536) (LateStage.identity ()) engine simulation.Device
        |> Result.defaultWith (fun fault -> failwith $"start: {fault}")

    let finished = waited 500 (fun () -> List.length (simulation.Heard()).BlocksAsked = List.length blocks)
    let stopped = Player.stop player |> Result.map ignore
    let heard = simulation.Heard()
    let samples = Array.init (Array.length heard.HeardBytes / 4) (fun at -> BitConverter.ToSingle(heard.HeardBytes, 4 * at))
    let starts = List.scan (+) 0 heard.BlocksAsked

    let received =
        List.zip (List.truncate (List.length heard.BlocksAsked) starts) heard.FramesProvided
        |> List.collect (fun (start, given) -> [ for at in start .. start + given - 1 -> samples[at] ])
        |> Array.ofList

    finished, stopped, length, received

/// <summary>
/// The samples of the piece rendered offline with the same tail.
/// </summary>
/// <returns>The samples.</returns>
let renderedOffline () =
    Score.render 0.5<s> compiled
    |> Result.defaultWith (fun fault -> failwith $"render: {fault}")

/// <summary>
/// The sequence numbers of the events a player has applied, taken from its journal, waiting until the one asked for is among them.
/// </summary>
/// <param name="attempts">How many times the journal may be taken, twenty milliseconds apart.</param>
/// <param name="sequence">The sequence number to wait for.</param>
/// <param name="player">The player.</param>
/// <returns>The sequence numbers of everything applied since the journal was last taken, in the order applied.</returns>
let rec appliedSequences attempts sequence player =
    let now = Player.takeJournal player |> Journal.applied |> List.map _.Sequence

    match List.contains sequence now, attempts with
    | true, _
    | _, 0 -> now
    | false, _ ->
        Threading.Thread.Sleep 20
        now @ appliedSequences (attempts - 1) sequence player

/// <summary>
/// Runs work on a thread of the pool and turns the one failure it names into a value.
/// </summary>
/// <param name="work">The work, which may fail with an invalid operation.</param>
/// <returns>A task of the work's result, or of the failure's message.</returns>
let inBackground work =
    Threading.Tasks.Task.Run(fun () ->
        try
            Ok(work ())
        with :? InvalidOperationException as fault ->
            Error fault.Message)
