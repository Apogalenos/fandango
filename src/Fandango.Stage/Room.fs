namespace Fandango.Stage

open System
open Fonia
open Fonia.Device
open Fonia.Engine
open Fonia.Output
open Fonia.Place

/// <summary>
/// A device open for sound, with the loudspeakers it has.
/// </summary>
type Room =
    {
        /// The device, whose channels are measured.
        Device: IDevice
        /// Where its loudspeakers stand.
        Layout: Layout
        /// How many of its channels are loudspeakers with a place.
        Loudspeakers: int
        /// How loud each channel is.
        Levels: unit -> OutputLevels
        /// Lets the device go.
        Free: unit -> unit
    }

module Room =

    /// <summary>
    /// Where the loudspeakers of a device stand when the system does not say.
    /// </summary>
    /// <param name="channels">The channels of the device.</param>
    /// <returns>The layout, or what Fonia refuses.</returns>
    /// <remarks>Two loudspeakers are taken to stand at the two sides, whatever their angle, so that what goes round the listener reaches each of them alone. Of a number of channels no standard layout has, the first two sound.</remarks>
    /// <example><code>Room.assumed 8</code></example>
    let assumed channels =
        let side azimuth = LoudspeakerAt(azimuth, 0.0<degree>)

        match channels with
        | 1 -> StandardLayout.mono
        | 4 -> StandardLayout.quadraphonic
        | 6 -> StandardLayout.fivePointOne
        | 8 -> StandardLayout.sevenPointOneCoreAudio
        | _ -> [ side 90.0<degree>; side -90.0<degree> ] @ List.replicate (channels - 2) PlaceNotStated |> Layout.ofDegrees

    /// <summary>
    /// How many channels of a layout are loudspeakers with a place.
    /// </summary>
    /// <param name="layout">The layout.</param>
    /// <returns>The number.</returns>
    /// <example><code>StandardLayout.fivePointOne |> Result.map Room.standing</code></example>
    let standing layout =
        match layout with
        | Headphones -> 0
        | Loudspeakers(Arrangement.Channels channels) ->
            channels
            |> List.filter (fun channel ->
                match channel with
                | Loudspeaker _ -> true
                | LowFrequency
                | NoStatedPlace -> false)
            |> List.length

    /// <summary>
    /// A device opened, with the channels and the rate the system grants.
    /// </summary>
    /// <param name="backend">How the device is opened.</param>
    /// <returns>The room, or the fault in words.</returns>
    /// <remarks>The system is handed as much sound ahead as Fonia's own playing hands it, so that it plays on while the program is held up for a moment.</remarks>
    /// <example><code>Backends.placedForThisSystem () |> Room.entered</code></example>
    let entered backend =
        backend.OpenPlaced { Request.automatic 7UL with AskedAhead = AheadOf PlaySettings.standard.AheadSeconds }
        |> Result.mapError string
        |> Result.bind (fun opened ->
            match opened.Stated |> Option.map Ok |> Option.defaultWith (fun () -> assumed opened.Channels.Granted.GrantedChannels) with
            | Error fault ->
                opened.Free()
                Error(string fault)
            | Ok layout ->
                let device, levels = Metering.observed opened.Channels

                Ok
                    { Device = device
                      Layout = layout
                      Loudspeakers = standing layout
                      Levels = levels
                      Free = opened.Free })

    /// <summary>
    /// The listener, who stands still in the middle and looks ahead.
    /// </summary>
    /// <param name="rate">The samples a second.</param>
    /// <returns>The settings, or the fault in words.</returns>
    let private listener rate =
        TrackerClock.create "fandango-samples" (int64 rate)
        |> Result.mapError string
        |> Result.bind (fun clock ->
            ClockAnchor.create 0L 0L
            |> Result.bind (fun first -> ClockAnchor.create (int64 rate) (int64 rate) |> Result.map (fun second -> [ first; second ]))
            |> Result.mapError string
            |> Result.map (fun anchors ->
                { ListenerClock = clock
                  ListenerSpan = MapSpan.standard
                  ListenerHorizonSeconds = 0.05
                  ListenerPoses =
                    [ { SamplePose = Pose.upright (Point.saturated 0.0 0.0 0.0)
                        SampleClock = clock
                        SampleTicks = 0L
                        SampleKind = Measured
                        SampleLinear = None
                        SampleAngular = None } ]
                  ListenerAnchors = anchors
                  ListenerKeep = 64
                  ListenerKeepVersions = 1024
                  ListenerRecord = 1024 }))

    /// <summary>
    /// How sound grows fainter with its distance.
    /// </summary>
    /// <returns>The model, or the fault in words.</returns>
    let private fading () =
        InverseAttenuation.create 1.0f<metre> 1.0f |> Result.mapError string |> Result.map InverseModel

    /// <summary>
    /// What places the voices on loudspeakers, as the player of a room does it, for a listener who stands still.
    /// </summary>
    /// <param name="rate">The samples a second.</param>
    /// <param name="lasting">How many samples are to be placed.</param>
    /// <param name="layout">Where the loudspeakers stand.</param>
    /// <returns>Where the listener is all that time, and the renderer before its first block. The fault in words, when Fonia refuses, or for headphones, which have no loudspeakers.</returns>
    /// <example><code>Room.assumed 8 |> Result.mapError string |> Result.bind (Room.placed 48000 65536L)</code></example>
    let placed rate lasting layout =
        match layout with
        | Headphones -> Error "Headphones have no loudspeakers."
        | Loudspeakers arrangement ->
            listener rate
            |> Result.bind (fun listening ->
                ClockMap.fromAnchors listening.ListenerClock listening.ListenerSpan listening.ListenerAnchors
                |> Result.mapError string
                |> Result.bind (fun map ->
                    PoseHistory.create listening.ListenerClock listening.ListenerPoses
                    |> Result.mapError string
                    |> Result.bind (fun history -> Trajectory.over Horizon.standard map history 0L lasting |> Result.mapError string)))
            |> Result.bind (fun trajectory -> fading () |> Result.map (fun model -> trajectory, SpeakerRenderer.start model arrangement))

    /// <summary>
    /// A player started in a room.
    /// </summary>
    /// <param name="admissible">How many sounds may be added while it plays.</param>
    /// <param name="engine">The engine with its first events. It delivers each placed voice by itself.</param>
    /// <param name="room">The room.</param>
    /// <returns>The player, or the fault in words.</returns>
    /// <remarks>It keeps thirty-two blocks ready beside what the system holds, two thirds of a second at 48 kHz, for a change is prepared beside it.</remarks>
    /// <example><code>room |> Room.played 65536 engine</code></example>
    let played admissible engine room =
        let settings = PlaySettings.standard
        let rate = room.Device.Granted.GrantedRate

        fading ()
        |> Result.bind (fun model -> Player.standardHead (float rate) model |> Result.mapError string |> Result.map (fun head -> model, head))
        |> Result.bind (fun (model, head) ->
            listener rate
            |> Result.bind (fun listening ->
                Player.startPlaced
                    { PlacedLayout = room.Layout
                      QueueBlocks = 32
                      PlacedLargest = settings.LargestBlock
                      TurnBlocks = 8
                      PlacedModel = model
                      PlacedHead = head
                      PlacedListener = listening
                      PlacedAdmissible = admissible }
                    engine
                    room.Device
                |> Result.mapError string))
