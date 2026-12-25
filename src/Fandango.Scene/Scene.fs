namespace Fandango.Scene

open Fonia
open Fonia.Music
open Fonia.Place
open Fandango.Kernel
open Fandango.Session

/// <summary>
/// A level as the session wrote it, until a player is heard.
/// </summary>
type Reading =
    | Written of float<dB>
    | Heard of written: float<dB> * peak: float<dB>

/// <summary>
/// One place of the band at the beat of the scene.
/// </summary>
type Column =
    {
        /// The name of the place.
        Name: string
        /// Whether the place is heard at the beat.
        Sounding: bool
        /// The level of the place. Written, until a player is heard.
        Level: Reading
        /// The notes sounding in the place. Empty until a span is asked.
        Notes: string list
    }

/// <summary>
/// Where a channel sits, or that it has no bearing.
/// </summary>
type Where =
    | At of right: float * front: float * lift: float
    | Low
    | Unstated

/// <summary>
/// One channel of the layout, in the device's order.
/// </summary>
type Mark =
    {
        /// The channel's index in the device's order, from nought.
        Channel: int
        /// Where the channel sits.
        Where: Where
    }

/// <summary>
/// One sounding part, in the listener's axes.
/// </summary>
type Point =
    {
        /// The name of the place.
        Name: string
        /// The share to the right of the listener.
        Right: float
        /// The share in front of the listener.
        Front: float
        /// The share above the listener.
        Lift: float
        /// The level of the place.
        Level: Reading
        /// The places the part has been, oldest first. Empty until a part has a path.
        Trail: (float * float) list
        /// Whether the part has no place of its own, and so sits with the listener.
        Unplaced: bool
    }

/// <summary>
/// What the session shows at one beat.
/// </summary>
type Scene =
    {
        /// The beat the scene was read at.
        Beat: Rational
        /// The bar of that beat, the first bar being one.
        Bar: int
        /// The places of the band, in name order.
        Columns: Column list
        /// The channels of the layout, in the device's order.
        Marks: Mark list
        /// The sounding parts. Each sits with the listener until it has a place.
        Points: Point list
        /// Whether the layout is headphones.
        Headphones: bool
    }

module Scene =

    /// <summary>
    /// The bar of a beat, the first bar being one.
    /// </summary>
    /// <param name="beat">The beat.</param>
    /// <returns>The bar.</returns>
    let private barAt beat =
        let (Rational.Fraction(beatNumerator, beatDenominator)) = beat
        let (Rational.Fraction(barNumerator, barDenominator)) = Time.beatsPerBar
        let quotient = (beatNumerator * barDenominator) / (beatDenominator * barNumerator)
        let remainder = (beatNumerator * barDenominator) % (beatDenominator * barNumerator)

        let whole =
            match remainder < 0I with
            | true -> quotient - 1I
            | false -> quotient

        int whole + 1

    /// <summary>
    /// Whether a place is heard at a beat: it plays, it is open, and it is singled out when any place is.
    /// </summary>
    /// <param name="beat">The beat.</param>
    /// <param name="slot">The place.</param>
    /// <param name="placement">What the place holds.</param>
    /// <param name="session">The session.</param>
    /// <returns>Whether the place is heard.</returns>
    let private heard beat slot placement session =
        let singled = Soloing.at beat session.Soloing

        match Placement.planAt beat placement, Placement.gateAt beat placement with
        | Plays _, Open when Set.isEmpty singled || Set.contains slot singled -> true
        | Plays _, Open
        | Plays _, Muted
        | Silent, Open
        | Silent, Muted -> false

    /// <summary>
    /// One channel as a mark.
    /// </summary>
    /// <param name="index">The channel's index, from nought.</param>
    /// <param name="channel">The channel.</param>
    /// <returns>The mark.</returns>
    let private mark index channel =
        let where =
            match channel with
            | Loudspeaker (Bearing.Shares(right, front, lift)) -> At(right, front, lift)
            | LowFrequency -> Low
            | NoStatedPlace -> Unstated

        { Channel = index; Where = where }

    /// <summary>
    /// The marks of a layout. Headphones have none.
    /// </summary>
    /// <param name="layout">The layout.</param>
    /// <returns>The marks, in the device's order.</returns>
    let private marksOf layout =
        match layout with
        | Headphones -> []
        | Loudspeakers (Arrangement.Channels channels) -> List.mapi mark channels

    /// <summary>
    /// The scene of a session at the beat it has handed, over a layout.
    /// </summary>
    /// <param name="layout">The layout the device reported.</param>
    /// <param name="session">The session.</param>
    /// <returns>The scene. A sounding part with no place sits at the listener, and the point says so. Every level is written.</returns>
    /// <example><code>Session.empty (Seed 0UL) |> Scene.at Headphones</code></example>
    let at layout session =
        let beat = session.Handed

        let columns =
            session.Placements
            |> Map.toList
            |> List.map (fun (slot, placement) ->
                let (Slot.Named name) = slot

                { Name = name
                  Sounding = heard beat slot placement session
                  Level = Written(Placement.gainAt beat placement)
                  Notes = [] })

        let points =
            columns
            |> List.filter _.Sounding
            |> List.map (fun column ->
                { Name = column.Name
                  Right = 0.0
                  Front = 0.0
                  Lift = 0.0
                  Level = column.Level
                  Trail = []
                  Unplaced = true })

        { Beat = beat
          Bar = barAt beat
          Columns = columns
          Marks = marksOf layout
          Points = points
          Headphones =
            match layout with
            | Headphones -> true
            | Loudspeakers _ -> false }
