namespace Fandango.Session

open System
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel

/// <summary>
/// One place of the band, named: what plays in it is held by the session, never by a name in a user's script.
/// </summary>
type Slot = private Slot of string

/// <summary>
/// Whether a place is let through to the sound or held back.
/// </summary>
type Gate =
    | Open
    | Muted

/// <summary>
/// Whether a place is singled out to be heard alone.
/// </summary>
type Spot =
    | InSpot
    | OutOfSpot

/// <summary>
/// What a place plays from a beat on: a part that can be played, or nothing.
/// </summary>
type Plan =
    | Plays of Part
    | Silent

/// <summary>
/// A value that holds from a beat on, until the next entry of its list takes over.
/// </summary>
type Entry<'a> =
    {
        /// The beat from which the value holds.
        From: Rational
        /// The value.
        Holds: 'a
    }

/// <summary>
/// A pace in beats a minute, finite and above nought.
/// </summary>
type Pace = private Pace of float

/// <summary>
/// Why the session refused a command: each case names what was wrong, and a refusal changes nothing.
/// </summary>
type Refusal =
    | SlotNameEmpty
    | PartFaulty of Slot * PartFault list
    | PartHasNothing of Slot
    | NothingPlaying of Slot
    | NothingToUndo of Slot
    | NothingToSwitch
    | PaceNotUsable of float
    | LevelNotUsable of float
    | PositionBelowZero of Rational
    | ClockRefused of TimeFault list
    | NoPaceGiven
    | BeatBeyondFloat of Rational

/// <summary>
/// What one place holds: what it plays from which beat, the plans it has had, and when it is let through and how loud.
/// </summary>
type Placement =
    {
        /// What the place plays, ascending in the beat; entries beyond the position are pending.
        Plans: Entry<Plan> list
        /// One plan for every gesture, newest first: what an undo brings back.
        Past: Plan list
        /// When the place is let through or muted.
        Gates: Entry<Gate> list
        /// The level of the place in decibels.
        Gains: Entry<float<dB>> list
    }

/// <summary>
/// What a player asks of the session. A command that holds a function is applied at once, so that only its result is kept.
/// </summary>
[<NoEquality; NoComparison>]
type Command =
    | Play of Slot * Part
    | Stop of Slot
    | Mute of Slot
    | Solo of Slot
    | Level of Slot * float<dB>
    | Change of Slot * (Part -> Part)
    | Once of Slot * (Part -> Part)
    | Undo of Slot
    | Retempo of float
    | Switch of (Slot * Part) list

/// <summary>
/// A command after it was applied and accepted: only data, every function replaced by the part it made.
/// </summary>
type Decision =
    | Played of Slot * Part
    | Changed of Slot * Part
    | Onced of Slot * Part
    | Stopped of Slot
    | Reverted of Slot
    | Gated of Slot
    | Spotlit of Slot
    | Levelled of Slot * float<dB>
    | Retimed of Pace
    | Committed of (Slot * Part) list

/// <summary>
/// One accepted command: when it was given, when it lands and what it decided.
/// </summary>
type Moment =
    {
        /// The beat the player read when giving the command.
        Given: Rational
        /// The beat at which the command takes effect.
        Lands: Rational
        /// What the command decided.
        Applied: Decision
    }

/// <summary>
/// Everything that was decided, newest first. It is data only, so that it can be kept, compared and replayed.
/// </summary>
type Take =
    {
        /// The accepted commands, the newest first.
        Moments: Moment list
    }

/// <summary>
/// The whole of what plays and what will play: a value, moved only by total functions.
/// </summary>
type Session =
    {
        /// The seed of the chance in the parts.
        Seed: Seed
        /// The pace from each beat on.
        Tempos: Entry<Pace> list
        /// What each place holds.
        Placements: Map<Slot, Placement>
        /// The places that are singled out, from each beat on.
        Soloing: Entry<Set<Slot>> list
        /// The beat up to which events have been handed on; nothing lands before it.
        Handed: Rational
        /// What was decided so far.
        Take: Take
    }

/// <summary>
/// What the player is told of a command.
/// </summary>
type Reply =
    | Landed of (Slot * Rational) list
    | Muting of Slot * Gate * lands: Rational
    | Spotting of Slot * Spot * lands: Rational
    | Levelling of Slot * float<dB> * lands: Rational
    | Retiming of Pace * lands: Rational
    | Declined of Refusal list

/// <summary>
/// One event that sounds: what is struck, in which place, at which beat and sample, for how long and how loud.
/// </summary>
type Sounding =
    {
        /// The place that plays it.
        Slot: Slot
        /// What is struck.
        Strike: Strike
        /// The beat at which it starts.
        Beat: Rational
        /// How long it lasts in beats, cut where its place stops being heard.
        Length: Rational
        /// The sample at which it starts.
        Sample: int64
        /// The level of its place at that beat.
        Gain: float<dB>
        /// What moves its controls, the innermost first, each with the beat it is counted from.
        Steerings: Steering list
        /// How it is played, the innermost first, each with the beat it is counted from.
        Manners: PlacedManner list
    }

/// <summary>
/// A stretch of the future handed on: the beats it covers and every event that starts in them.
/// </summary>
type Handover =
    {
        /// The first beat covered.
        Since: Rational
        /// The beat the stretch ends at, not covered.
        Until: Rational
        /// The events that start in the stretch.
        Events: Sounding list
    }

module Slot =

    /// <summary>
    /// A place of the band from its name.
    /// </summary>
    /// <param name="name">The name, which must have a letter or a digit in it.</param>
    /// <returns>The place, or the refusal of an empty name.</returns>
    /// <example><code>Slot.named "bass"</code></example>
    let named name =
        match String.IsNullOrWhiteSpace name with
        | true -> Error SlotNameEmpty
        | false -> Ok(Slot(name.Trim()))

    /// <summary>
    /// A place of the band from a name known to be good, for the band's own places.
    /// </summary>
    /// <param name="name">The name, which the caller knows has a letter in it.</param>
    /// <returns>The place.</returns>
    let internal known name = Slot name

    /// <summary>
    /// The name of a place, to match on.
    /// </summary>
    /// <param name="slot">The place.</param>
    /// <returns>Its name.</returns>
    let (|Named|) slot =
        let (Slot name) = slot
        name

module Pace =

    let initial = Pace 120.0

    /// <summary>
    /// A pace from beats a minute.
    /// </summary>
    /// <param name="bpm">The beats a minute, finite and above nought.</param>
    /// <returns>The pace, or the refusal.</returns>
    /// <example><code>Pace.make 120.0</code></example>
    let make bpm =
        match Double.IsFinite bpm && bpm > 0.0 with
        | true -> Ok(Pace bpm)
        | false -> Error(PaceNotUsable bpm)

    /// <summary>
    /// The beats a minute of a pace, to match on.
    /// </summary>
    /// <param name="pace">The pace.</param>
    /// <returns>The beats a minute.</returns>
    let (|Bpm|) pace =
        let (Pace bpm) = pace
        bpm

module Beat =

    /// <summary>
    /// Whether a beat is before another.
    /// </summary>
    /// <param name="first">The first beat.</param>
    /// <param name="second">The second beat.</param>
    /// <returns>True when the first is before the second.</returns>
    let below first second = Rational.compare first second < 0

    /// <summary>
    /// Whether a beat is not after another.
    /// </summary>
    /// <param name="first">The first beat.</param>
    /// <param name="second">The second beat.</param>
    /// <returns>True when the first is not after the second.</returns>
    let atMost first second = Rational.compare first second <= 0

    /// <summary>
    /// The later of two beats.
    /// </summary>
    /// <param name="first">The first beat.</param>
    /// <param name="second">The second beat.</param>
    /// <returns>The later one.</returns>
    let later first second =
        match below first second with
        | true -> second
        | false -> first

    /// <summary>
    /// The earlier of two beats.
    /// </summary>
    /// <param name="first">The first beat.</param>
    /// <param name="second">The second beat.</param>
    /// <returns>The earlier one.</returns>
    let earlier first second =
        match below second first with
        | true -> second
        | false -> first

    /// <summary>
    /// A beat from a whole number and a denominator above nought.
    /// </summary>
    /// <param name="numerator">The numerator.</param>
    /// <param name="denominator">The denominator, above nought.</param>
    /// <returns>The beat; nought when the denominator is not above nought, which the callers exclude.</returns>
    let ratio numerator denominator =
        Rational.make (Numerics.BigInteger(int64 numerator)) (Numerics.BigInteger(int64 denominator))
        |> Option.defaultValue Rational.zero

    /// <summary>
    /// The first multiple of a whole number of beats that is not before a beat.
    /// </summary>
    /// <param name="size">The whole number of beats, above nought.</param>
    /// <param name="beat">The beat, not below nought.</param>
    /// <returns>The multiple of the size at or after the beat.</returns>
    /// <example><code>Beat.ratio 11 2 |> Beat.ceilingTo 4I</code></example>
    let ceilingTo size beat =
        let (Rational.Fraction(numerator, denominator)) = beat
        let step = denominator * size
        Rational.ofInteger (size * ((numerator + step - 1I) / step))

module Gather =

    /// <summary>
    /// Every result of a list as one: all the values in order, or all the faults in order.
    /// </summary>
    /// <param name="results">The results, each with its faults as a list.</param>
    /// <returns>The values when every result is good, otherwise the faults of all the bad ones together.</returns>
    /// <example><code>[ Ok 1; Error [ "a" ]; Error [ "b" ] ] |> Gather.all</code></example>
    let all results =
        results
        |> List.fold
            (fun held next ->
                match held, next with
                | Ok values, Ok value -> Ok(values @ [ value ])
                | Error faults, Ok _ -> Error faults
                | Ok _, Error faults -> Error faults
                | Error faults, Error more -> Error(faults @ more))
            (Ok [])
