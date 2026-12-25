namespace Fandango

open Fonia
open Fonia.Music
open Fandango.Kernel

/// <summary>
/// How hard a hit is struck: as written, or softly, as a ghost is.
/// </summary>
type Level =
    | Normal
    | Soft

/// <summary>
/// How a note is played on an instrument: as the instrument is set, or firmly, as an accent is.
/// </summary>
type Emphasis =
    | Even
    | Firm

/// <summary>
/// An instrument as a part of a value that can be compared: the same as another only when it is the very same instrument.
/// </summary>
[<CustomEquality; NoComparison>]
type Musician =
    internal
        {
            /// The instrument played.
            Plays: Instrument
        }

    /// <summary>
    /// Whether another value is the same instrument.
    /// </summary>
    /// <param name="other">The other value.</param>
    /// <returns>Whether both are the very same instrument.</returns>
    override this.Equals other =
        match other with
        | :? Musician as musician -> LanguagePrimitives.PhysicalEquality this.Plays musician.Plays
        | _ -> false

    /// <summary>
    /// The hash that goes with being the very same instrument.
    /// </summary>
    /// <returns>The hash.</returns>
    override this.GetHashCode() = LanguagePrimitives.PhysicalHash this.Plays

/// <summary>
/// What a part strikes at one moment: a note played on a sound, a hit on a sound at a level, a note played on an instrument, or a hit on an instrument at a level.
/// </summary>
type Strike =
    | Sounded of Sound * Note
    | Accented of Sound * Note
    | Struck of Sound * Level
    | Performed of Musician * Note * Emphasis
    | Beaten of Musician * Level

/// <summary>
/// What written notes are played on: a sound, or an instrument.
/// </summary>
type internal Performer =
    | OnSound of Sound
    | OnInstrument of Musician

/// <summary>
/// Why a part cannot be played: each case names the verb and the argument that was refused.
/// </summary>
type PartFault =
    | NoNotes of verb: string
    | BarsBelowOne of verb: string * given: int
    | HitsOutOfRange of hits: int * steps: int
    | NoStepToCountIn of verb: string
    | BeatsNotUsable of given: float
    | NothingToPlay of verb: string
    | Refused of verb: string * fault: KernelFault
    | BarNotInPart of verb: string * bar: int
    | NoBarsToOrder
    | GhostsNeedHits
    | NudgeOutOfRange of given: int
    | BeatsBelowOne of verb: string * given: int
    | Unreadable of verb: string * fault: Fandango.Reading.Fault * sentence: string
    | NothingToStrike of verb: string
    | MovementRefused of fault: FlowRefusal
    | PageEmpty of verb: string
    | RowsBelowOne of verb: string * given: int
    | InstrumentMissing of row: int * channel: int
    | VolumeWithoutNote of row: int * channel: int
    | EffectWithoutNote of row: int * channel: int
    | ArpOutOfRange of row: int * channel: int * semitones: int
    | SlideWithoutTarget of row: int * channel: int
    | VibratoNotUsable of row: int * channel: int * cents: float
    | ChannelNotInPage of channel: int
    | VolumeOutOfRange of given: float

module internal Strikes =

    let hitPitch = C1
