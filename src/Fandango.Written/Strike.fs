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
/// What a part strikes at one moment: a note played on a sound, or a hit on a sound at a level.
/// </summary>
type Strike =
    | Sounded of Sound * Note
    | Accented of Sound * Note
    | Struck of Sound * Level

/// <summary>
/// Why a part cannot be played: each case names the verb and the argument that was refused.
/// </summary>
type PartFault =
    | NoNotes of verb: string
    | BarsBelowOne of verb: string * given: int
    | HitsOutOfRange of hits: int * steps: int
    | NoStepToCountIn of verb: string
    | BeatsNotUsable of given: float
    | EndlessInOrder of position: int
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

module internal Strikes =

    let hitPitch = C1
