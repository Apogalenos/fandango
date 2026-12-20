namespace Fandango

open Fonia
open Fonia.Music
open Fandango.Kernel

/// <summary>
/// What a part strikes at one moment: a note played on a sound, or a hit on a sound.
/// </summary>
type Strike =
    | Sounded of Sound * Note
    | Struck of Sound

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
