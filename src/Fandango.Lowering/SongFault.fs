namespace Fandango

open Fonia
open Fonia.Wav
open Fandango.Kernel

/// <summary>
/// Why a song cannot be made, lowered, rendered or written: every case names what was refused.
/// </summary>
type SongFault =
    | InPart of PartFault
    | TempoNotAbove of given: float
    | NothingSounds
    | SongEndless
    | TimeBeyondFloat
    | NoPedalToPress
    | InstrumentNotSteered of instrument: string
    | InstrumentHeldTooLong of instrument: string * seconds: float
    | InstrumentPhraseTooLong of instrument: string * seconds: float
    | SpanRefused of KernelFault
    | NotCompiled of PhraseFault list
    | NotRendered of OfflineFault
    | NotRecorded of RecordingError
    | NotWritten of WavWriteError
    | PathEmpty
    | DirectoryMissing of path: string
    | PathTooLong of path: string
    | PathRefused of path: string * reason: string
    | NotAllowedHere of path: string
    | NotStored of path: string * reason: string
