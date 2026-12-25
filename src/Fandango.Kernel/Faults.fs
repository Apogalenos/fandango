namespace Fandango.Kernel

/// <summary>
/// Why the kernel refused to make a value: each case names one broken rule of the value asked for.
/// </summary>
type KernelFault =
    | LengthNotAboveZero
    | CountBelowOne of given: int
    | PercentOutOfRange of given: int
    | SpanBackwards
    | BeyondExactFloat
    | ShiftBeforeZero
    | EndlessPattern
    | NoLength
    | ExcerptBeyond
    | EveryNotAboveZero
    | NoCycleHere
    | StepBelowOne of given: int
    | NudgeBelowZero of given: int
    | NoVoiceThere of given: int
