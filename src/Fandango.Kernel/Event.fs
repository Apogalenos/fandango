namespace Fandango.Kernel

open Fonia
open Fonia.Music

/// <summary>
/// One step taken into a pattern's data: into the child at an index, or into one round of something repeated.
/// </summary>
type PathStep =
    | Child of int
    | Round of int64

/// <summary>
/// What an event is, apart from when it sounds: where it sits in the data and where it starts inside its round. Chance is
/// chosen from it, so moving a pattern in time never changes which events are chosen.
/// </summary>
type Identity =
    {
        /// The steps taken in the data from the root to the leaf that made the event, outermost first.
        Path: PathStep list
        /// The beat at which the event starts inside its round, before anything moved it.
        Within: Rational
    }

/// <summary>
/// What a steering keeps to when a slip or a swing moves notes against the time: a note of its own, which it follows, or the time, where it stays.
/// </summary>
type Keeping =
    | ToItsNote
    | ToTheTime

/// <summary>
/// What steers a stretch of music, and the beat that stretch began at. The kernel moves the beat with the music and never reads the acts.
/// </summary>
type Steering =
    {
        /// The beat at which the steered music began, which is below nought when it began before what is heard.
        Origin: Rational
        /// The acts in order, each at its beats after the origin.
        Acts: (Rational * Act) list
        /// What it keeps to: its note when it was put on one note alone, otherwise the time.
        Keeping: Keeping
    }

/// <summary>
/// Something that happens in a stretch of time. Only an event whose part starts where its whole starts triggers a sound.
/// </summary>
type Event<'a> =
    {
        /// What happens.
        Value: 'a
        /// The whole stretch the event occupies, however it was asked for.
        Whole: Span
        /// The piece of the whole that lies inside the window asked.
        Part: Span
        /// Where the event sits in the data.
        Identity: Identity
        /// A shift of the onset, in exact milliseconds, zero unless the event was humanised.
        Nudge: Rational
        /// What steers the event, the innermost first.
        Steerings: Steering list
    }

/// <summary>
/// How far a pattern reaches in time.
/// </summary>
type Extent =
    | Empty
    | Finite of Length
    | Endless

/// <summary>
/// A choice that chance or groove makes over a pattern, each decided by the identity of an event and the seed, never by the window asked.
/// </summary>
type Choice<'a> =
    | Swing of Percent
    | Ghosts of ghost: 'a * Percent
    | ChanceAt of index: int * Percent
    | Mutate of Percent
    | Humanise of ms: int * Percent
