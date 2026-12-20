namespace Fandango.Session

/// <summary>
/// Why a sink did not take a stretch of the future.
/// </summary>
type SinkFault = SinkRefused of reason: string

/// <summary>
/// Where the stretches of the future go: a function from a stretch to whether it was taken.
/// </summary>
type Sink =
    {
        /// Takes a stretch, or says why not.
        Send: Handover -> Result<unit, SinkFault>
    }

/// <summary>
/// How far the sound has been heard: a value in a test, the player's clock in play.
/// </summary>
type Heard =
    {
        /// The samples heard so far.
        Position: unit -> int64
    }

/// <summary>
/// The one place in which a live session is kept between two evaluations: a way to read it and a way to move it atomically. It is declared here and made by the binding.
/// </summary>
type Cell =
    {
        /// The session now.
        Read: unit -> Session
        /// Applies a total function to the session and keeps the result, whatever happened in between.
        Swap: (Session -> Session * Reply) -> Reply
    }

/// <summary>
/// Where lines for the player are printed.
/// </summary>
type Screen =
    {
        /// Prints one line.
        Print: string -> unit
    }
