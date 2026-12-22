namespace Fandango

/// <summary>
/// The shapes a row of a tracker page can have: two to eight channels side by side, each a cell of note, instrument, volume and effect.
/// </summary>
/// <remarks>The name of the member is what the compiler shows when a cell has a value in the wrong column.</remarks>
type TrackerRow =

    /// <summary>
    /// A row of two channels as a list of cells.
    /// </summary>
    /// <param name="first">The cell of the first channel.</param>
    /// <param name="second">The cell of the second channel.</param>
    /// <returns>The cells in order.</returns>
    static member NoteInstrumentVolumeEffect((first, second): Cell * Cell) = [ first; second ]

    /// <summary>
    /// A row of three channels as a list of cells.
    /// </summary>
    /// <param name="first">The cell of the first channel.</param>
    /// <param name="second">The cell of the second channel.</param>
    /// <param name="third">The cell of the third channel.</param>
    /// <returns>The cells in order.</returns>
    static member NoteInstrumentVolumeEffect((first, second, third): Cell * Cell * Cell) = [ first; second; third ]

    /// <summary>
    /// A row of four channels as a list of cells.
    /// </summary>
    /// <param name="first">The cell of the first channel.</param>
    /// <param name="second">The cell of the second channel.</param>
    /// <param name="third">The cell of the third channel.</param>
    /// <param name="fourth">The cell of the fourth channel.</param>
    /// <returns>The cells in order.</returns>
    static member NoteInstrumentVolumeEffect((first, second, third, fourth): Cell * Cell * Cell * Cell) = [ first; second; third; fourth ]

    /// <summary>
    /// A row of five channels as a list of cells.
    /// </summary>
    /// <param name="first">The cell of the first channel.</param>
    /// <param name="second">The cell of the second channel.</param>
    /// <param name="third">The cell of the third channel.</param>
    /// <param name="fourth">The cell of the fourth channel.</param>
    /// <param name="fifth">The cell of the fifth channel.</param>
    /// <returns>The cells in order.</returns>
    static member NoteInstrumentVolumeEffect((first, second, third, fourth, fifth): Cell * Cell * Cell * Cell * Cell) = [ first; second; third; fourth; fifth ]

    /// <summary>
    /// A row of six channels as a list of cells.
    /// </summary>
    /// <param name="first">The cell of the first channel.</param>
    /// <param name="second">The cell of the second channel.</param>
    /// <param name="third">The cell of the third channel.</param>
    /// <param name="fourth">The cell of the fourth channel.</param>
    /// <param name="fifth">The cell of the fifth channel.</param>
    /// <param name="sixth">The cell of the sixth channel.</param>
    /// <returns>The cells in order.</returns>
    static member NoteInstrumentVolumeEffect((first, second, third, fourth, fifth, sixth): Cell * Cell * Cell * Cell * Cell * Cell) = [ first; second; third; fourth; fifth; sixth ]

    /// <summary>
    /// A row of seven channels as a list of cells.
    /// </summary>
    /// <param name="first">The cell of the first channel.</param>
    /// <param name="second">The cell of the second channel.</param>
    /// <param name="third">The cell of the third channel.</param>
    /// <param name="fourth">The cell of the fourth channel.</param>
    /// <param name="fifth">The cell of the fifth channel.</param>
    /// <param name="sixth">The cell of the sixth channel.</param>
    /// <param name="seventh">The cell of the seventh channel.</param>
    /// <returns>The cells in order.</returns>
    static member NoteInstrumentVolumeEffect((first, second, third, fourth, fifth, sixth, seventh): Cell * Cell * Cell * Cell * Cell * Cell * Cell) = [ first; second; third; fourth; fifth; sixth; seventh ]

    /// <summary>
    /// A row of eight channels as a list of cells.
    /// </summary>
    /// <param name="first">The cell of the first channel.</param>
    /// <param name="second">The cell of the second channel.</param>
    /// <param name="third">The cell of the third channel.</param>
    /// <param name="fourth">The cell of the fourth channel.</param>
    /// <param name="fifth">The cell of the fifth channel.</param>
    /// <param name="sixth">The cell of the sixth channel.</param>
    /// <param name="seventh">The cell of the seventh channel.</param>
    /// <param name="eighth">The cell of the eighth channel.</param>
    /// <returns>The cells in order.</returns>
    static member NoteInstrumentVolumeEffect((first, second, third, fourth, fifth, sixth, seventh, eighth): Cell * Cell * Cell * Cell * Cell * Cell * Cell * Cell) = [ first; second; third; fourth; fifth; sixth; seventh; eighth ]
