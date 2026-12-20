namespace Fandango.Reading

open Fonia.Music

/// <summary>
/// Where a step stands in a text, every number counted from one.
/// </summary>
type Place =
    {
        /// The bar the step is in.
        Bar: int
        /// The step in its bar.
        Step: int
        /// The character of the text where the step's token starts.
        Character: int
    }

/// <summary>
/// One step of a bar as it was read: where it stood, the token it was written as, and what it means.
/// </summary>
type ReadStep<'what> =
    {
        /// Where the token stood in the text.
        Place: Place
        /// The token as written.
        Token: string
        /// What the token means.
        Reading: 'what
    }

/// <summary>
/// One bar of a text as it was read: its number and its steps, which share the bar equally.
/// </summary>
type ReadBar<'what> =
    {
        /// The number of the bar, counted from one.
        Number: int
        /// The steps of the bar, in order; never none.
        Steps: ReadStep<'what> list
    }

/// <summary>
/// A note that sounds on a step.
/// </summary>
type SoundingNote =
    {
        /// The note, with every octave mark already applied.
        Note: Note
        /// Whether the note is accented.
        Accented: bool
        /// The number of further steps the note is held through.
        Held: int
    }

/// <summary>
/// What a step of a text of notes holds: nothing, or a note.
/// </summary>
type NoteStep =
    | Silent
    | Sounds of SoundingNote

/// <summary>
/// One subdivision of a step of a text of hits: a hit, or nothing.
/// </summary>
type Subdivision =
    | Hit
    | Gap

/// <summary>
/// A text of notes as it was read: bars of steps.
/// </summary>
type NotesText = ReadBar<NoteStep> list

/// <summary>
/// A text of hits as it was read: bars of steps, each step the subdivisions that share it equally.
/// </summary>
type HitsText = ReadBar<Subdivision list> list
