namespace Fandango.Reading

module NotesReader =

    /// <summary>
    /// Reads a text of notes: steps separated by blanks, bars by a vertical bar; a step is a dot or a note spelled as Fonia spells it in small letters, then any marks.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>The bars of steps, or every fault found in the whole text, in the order of the text.</returns>
    /// <example><code>"a1! . c2 e2~" |> NotesReader.read</code></example>
    let read text = Reading.over NoteWord.read text
