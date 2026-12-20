namespace Fandango.Reading

module HitsReader =

    /// <summary>
    /// Reads a text of hits: steps separated by blanks, bars by a vertical bar; a step is a run of x (a hit) and dot (nothing) written together, which share the step equally.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>The bars of steps, each step its subdivisions, or every fault found in the whole text, in the order of the text.</returns>
    /// <example><code>". . . xxxx" |> HitsReader.read</code></example>
    let read text = Reading.over HitWord.read text
