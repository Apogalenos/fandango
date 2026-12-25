namespace Fandango

open Fonia.Music
open Fandango.Kernel
open Fandango.Reading

/// <summary>
/// A note as a figure plays it: as written, or accented.
/// </summary>
type internal Voice =
    | Plain of Note
    | Stressed of Note

/// <summary>
/// One stretch of a figure: the notes struck together that take a slot of the figure, each sounding for its reach, which is the slot or longer when the note is held, or a length of silence.
/// </summary>
type internal Bit =
    | Heard of (Voice * Length) list * slot: Length
    | Pause of Length

/// <summary>
/// A figure: notes and rests one after another that a part repeats, or every fault found in making it. A figure is a value, equal to another figure made the same way.
/// </summary>
type Figure = private Figure of Result<Bit list, PartFault list>

module internal Figure =

    /// <summary>
    /// A figure that can be played.
    /// </summary>
    /// <param name="bits">Its notes and rests in order.</param>
    /// <returns>The figure.</returns>
    let made bits = Figure(Ok bits)

    /// <summary>
    /// A figure that cannot be played.
    /// </summary>
    /// <param name="faults">Every fault found.</param>
    /// <returns>The figure.</returns>
    let failed faults = Figure(Error faults)

    /// <summary>
    /// Tells a figure that can be played from one that has faults.
    /// </summary>
    /// <param name="figure">The figure.</param>
    /// <returns>Its notes and rests, or every fault it carries.</returns>
    let (|Playable|Faulty|) figure =
        let (Figure outcome) = figure

        match outcome with
        | Ok bits -> Playable bits
        | Error faults -> Faulty faults

    /// <summary>
    /// Notes sharing a stretch of beats equally, each as long as its share.
    /// </summary>
    /// <param name="verb">The verb that asked, named in a fault.</param>
    /// <param name="total">The beats the notes share.</param>
    /// <param name="notes">The notes in order.</param>
    /// <returns>The figure, or a fault when there are no notes.</returns>
    let sharing verb total notes =
        match notes with
        | [] -> failed [ NoNotes verb ]
        | _ ->
            Length.make (Units.sharing total (List.length notes))
            |> Result.map (fun step -> notes |> List.map (fun note -> Heard([ Plain note, step ], step)) |> made)
            |> Result.defaultWith (fun fault -> failed [ Refused(verb, fault) ])

    /// <summary>
    /// Notes sharing one bar equally.
    /// </summary>
    /// <param name="verb">The verb that asked, named in a fault.</param>
    /// <param name="notes">The notes in order.</param>
    /// <returns>The figure, or a fault when there are no notes.</returns>
    let ofNotes verb notes = sharing verb Time.beatsPerBar notes

    /// <summary>
    /// A silence of whole beats.
    /// </summary>
    /// <param name="beats">The beats.</param>
    /// <returns>The figure, or a fault when the beats are below one.</returns>
    let silence beats =
        match beats < 1 with
        | true -> failed [ BeatsBelowOne("Notes.rest", beats) ]
        | false ->
            Length.make (Time.ofInt beats)
            |> Result.map (fun length -> made [ Pause length ])
            |> Result.defaultWith (fun fault -> failed [ Refused("Notes.rest", fault) ])

    /// <summary>
    /// Figures one after another, with the faults of every one of them together when any has a fault.
    /// </summary>
    /// <param name="verb">The verb that joins them.</param>
    /// <param name="figures">The figures in order.</param>
    /// <returns>The one figure, or every fault in order, or a fault when there are no figures.</returns>
    let chained verb figures =
        let found =
            figures
            |> List.collect (fun figure ->
                match figure with
                | Faulty faults -> faults
                | Playable _ -> [])
            |> List.distinct

        match figures, found with
        | [], _ -> failed [ NothingToPlay verb ]
        | _, [] ->
            figures
            |> List.collect (fun figure ->
                match figure with
                | Playable bits -> bits
                | Faulty _ -> [])
            |> made
        | _, _ -> failed found

    /// <summary>
    /// How long a figure lasts.
    /// </summary>
    /// <param name="bits">The notes and rests.</param>
    /// <returns>The sum of their lengths.</returns>
    let private lasting bits =
        bits
        |> List.fold
            (fun total bit ->
                match bit with
                | Heard(_, Length.Duration length)
                | Pause(Length.Duration length) -> Rational.add total length)
            Rational.zero

    /// <summary>
    /// A figure made to last a stated number of beats, every note and rest scaled by the same factor.
    /// </summary>
    /// <param name="verb">The verb that asked, named in a fault.</param>
    /// <param name="total">The beats it must last.</param>
    /// <param name="figure">The figure.</param>
    /// <returns>The scaled figure, or the faults of the figure.</returns>
    let fitted verb total figure =
        match figure with
        | Faulty faults -> failed faults
        | Playable bits ->
            let factor = Rational.divide total (lasting bits) |> Option.defaultValue Rational.zero

            let scaled (Length.Duration length) =
                Length.make (Rational.multiply length factor) |> Result.mapError (fun fault -> [ Refused(verb, fault) ])

            let results =
                bits
                |> List.map (fun bit ->
                    match bit with
                    | Pause length -> scaled length |> Result.map Pause
                    | Heard(voices, slot) ->
                        let reaches = voices |> List.map (fun (voice, reach) -> scaled reach |> Result.map (fun fitted -> voice, fitted)) |> Texts.collected

                        match scaled slot, reaches with
                        | Ok fittedSlot, Ok fittedVoices -> Ok(Heard(fittedVoices, fittedSlot))
                        | Error faults, _
                        | _, Error faults -> Error faults)

            List.foldBack
                (fun result collected ->
                    match result, collected with
                    | Ok one, Ok rest -> Ok(one :: rest)
                    | Error faults, _
                    | _, Error faults -> Error faults)
                results
                (Ok [])
            |> Result.map made
            |> Result.defaultWith failed

    /// <summary>
    /// A figure spread over a stated number of whole beats: the notes of a list share them equally, and a figure of any length is stretched or squeezed to them.
    /// </summary>
    /// <param name="verb">The verb that asked, named in a fault.</param>
    /// <param name="beats">The beats, one or more.</param>
    /// <param name="figure">The figure.</param>
    /// <returns>The figure that lasts those beats, or the fault of the beats together with the faults of the figure.</returns>
    let spread verb beats figure =
        match beats < 1, figure with
        | false, _ -> fitted verb (Time.ofInt beats) figure
        | true, Faulty faults -> failed (BeatsBelowOne(verb, beats) :: faults)
        | true, Playable _ -> failed [ BeatsBelowOne(verb, beats) ]

    /// <summary>
    /// A text of notes read as a figure: the bars one after another, the steps of a bar sharing it equally, a held note sounding one step longer for each mark and cut where the figure ends.
    /// </summary>
    /// <param name="verb">The verb that asked, named in a fault.</param>
    /// <param name="text">The text.</param>
    /// <returns>The figure, or every fault of the text, each with its place and its sentence.</returns>
    let ofText verb text =
        match NotesReader.read text with
        | Error faults -> failed (Texts.unreadable verb faults)
        | Ok bars ->
            let whole = Time.ofBars (Time.ofInt (List.length bars))

            bars
            |> List.collect (fun bar ->
                let count = List.length bar.Steps
                let step = Units.share count
                let barStart = Time.ofBars (Time.ofInt (bar.Number - 1))

                bar.Steps
                |> List.mapi (fun index read ->
                    let start = Rational.add barStart (Rational.multiply (Time.ofInt index) step)

                    let voiced sounding =
                        let wanted = Rational.multiply step (Time.ofInt (1 + sounding.Held))
                        let room = Rational.subtract whole start

                        let reach =
                            match Rational.compare wanted room > 0 with
                            | true -> room
                            | false -> wanted

                        let voice =
                            match sounding.Accented with
                            | true -> Stressed sounding.Note
                            | false -> Plain sounding.Note

                        Texts.lengthOf verb reach |> Result.map (fun lasting -> voice, lasting)

                    let heard soundings =
                        match Texts.lengthOf verb step, soundings |> List.map voiced |> Texts.collected with
                        | Ok slot, Ok voices -> Ok(Heard(voices, slot))
                        | Error found, _
                        | _, Error found -> Error found

                    match read.Reading with
                    | Silent -> Texts.lengthOf verb step |> Result.map Pause
                    | Sounds sounding -> heard [ sounding ]
                    | Stacked soundings -> heard soundings))
            |> Texts.collected
            |> Result.map made
            |> Result.defaultWith failed

    /// <summary>
    /// The strike a voice makes on what it is played on.
    /// </summary>
    /// <param name="performer">The sound or the instrument.</param>
    /// <param name="voice">The voice.</param>
    /// <returns>The strike.</returns>
    let private strikeOf performer voice =
        match performer, voice with
        | OnSound sound, Plain note -> Sounded(sound, note)
        | OnSound sound, Stressed note -> Accented(sound, note)
        | OnInstrument musician, Plain note -> Performed(musician, note, Even)
        | OnInstrument musician, Stressed note -> Performed(musician, note, Firm)

    /// <summary>
    /// The silence of a stretch of beats as patterns to put before or after a held note: none when the stretch is nought.
    /// </summary>
    /// <param name="beats">The beats.</param>
    /// <returns>No pattern or one rest, or the fault of a length.</returns>
    let private padding beats =
        match beats = Rational.zero with
        | true -> Ok []
        | false -> Texts.lengthOf "Notes.on" beats |> Result.map (fun length -> [ Pattern.rest length ])

    /// <summary>
    /// A held note as a pattern of its own that lasts as long as the whole figure, so that it may sound over the notes that follow it.
    /// </summary>
    /// <param name="performer">The sound or the instrument.</param>
    /// <param name="total">The beats the whole figure lasts.</param>
    /// <param name="start">The beat the note starts at.</param>
    /// <param name="voice">The voice.</param>
    /// <param name="reach">How long it sounds.</param>
    /// <returns>The pattern, or the fault of a length.</returns>
    let private heldLayer performer total start voice reach =
        let (Length.Duration span) = reach
        let after = Rational.subtract (Rational.subtract total start) span

        match padding start, padding after with
        | Ok before, Ok behind -> Ok(Pattern.inOrder (before @ [ Pattern.value (strikeOf performer voice) reach ] @ behind))
        | Error found, _
        | _, Error found -> Error found

    /// <summary>
    /// A figure as an endless part played on a sound or an instrument: the notes one after another, those of a chord together, and a held note, which may sound over the notes after it, in a pattern of its own.
    /// </summary>
    /// <param name="performer">The sound or the instrument.</param>
    /// <param name="figure">The figure.</param>
    /// <returns>The part that plays the figure over and over, or the faults of the figure.</returns>
    let played performer figure =
        match figure with
        | Faulty faults -> Part.failed faults
        | Playable bits ->
            let starts =
                bits
                |> List.scan
                    (fun at bit ->
                        match bit with
                        | Heard(_, Length.Duration slot)
                        | Pause(Length.Duration slot) -> Rational.add at slot)
                    Rational.zero

            let total = List.last starts

            let inSlots =
                bits
                |> List.map (fun bit ->
                    match bit with
                    | Pause slot -> Pattern.rest slot
                    | Heard(voices, slot) ->
                        match voices |> List.filter (fun (_, reach) -> reach = slot) with
                        | [] -> Pattern.rest slot
                        | [ voice, _ ] -> Pattern.value (strikeOf performer voice) slot
                        | several -> several |> List.map (fun (voice, _) -> Pattern.value (strikeOf performer voice) slot) |> Pattern.together)

            let held =
                List.zip (List.truncate (List.length bits) starts) bits
                |> List.collect (fun (start, bit) ->
                    match bit with
                    | Heard(voices, slot) ->
                        voices
                        |> List.filter (fun (_, reach) -> reach <> slot)
                        |> List.map (fun (voice, reach) -> heldLayer performer total start voice reach)
                    | Pause _ -> [])
                |> Texts.collected

            match held with
            | Error faults -> Part.failed faults
            | Ok layers ->
                Pattern.together (Pattern.inOrder inSlots :: layers)
                |> Pattern.forever
                |> Part.refused "Notes.on"
                |> Part.ofResult
