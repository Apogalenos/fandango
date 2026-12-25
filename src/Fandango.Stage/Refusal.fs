namespace Fandango.Stage

open System
open Fandango
open Fandango.Kernel
open Fandango.Reading

module Refusal =

    /// <summary>
    /// A text on one line, as everything told to a window has to be.
    /// </summary>
    /// <param name="text">The text.</param>
    /// <returns>The same words with one space between them.</returns>
    let private onOneLine text =
        (string text).Split(Array.empty<char>, StringSplitOptions.RemoveEmptyEntries) |> String.concat " "

    /// <summary>
    /// What is wrong with a pattern.
    /// </summary>
    /// <param name="fault">The fault.</param>
    /// <returns>The words, without a capital letter or a full stop.</returns>
    let private ofPattern fault =
        match fault with
        | LengthNotAboveZero -> "a length has to be more than nothing"
        | CountBelowOne given -> $"a count starts at 1, and {given} was given"
        | PercentOutOfRange given -> $"a chance goes from 0 to 100 per cent, and {given} was given"
        | SpanBackwards -> "a stretch of time cannot end before it begins"
        | BeyondExactFloat -> "the number is too large or too fine"
        | ShiftBeforeZero -> "nothing can be moved to before the start"
        | EndlessPattern -> "it never ends"
        | NoLength -> "it has no length"
        | ExcerptBeyond -> "it asks for more than there is"
        | EveryNotAboveZero -> "something cannot return every nought beats"
        | NoCycleHere -> "it has no round to repeat"
        | StepBelowOne given -> $"steps are counted from 1, and {given} was given"
        | NudgeBelowZero given -> $"a note cannot be moved by {given}"
        | NoVoiceThere given -> $"there is no part {given}"

    /// <summary>
    /// What is wrong with a movement.
    /// </summary>
    /// <param name="fault">The fault.</param>
    /// <returns>The sentence.</returns>
    let private ofMovement fault =
        match fault with
        | LastsNoBar(verb, given) -> $"{verb} lasts one bar or more, and {given} was given."
        | DoesNotRise(from, until) -> $"Flow.rise goes up, and {from} to {until} does not."
        | DoesNotFall(from, until) -> $"Flow.fall goes down, and {from} to {until} does not."
        | ValueNotUsable(verb, given) -> $"{verb} cannot use the value {given}."
        | PlaceNotUsable verb -> $"{verb} was given a place, a length or a number of bars that cannot be used."
        | NoPlaces verb -> $"{verb} was given no places."

    /// <summary>
    /// What is wrong with a part.
    /// </summary>
    /// <param name="fault">The fault.</param>
    /// <returns>The sentence.</returns>
    let private ofPart fault =
        match fault with
        | Unreadable(_, _, sentence) -> sentence
        | NoNotes verb -> $"{verb} was given no notes."
        | BarsBelowOne(verb, given) -> $"{verb} lasts one bar or more, and {given} was given."
        | HitsOutOfRange(hits, steps) -> $"{hits} hits do not fit in {steps} steps."
        | NoStepToCountIn verb -> $"{verb} has no steps to count in."
        | BeatsNotUsable given -> $"{given} beats cannot be used."
        | NothingToPlay verb -> $"{verb} was given nothing to play."
        | Refused(verb, inner) -> $"{verb}: {ofPattern inner}."
        | BarNotInPart(verb, bar) -> $"{verb} asks for bar {bar}, which the part does not have."
        | NoBarsToOrder -> "Part.order was given no bars."
        | GhostsNeedHits -> "Part.ghosts needs a part made of hits."
        | NudgeOutOfRange given -> $"{given} is too much to move a hit by."
        | BeatsBelowOne(verb, given) -> $"{verb} lasts one beat or more, and {given} was given."
        | NothingToStrike verb -> $"{verb} was given nothing to strike."
        | MovementRefused inner -> ofMovement inner
        | PageEmpty verb -> $"{verb} was given an empty page."
        | RowsBelowOne(verb, given) -> $"{verb} has one row or more to a beat, and {given} was given."
        | InstrumentMissing(row, channel) -> $"Row {row}, channel {channel}: a note has no instrument."
        | VolumeWithoutNote(row, channel) -> $"Row {row}, channel {channel}: a volume has no note."
        | EffectWithoutNote(row, channel) -> $"Row {row}, channel {channel}: an effect has no note."
        | ArpOutOfRange(row, channel, semitones) -> $"Row {row}, channel {channel}: an arp of {semitones} semitones is too wide."
        | SlideWithoutTarget(row, channel) -> $"Row {row}, channel {channel}: a slide has no note to go to."
        | VibratoNotUsable(row, channel, cents) -> $"Row {row}, channel {channel}: a vibrato of {cents} cents cannot be used."
        | ChannelNotInPage channel -> $"The page has no channel {channel}."
        | VolumeOutOfRange given -> $"A volume of {given} dB cannot be used."

    /// <summary>
    /// A fault of a song in one sentence.
    /// </summary>
    /// <param name="fault">The fault.</param>
    /// <returns>The sentence, on one line.</returns>
    /// <remarks>What only a song that is written to a file can meet is told as Fonia tells it.</remarks>
    /// <example><code>SongFault.NothingSounds |> Refusal.sentence</code></example>
    let sentence fault =
        match fault with
        | SongFault.InPart inner -> ofPart inner
        | SongFault.TempoNotAbove given -> $"The tempo has to be more than nothing, and {given} was given."
        | SongFault.NothingSounds -> "Nothing sounds in the song."
        | SongFault.SongEndless -> "The song never ends."
        | SongFault.TimeBeyondFloat -> "The song is too long, or its tempo cannot be used."
        | SongFault.NoPedalToPress -> "Part.pedal needs an instrument that has a pedal."
        | SongFault.InstrumentNotSteered instrument -> $"{instrument} has no control that can be moved."
        | SongFault.InstrumentHeldTooLong(instrument, seconds) -> $"A note of {instrument} is held for {seconds} seconds, which is too long."
        | SongFault.InstrumentPhraseTooLong(instrument, seconds) -> $"A phrase of {instrument} lasts {seconds} seconds, which is too long."
        | SongFault.SpanRefused inner -> $"The song cannot be played: {ofPattern inner}."
        | SongFault.NotCompiled _
        | SongFault.NotRendered _
        | SongFault.NotRecorded _
        | SongFault.NotWritten _
        | SongFault.PathEmpty
        | SongFault.DirectoryMissing _
        | SongFault.PathTooLong _
        | SongFault.PathRefused _
        | SongFault.NotAllowedHere _
        | SongFault.NotStored _ -> string fault
        |> onOneLine

    /// <summary>
    /// The line that tells of a refusal in words that are already there.
    /// </summary>
    /// <param name="reason">The words.</param>
    /// <returns>The line.</returns>
    /// <example><code>"no device" |> Refusal.plain</code></example>
    let plain reason = $"FAULT {onOneLine reason}"

    /// <summary>
    /// The line that tells why a song is refused: the first of its faults, and how many others there are.
    /// </summary>
    /// <param name="faults">The faults.</param>
    /// <returns>The line. A word that cannot be read is told with the character it stands at in its text, so that it can be found and marked. Nothing, when there is no fault.</returns>
    /// <example><code>[ SongFault.NothingSounds ] |> Refusal.line</code></example>
    let line faults =
        match faults |> List.distinct with
        | [] -> None
        | first :: others ->
            let more =
                match List.length others with
                | 0 -> ""
                | count -> $" And {count} more."

            match first with
            | SongFault.InPart(Unreadable(_, { Fault.Token = token; Place = place }, _)) when token <> "" ->
                Some $"MISREAD {place.Character} {token} {sentence first}{more}"
            | _ -> Some(plain (sentence first + more))
