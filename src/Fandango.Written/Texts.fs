namespace Fandango

open Fonia.Music
open Fandango.Kernel
open Fandango.Reading

module internal Texts =

    /// <summary>
    /// The faults of a text that could not be read, each as a fault of a part with its sentence.
    /// </summary>
    /// <param name="verb">The verb that read the text, named in each fault.</param>
    /// <param name="faults">The faults the reader found, in the order of the text.</param>
    /// <returns>The faults of a part, in the same order.</returns>
    let unreadable verb faults =
        faults |> List.map (fun fault -> Unreadable(verb, fault, Fault.sentence fault))

    /// <summary>
    /// A stretch of beats as a length.
    /// </summary>
    /// <param name="verb">The verb that asked, named in a fault.</param>
    /// <param name="beats">The beats.</param>
    /// <returns>The length, or the fault when the beats are not above nought.</returns>
    let lengthOf verb beats =
        Length.make beats |> Result.mapError (fun fault -> [ Refused(verb, fault) ])

    /// <summary>
    /// Every result of a list as one result: all the values in order, or the faults of all the results that failed, in order.
    /// </summary>
    /// <param name="results">The results.</param>
    /// <returns>The values, or every fault.</returns>
    let collected results =
        let faults =
            results
            |> List.collect (fun outcome ->
                match outcome with
                | Error found -> found
                | Ok _ -> [])

        match faults with
        | [] -> Ok(results |> List.choose Result.toOption)
        | _ -> Error faults

    /// <summary>
    /// A text of hits read into its subdivisions, each with its length: the bars share the beats equally, the steps of a bar share it equally, and the letters of a step share it equally.
    /// </summary>
    /// <param name="verb">The verb that asked, named in a fault.</param>
    /// <param name="lasting">What the whole text lasts in beats, given the number of its bars.</param>
    /// <param name="text">The text.</param>
    /// <returns>Each subdivision in order with its length, or every fault of the text, each with its place and sentence.</returns>
    let hitLeaves verb lasting text =
        match HitsReader.read text with
        | Error faults -> Error(unreadable verb faults)
        | Ok bars ->
            let perBar = Units.sharing (lasting (List.length bars)) (List.length bars)

            bars
            |> List.collect (fun bar ->
                let perStep = Units.sharing perBar (List.length bar.Steps)

                bar.Steps
                |> List.collect (fun step ->
                    let perLetter = Units.sharing perStep (List.length step.Reading)
                    step.Reading |> List.map (fun subdivision -> subdivision, perLetter)))
            |> List.map (fun (subdivision, beats) -> lengthOf verb beats |> Result.map (fun length -> subdivision, length))
            |> collected
