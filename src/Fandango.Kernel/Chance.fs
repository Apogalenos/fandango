namespace Fandango.Kernel

open Fonia.Music

/// <summary>
/// What a draw of chance is for: no two purposes share an input to the hash.
/// </summary>
type Purpose =
    | GhostSlot
    | KeepStep
    | MutateNote
    | HumaniseSelect
    | HumaniseAmount

module Chance =

    let private offsetBasis = 14695981039346656037UL

    let private prime = 1099511628211UL

    /// <summary>
    /// The 64-bit FNV-1a hash of some bytes: each byte is mixed in by exclusive or and then the hash is multiplied by the prime.
    /// </summary>
    /// <param name="octets">The bytes.</param>
    /// <returns>The hash.</returns>
    /// <remarks>
    /// The offset basis, the prime and the test vectors are those of the authors of FNV, in the test_fnv.c of github.com/lcn2/fnv.
    /// </remarks>
    /// <example><code>Chance.fnv1a [ 97uy ]</code></example>
    let fnv1a (octets: byte list) =
        octets |> List.fold (fun hash octet -> (hash ^^^ uint64 octet) * prime) offsetBasis

    /// <summary>
    /// A whole number as eight bytes, least significant first, whatever the machine.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The eight bytes.</returns>
    let private eightBytes value =
        [ 0..7 ] |> List.map (fun position -> byte ((value >>> (8 * position)) &&& 0xFFL))

    /// <summary>
    /// The bytes of a step into the data: a tag for its kind and eight bytes for its number.
    /// </summary>
    /// <param name="step">The step.</param>
    /// <returns>The bytes.</returns>
    let private stepBytes step =
        match step with
        | Child index -> 0uy :: eightBytes (int64 index)
        | Round round -> 1uy :: eightBytes round

    /// <summary>
    /// The byte that tells one purpose from another.
    /// </summary>
    /// <param name="purpose">The purpose.</param>
    /// <returns>Its byte.</returns>
    let private purposeByte purpose =
        match purpose with
        | GhostSlot -> 0uy
        | KeepStep -> 1uy
        | MutateNote -> 2uy
        | HumaniseSelect -> 3uy
        | HumaniseAmount -> 4uy

    /// <summary>
    /// The bytes of a fraction: the length and the two's complement bytes of the numerator, then of the denominator.
    /// </summary>
    /// <param name="value">The fraction.</param>
    /// <returns>The bytes.</returns>
    let private fractionBytes value =
        let (Rational.Fraction(numerator, denominator)) = value
        let numeratorBytes = List.ofArray (numerator.ToByteArray())
        let denominatorBytes = List.ofArray (denominator.ToByteArray())

        eightBytes (int64 (List.length numeratorBytes))
        @ numeratorBytes
        @ eightBytes (int64 (List.length denominatorBytes))
        @ denominatorBytes

    /// <summary>
    /// A number from nought to 9999 that depends only on the seed, the purpose and the identity, and never on the platform's hash, the clock or the window asked.
    /// </summary>
    /// <param name="seed">The seed.</param>
    /// <param name="identity">The identity of the event or slot.</param>
    /// <param name="purpose">What the draw is for.</param>
    /// <returns>The number.</returns>
    /// <example><code>Chance.unit (Seed 1UL) { Path = [ Round 0L ]; Within = Time.ofInt 0 } KeepStep</code></example>
    let unit seed identity purpose =
        let (Seed value) = seed

        let octets =
            eightBytes (int64 value)
            @ [ purposeByte purpose ]
            @ eightBytes (int64 (List.length identity.Path))
            @ List.collect stepBytes identity.Path
            @ fractionBytes identity.Within

        int (fnv1a octets % 10000UL)
