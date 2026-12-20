module Fandango.Oracle.Tests.SamplesTests

open System
open Xunit
open FsCheck
open FsCheck.FSharp
open Fandango.Oracle

/// <summary>
/// The sample whose bits are the given number.
/// </summary>
/// <param name="bits">The bits.</param>
/// <returns>The sample.</returns>
let private withBits bits = BitConverter.Int32BitsToSingle bits

/// <summary>
/// Whether a comparison found a difference at an index with the given values, compared by their bits, since a sample that is not a number is never equal to itself as a number.
/// </summary>
/// <param name="index">The index expected.</param>
/// <param name="first">The first value expected.</param>
/// <param name="second">The second value expected.</param>
/// <param name="found">What the comparison returned.</param>
/// <returns>True when it found that difference.</returns>
let private isDifferentAt index first second found =
    match found with
    | Error(DifferentAt(at, one, other)) ->
        at = index
        && BitConverter.SingleToInt32Bits one = BitConverter.SingleToInt32Bits first
        && BitConverter.SingleToInt32Bits other = BitConverter.SingleToInt32Bits second
    | Error(DifferentLengths _)
    | Ok() -> false

[<Fact>]
/// <summary>
/// Two arrays with the same samples are the same.
/// </summary>
let ``two equal arrays are the same samples`` () =
    Assert.Equal(Ok(), Oracle.sameSamples [| 0.0f; 0.5f; -1.0f |] [| 0.0f; 0.5f; -1.0f |])

[<Fact>]
/// <summary>
/// Two empty arrays are the same.
/// </summary>
let ``two empty arrays are the same samples`` () =
    Assert.Equal(Ok(), Oracle.sameSamples [||] [||])

[<Fact>]
/// <summary>
/// A difference of one bit in the first sample is found at index zero with both values.
/// </summary>
let ``one bit changed at the first index is found there with both values`` () =
    let changed = withBits (BitConverter.SingleToInt32Bits 1.0f ||| 1)
    Assert.Equal(Error(DifferentAt(0, 1.0f, changed)), Oracle.sameSamples [| 1.0f; 2.0f; 3.0f |] [| changed; 2.0f; 3.0f |])

[<Fact>]
/// <summary>
/// A difference of one bit in a middle sample is found at its index with both values.
/// </summary>
let ``one bit changed in the middle is found there with both values`` () =
    let changed = withBits (BitConverter.SingleToInt32Bits 2.0f ||| 1)
    Assert.Equal(Error(DifferentAt(1, 2.0f, changed)), Oracle.sameSamples [| 1.0f; 2.0f; 3.0f |] [| 1.0f; changed; 3.0f |])

[<Fact>]
/// <summary>
/// A difference of one bit in the last sample is found at the last index with both values.
/// </summary>
let ``one bit changed at the last index is found there with both values`` () =
    let changed = withBits (BitConverter.SingleToInt32Bits 3.0f ||| 1)
    Assert.Equal(Error(DifferentAt(2, 3.0f, changed)), Oracle.sameSamples [| 1.0f; 2.0f; 3.0f |] [| 1.0f; 2.0f; changed |])

[<Fact>]
/// <summary>
/// Arrays of different lengths differ by their lengths, whichever is longer, and an empty array differs from one sample.
/// </summary>
let ``arrays of different lengths are refused with both lengths`` () =
    Assert.Equal(Error(DifferentLengths(3, 4)), Oracle.sameSamples [| 1.0f; 2.0f; 3.0f |] [| 1.0f; 2.0f; 3.0f; 4.0f |])
    Assert.Equal(Error(DifferentLengths(4, 3)), Oracle.sameSamples [| 1.0f; 2.0f; 3.0f; 4.0f |] [| 1.0f; 2.0f; 3.0f |])
    Assert.Equal(Error(DifferentLengths(0, 1)), Oracle.sameSamples [||] [| 0.0f |])

[<Fact>]
/// <summary>
/// Zero and minus zero are equal as numbers and different as bits, and the comparison is of bits.
/// </summary>
let ``positive zero and negative zero are different samples`` () =
    Assert.Equal(Error(DifferentAt(0, 0.0f, -0.0f)), Oracle.sameSamples [| 0.0f |] [| -0.0f |])

[<Fact>]
/// <summary>
/// A sample that is not a number is the same as itself, though no number equals it, and differs from another not-a-number of other bits.
/// </summary>
let ``a sample that is not a number is the same as itself and differs from another with other bits`` () =
    let quiet = withBits 0x7FC00000
    let other = withBits 0x7FC00001
    Assert.Equal(Ok(), Oracle.sameSamples [| quiet |] [| quiet |])
    Assert.True(isDifferentAt 0 quiet other (Oracle.sameSamples [| quiet |] [| other |]))

[<Fact>]
/// <summary>
/// For any samples and any index, flipping the lowest bit at that index is found at exactly that index and nowhere before.
/// </summary>
let ``flipping one bit anywhere is found at that index`` () =
    let cases =
        gen {
            let! bits = Gen.nonEmptyListOf (Gen.choose (Int32.MinValue, Int32.MaxValue))
            let! index = Gen.choose (0, List.length bits - 1)
            return Array.ofList bits, index
        }

    let found (bits, index) =
        let first = bits |> Array.map withBits
        let second = bits |> Array.mapi (fun at value -> withBits (if at = index then value ^^^ 1 else value))
        isDifferentAt index first[index] second[index] (Oracle.sameSamples first second)

    Check.QuickThrowOnFailure(Prop.forAll (Arb.fromGen cases) found)
