module Fandango.Session.Tests.ClockTests

open Xunit
open FsCheck
open FsCheck.FSharp
open Fonia.Music
open Fandango.Session
open Fandango.Session.Tests.Fixtures

/// <summary>
/// A pace in beats a minute, which the test knows to be usable.
/// </summary>
/// <param name="bpm">The beats a minute.</param>
/// <returns>The pace.</returns>
let private pace bpm = Pace.make bpm |> good

/// <summary>
/// The clock of a first pace and the changes at stated beats.
/// </summary>
/// <param name="first">The beats a minute from nought.</param>
/// <param name="changes">Each beat and the beats a minute from there.</param>
/// <returns>The clock.</returns>
let private clockOf first changes =
    { From = whole 0; Holds = pace first } :: (changes |> List.map (fun (beat, bpm) -> { From = whole beat; Holds = pace bpm }))
    |> Clock.make
    |> good

let private steady = clockOf 120.0 []

let private raised = clockOf 120.0 [ 8, 132.0 ]

/// <summary>
/// The sample at which a whole beat falls, which the test knows to be in range.
/// </summary>
/// <param name="clock">The clock.</param>
/// <param name="beat">The beat.</param>
/// <returns>The sample.</returns>
let private at clock beat = Clock.sampleOf (whole beat) clock |> good

[<Theory>]
[<InlineData(0, 0)>]
[<InlineData(1, 24000)>]
[<InlineData(4, 96000)>]
[<InlineData(8, 192000)>]
[<InlineData(64, 1536000)>]
/// <summary>
/// At 120 beats a minute a beat lasts half a second, which is 24000 samples at 48000 hertz.
/// </summary>
let ``at 120 beats a minute a beat is 24000 samples`` (beat, expected) = agree (int64 expected, at steady beat)

[<Fact>]
/// <summary>
/// Half a beat at 120 is a quarter of a second, 12000 samples.
/// </summary>
let ``half a beat at 120 is 12000 samples`` () =
    agree (Ok 12000L, Clock.sampleOf (rat 1 2) steady)

[<Fact>]
/// <summary>
/// Beat eight is at 192000 samples whether the pace changes there or not, since the beats before it keep their samples.
/// </summary>
let ``beat eight has the same sample before and after a change of pace at beat eight`` () =
    agree (192000L, at steady 8)
    agree (192000L, at raised 8)

[<Fact>]
/// <summary>
/// Beats before the change keep every sample they had.
/// </summary>
let ``every beat before a change keeps its sample`` () =
    agree ([ 0..8 ] |> List.map (at steady), [ 0..8 ] |> List.map (at raised))

[<Fact>]
/// <summary>
/// A beat at 132 beats a minute lasts 60 over 132 seconds, which is 21818.18 samples: beat nine is at 192000 plus 21818 by Fonia's rounding to the nearest sample.
/// </summary>
let ``beat nine after a change to 132 is 21818 samples after beat eight`` () = agree (213818L, at raised 9)

[<Fact>]
/// <summary>
/// Two beats at 132 are 43636.36 samples, each boundary rounded from its own exact value.
/// </summary>
let ``beat ten after a change to 132 rounds from its own exact value`` () = agree (235636L, at raised 10)

[<Fact>]
/// <summary>
/// Eleven beats at 132 are exactly five seconds, 240000 samples, so beat nineteen has no rounding at all.
/// </summary>
let ``eleven beats at 132 are exactly 240000 samples`` () = agree (432000L, at raised 19)

[<Fact>]
/// <summary>
/// A change at beat eight to the pace already in force is no change.
/// </summary>
let ``a pace equal to the one in force changes nothing`` () =
    agree (steady, clockOf 120.0 [ 8, 120.0 ])
    agree (raised, clockOf 120.0 [ 4, 120.0; 8, 132.0 ])

[<Fact>]
/// <summary>
/// Without a pace there is no clock.
/// </summary>
let ``a clock without a pace is refused`` () = agree (Error [ NoPaceGiven ], Clock.make [] |> Result.map (fun _ -> ()))

[<Fact>]
/// <summary>
/// A pace of nought, below nought, not a number or infinite is refused by its maker with the number it was given.
/// </summary>
let ``a pace that is not above nought and finite is refused`` () =
    agree (Error(PaceNotUsable 0.0), Pace.make 0.0)
    agree (Error(PaceNotUsable -5.0), Pace.make -5.0)
    agree (true, (match Pace.make nan with Error(PaceNotUsable _) -> true | Error _ | Ok _ -> false))
    agree (Error(PaceNotUsable infinity), Pace.make infinity)

[<Fact>]
/// <summary>
/// A beat so far away that its sample passes 2 to the 62 is refused with the clock's fault, not given a wrong number.
/// </summary>
let ``a beat beyond what a sample number holds is refused`` () =
    agree (true, (match Clock.sampleOf (Rational.ofInteger 1000000000000000I) steady with Error [ ClockRefused _ ] -> true | Error _ | Ok _ -> false))

[<Fact>]
/// <summary>
/// A sample that is a whole number of beats long gives that beat exactly.
/// </summary>
let ``a whole beat of samples is that beat at 120`` () =
    agree (whole 1, Clock.beatAt 24000L steady)
    agree (rat 1 2, Clock.beatAt 12000L steady)
    agree (whole 0, Clock.beatAt 0L steady)

[<Fact>]
/// <summary>
/// The sample 213818 is 21818 samples into the stretch at 132, which is 119999 over 120000 of a beat.
/// </summary>
let ``a sample in the stretch at 132 is read by the stretch's own pace`` () =
    agree (Rational.add (whole 8) (rat 119999 120000), Clock.beatAt 213818L raised)

[<Fact>]
/// <summary>
/// At every whole beat from nought to sixty-four the beat of its sample is the beat, at three paces whose beat is a whole number of samples.
/// </summary>
let ``the beat of the sample of a whole beat is the beat when the beat is a whole number of samples`` () =
    for bpm in [ 100.0; 120.0; 150.0 ] do
        let clock = clockOf bpm []

        for beat in 0..64 do
            agree (whole beat, Clock.beatAt (at clock beat) clock)

[<Fact>]
/// <summary>
/// After a change to 132 a beat is a whole number of samples every eleventh beat, and the inverse is exact at those.
/// </summary>
let ``the beat of the sample is the beat at every eleventh beat after a change to 132`` () =
    for beat in [ 0..8 ] @ [ 19; 30; 41; 52; 63 ] do
        agree (whole beat, Clock.beatAt (at raised beat) raised)

[<Fact>]
/// <summary>
/// For two hundred sampled points, the sample of the beat at a sample is that sample, under the clock that changes pace at beat eight.
/// </summary>
let ``the sample of the beat at a sample is the sample`` () =
    Check.QuickThrowOnFailure(
        Prop.forAll (Arb.fromGen (Gen.choose (0, 12000000))) (fun sample ->
            Clock.sampleOf (Clock.beatAt (int64 sample) raised) raised = Ok(int64 sample))
    )

[<Fact>]
/// <summary>
/// Whatever the beat, its sample read back is within half a sample of it at the faster pace, 11 over 480000 of a beat: the rounding to a sample is all that is lost.
/// </summary>
let ``the beat of the sample of a beat is within half a sample of the beat`` () =
    Check.QuickThrowOnFailure(
        Prop.forAll (Arb.fromGen (Gen.choose (0, 4000))) (fun hundredths ->
            let beat = rat hundredths 100
            let sample = Clock.sampleOf beat raised |> good
            let back = Clock.beatAt sample raised
            let apart = if Beat.below back beat then Rational.subtract beat back else Rational.subtract back beat
            Beat.atMost apart (rat 11 480000))
    )

[<Fact>]
/// <summary>
/// Samples never go backwards as beats go forward, across the change of pace.
/// </summary>
let ``samples never decrease as beats increase`` () =
    let samples = [ 0..640 ] |> List.map (fun tenth -> Clock.sampleOf (rat tenth 10) raised |> good)
    agree (samples, List.sort samples)
