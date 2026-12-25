module Fandango.Session.Tests.LiveMovementTests

open Xunit
open Fonia
open Fonia.Music
open Fandango
open Fandango.Kernel
open Fandango.Oracle
open Fandango.Session
open Fandango.Session.Tests.Fixtures
open Fandango.Session.Tests.Scripts

let private squelch = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 4.0) |> Synth.envelope Envelope.pluck |> Synth.level 0.15

let private line = [ A1; C2; E2; G2 ] |> Notes.on squelch

let private climb = Flow.rise 400.0<Hz> 2000.0<Hz> 4<bar>

let private dive = Flow.fall 900.0<Hz> 300.0<Hz> 2<bar>

let private rising = line |> Part.steer Port.cutoff climb

/// <summary>
/// The act of a movement written by hand against Fonia.
/// </summary>
/// <param name="from">The value it starts at.</param>
/// <param name="until">The value it ends at.</param>
/// <param name="beats">The beats it lasts.</param>
/// <returns>The act.</returns>
let private move from until beats =
    Steer.towards Port.cutoff (Fonia.Flow.between from until |> Fonia.Flow.lastingBeats beats)

let private climbing = move 400.0<Hz> 2000.0<Hz> 16.0<beat>

let private diving = move 900.0<Hz> 300.0<Hz> 8.0<beat>

/// <summary>
/// The movements that the notes of a stretch carry, each act at its own beat of the session.
/// </summary>
/// <param name="from">The first beat.</param>
/// <param name="upTo">The beat the stretch ends at.</param>
/// <param name="session">The session.</param>
/// <returns>What is carried, each once, in the order met.</returns>
let private carried from upTo session =
    Window.sounding (whole from) (whole upTo) session
    |> good
    |> List.map (fun event ->
        event.Steerings
        |> List.collect (fun steering -> steering.Acts |> List.map (fun (after, act) -> Rational.add steering.Origin after, act)))
    |> List.distinct

let private playing = empty |> given (whole 5) (Play(bass, rising)) |> fst

[<Fact>]
/// <summary>
/// A part given at beat five lands at eight, and its movement is counted from there.
/// </summary>
let ``a movement begins on the bar where its part lands`` () =
    agree ([ [ whole 8, climbing ] ], playing |> carried 8 24)

[<Fact>]
/// <summary>
/// A change of the music leaves a movement under way.
/// </summary>
let ``a change keeps the movement going`` () =
    let changed = playing |> given (whole 13) (Change(bass, Part.turn 1<step> >> Part.swing 58<pct>)) |> fst
    agree ([ [ whole 8, climbing ] ], changed |> carried 16 32)

[<Fact>]
/// <summary>
/// A movement added to music that is playing begins on the bar the change lands on; what it replaces was counted from its own.
/// </summary>
let ``a movement added by a change begins where the change lands`` () =
    let plain = empty |> given (whole 0) (Play(bass, line)) |> fst
    let added = plain |> given (whole 13) (Change(bass, Part.steer Port.cutoff dive)) |> fst
    agree ([ [] ], added |> carried 0 16)
    agree ([ [ whole 16, diving ] ], added |> carried 16 24)
    let both = playing |> given (whole 13) (Change(bass, Part.steer Port.cutoff dive)) |> fst
    agree ([ [ whole 8, climbing; whole 16, diving ] ], both |> carried 16 24)

[<Fact>]
/// <summary>
/// An undo brings the earlier movement back where it would have been, and so does the end of a change made once.
/// </summary>
let ``an undo and the end of a change made once find the movement where it would have been`` () =
    let dived = playing |> given (whole 13) (Change(bass, Part.steer Port.cutoff dive)) |> fst
    agree ([ [ whole 8, climbing ] ], dived |> given (whole 17) (Undo bass) |> fst |> carried 20 24)
    let once = playing |> given (whole 13) (Once(bass, Part.steer Port.cutoff dive)) |> fst
    agree ([ [ whole 8, climbing; whole 16, diving ] ], once |> carried 16 20)
    agree ([ [ whole 8, climbing ] ], once |> carried 20 24)

[<Fact>]
/// <summary>
/// Playing the part again, or switching to it with others, begins its movement again.
/// </summary>
let ``playing a part again begins its movement again`` () =
    agree ([ [ whole 20, climbing ] ], playing |> given (whole 17) (Play(bass, rising)) |> fst |> carried 20 32)
    agree ([ [ whole 20, climbing ] ], playing |> given (whole 17) (Switch [ bass, rising; kick, ticks ]) |> fst |> carried 20 32 |> List.filter (List.isEmpty >> not))

[<Fact>]
/// <summary>
/// A part moved by half a beat takes its movement along from where it lands, and voices together each begin theirs.
/// </summary>
let ``a moved part and voices together begin their movements where they land`` () =
    let later = rising |> Part.shift 0.5<beat>
    agree ([ [ rat 17 2, climbing ] ], empty |> given (whole 5) (Play(bass, later)) |> fst |> carried 8 16)
    let voices = [ rising; line |> Part.steer Port.cutoff dive ] |> Parts.together
    agree ([ [ whole 8, climbing ]; [ whole 8, diving ] ], empty |> given (whole 5) (Play(bass, voices)) |> fst |> carried 8 16)

[<Fact>]
/// <summary>
/// The sections of a finished piece keep the movements where the piece has them.
/// </summary>
let ``a finite piece keeps its movements where its sections are`` () =
    let section = [ rising ] |> Bars.together 1<bar>
    let piece = [ section; section; section ] |> Bars.inOrder
    agree ([ [ whole 8, climbing ] ], empty |> given (whole 5) (Play(bass, piece)) |> fst |> carried 8 12)

[<Fact>]
/// <summary>
/// The notes handed on, put under the movement they carry, render to the bits of the same music written by hand.
/// </summary>
let ``what a session hands on renders to the bits of the hand piece`` () =
    let samples phrase = phrase |> Phrase.tempo 120.0<bpm> |> Oracle.rendered 1.0<s> |> good
    let note index sound pitch = float index * 1.0<beat>, Phrase.note sound pitch 1.0<beat>
    let hand = [ 8..23 ] |> List.map (fun beat -> note beat squelch (List.item (beat % 4) [ A1; C2; E2; G2 ])) |> Phrase.at |> Phrase.steer [ 8.0<beat>, climbing ]
    let events = playing |> Window.sounding (whole 0) (whole 24) |> good

    let acts =
        playing
        |> carried 0 24
        |> List.concat
        |> List.map (fun (beat, act) -> (Time.toFloat beat |> good) * 1.0<beat>, act)

    let received =
        events
        |> List.map (fun event ->
            match event.Strike with
            | Sounded(sound, pitch) -> (Time.toFloat event.Beat |> good) * 1.0<beat>, Phrase.note sound pitch 1.0<beat>
            | Accented _
            | Beaten _
            | Performed _
            | Struck _ -> failwith "the figure has plain notes only")
        |> Phrase.at
        |> Phrase.steer acts

    agree (Ok(), Oracle.sameSamples (samples hand) (samples received) |> Result.mapError string)
