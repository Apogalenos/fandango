module Fandango.Playing.Tests.ChildTests

open System.Diagnostics
open Xunit
open Fandango.Session.Smoke.Tests.ChildSession

let private limit = 180

/// <summary>
/// Starts dotnet fsi on the playing script, with the simulated device of 48000 hertz and its standard input open.
/// </summary>
/// <returns>The child.</returns>
let private started () =
    let info =
        ProcessStartInfo(
            "dotnet",
            "fsi --nologo --quiet --use:tools/playing-session.fsx",
            WorkingDirectory = repository,
            RedirectStandardInput = true,
            RedirectStandardOutput = true,
            RedirectStandardError = true
        )

    info.Environment["FONIA_DEVICE"] <- "simulated:48000"
    let launched = Process.Start info
    { Process = launched; Errors = launched.StandardError.ReadToEndAsync() }

/// <summary>
/// Types lines into a child session one submission at a time, each followed by the answer waited for, and ends the session.
/// </summary>
/// <param name="steps">The lines of each submission, and the name that its last line says.</param>
/// <returns>Every line the child printed and what it printed on its error output.</returns>
let private typed steps =
    let child = started ()

    match converse limit steps child with
    | Error waited -> failwith (failure waited child)
    | Ok lines ->
        match close limit lines child with
        | Finished(_, all, errors) -> all, errors
        | Overran(id, all, errors) -> failwith $"the child {id} had to be stopped; lines {all}; errors {errors}"

/// <summary>
/// What the child said under a name, or a failed test when it never did.
/// </summary>
/// <param name="name">The name.</param>
/// <param name="lines">The lines the child printed.</param>
/// <returns>The value as printed.</returns>
let private said name lines =
    match valueOf name lines with
    | Some value -> value
    | None -> failwith $"the child never said {name}; lines {lines}"

let private band =
    [ """"a1! . c2 e2 . g1 a1^ . e2! . a1 c2 . d2 e2~ g1" |> Notes.on tone |> Part.play Band.bass;;
say "bass" it;;""", "bass"
      """[ A3; E4; C4; A4 ] |> Notes.on tone |> Part.play Band.lead;;
say "lead" it;;""", "lead"
      """"x x x x" |> Hits.on tone |> Part.play Band.hats;;
"x . x ." |> Hits.on tone |> Part.play Band.kick;;
say "plays" it;;""", "plays" ]

[<Fact>]
/// <summary>
/// The lines of section 4, typed as the page types them (with plain sounds), are accepted by a child session and each answers what the session decided.
/// </summary>
let ``the lines of the desk typed in a child session answer what the session decided`` () =
    let lines, errors =
        typed (
            band
            @ [ """Band.hats |> Part.mute;;
say "mute" it;;""", "mute"
                """Band.kick |> Part.solo;;
say "solo" it;;""", "solo"
                """Band.bass |> Part.level -3.0<dB>;;
say "level" it;;""", "level"
                """Band.kick |> Part.stop;;
say "stop" it;;""", "stop" ]
        )

    Assert.Equal("", errors.Trim())
    Assert.StartsWith("Landed [(Slot \"bass\"", said "bass" lines)
    Assert.StartsWith("Landed [(Slot \"lead\"", said "lead" lines)
    Assert.StartsWith("Muting (Slot \"hats\", Muted", said "mute" lines)
    Assert.StartsWith("Spotting (Slot \"kick\", InSpot", said "solo" lines)
    Assert.StartsWith("Levelling (Slot \"bass\", -3.0", said "level" lines)
    Assert.StartsWith("Landed [(Slot \"kick\"", said "stop" lines)

[<Fact>]
/// <summary>
/// The lines of sections 5 and 6, typed as the page types them, are accepted: the short names are prepared at home and used on stage, and a switch of three parts lands together.
/// </summary>
let ``the change lines and the short names typed in a child session answer what the session decided`` () =
    let lines, errors =
        typed (
            band
            @ [ """let hatsNow = Band.hats;;
let bassNow = Band.bass;;
let swing = Live.change (Part.swing 58<pct>);;
let stranger = Live.change (Part.mutate 10<pct>);;
let fill = Live.once (Part.turn 2<step>);;
let back1 = Live.undo;;
hatsNow |> swing;;
say "swing" it;;""", "swing"
                """bassNow |> stranger;;
say "stranger" it;;""", "stranger"
                """bassNow |> back1;;
say "back" it;;""", "back"
                """hatsNow |> fill;;
say "fill" it;;""", "fill"
                """132.0<bpm> |> Live.tempo;;
say "tempo" it;;""", "tempo"
                """let drop = [ ("x x x x" |> Hits.on tone) |> Part.into Band.bass; ("x . x ." |> Hits.on tone) |> Part.into Band.kick; ("x x x x" |> Hits.on tone) |> Part.into Band.hats ];;
drop |> Live.switch;;
say "switch" it;;""", "switch" ]
        )

    Assert.Equal("", errors.Trim())
    Assert.StartsWith("Landed [(Slot \"hats\"", said "swing" lines)
    Assert.StartsWith("Landed [(Slot \"bass\"", said "stranger" lines)
    Assert.StartsWith("Landed [(Slot \"bass\"", said "back" lines)
    Assert.StartsWith("Landed [(Slot \"hats\"", said "fill" lines)
    Assert.StartsWith("Retiming", said "tempo" lines)
    Assert.Contains("Slot \"bass\"", said "switch" lines)
    Assert.Contains("Slot \"kick\"", said "switch" lines)
    Assert.Contains("Slot \"hats\"", said "switch" lines)

[<Fact>]
/// <summary>
/// A level where a change of music is wanted is refused by the compiler, as the approved page says, and the session goes on; a swing given in bars is refused with the unit message of the page.
/// </summary>
let ``the compiler refuses a level where a change is wanted and a swing in bars`` () =
    let _, errors =
        typed (
            band
            @ [ """Band.hats |> Live.change (Part.level -3.0<dB>);;
Band.hats |> Live.change (Part.swing 58<bar>);;
say "next" 1;;""", "next" ]
        )

    Assert.Contains("Expecting a", errors)
    Assert.Contains("'Part -> Part'", errors)
    Assert.Contains("The unit of measure 'pct' does not match the unit of measure 'bar'", errors)

[<Fact>]
/// <summary>
/// A name rebound in a later submission does not disturb what plays: the session holds the music, not the name.
/// </summary>
let ``a rebinding of a name in a later submission does not disturb what plays`` () =
    let lines, errors =
        typed (
            band
            @ [ """let hatsNow = Band.hats;;
hatsNow |> Live.change (Part.swing 58<pct>);;
say "before" (moments (), (Home.current ()).Cell.Read().Placements |> Map.toList |> List.map fst);;""", "before"
                """let hatsNow = Band.kick;;
say "after" (moments (), (Home.current ()).Cell.Read().Placements |> Map.toList |> List.map fst);;""", "after" ]
        )

    Assert.Equal("", errors.Trim())
    Assert.Equal(said "before" lines, said "after" lines)
    Assert.StartsWith("(5,", said "after" lines)

[<Fact>]
/// <summary>
/// A text with mistakes played into a place that plays something is declined with every fault, and what plays is untouched.
/// </summary>
let ``a faulty text played in a child session is declined with every fault and changes nothing`` () =
    let lines, errors =
        typed (
            band
            @ [ """say "known" (moments ());;""", "known"
                """"a1 zz . q9" |> Notes.on tone |> Part.play Band.bass;;
say "faulty" it;;
say "same" (moments ());;""", "same" ]
        )

    Assert.Equal("", errors.Trim())
    Assert.StartsWith("Declined [PartFaulty (Slot \"bass\"", said "faulty" lines)
    Assert.Contains("Unreadable", said "faulty" lines)
    Assert.Equal(said "known" lines, said "same" lines)
