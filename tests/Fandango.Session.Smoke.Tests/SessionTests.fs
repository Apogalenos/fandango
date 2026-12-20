module Fandango.Session.Smoke.Tests.SessionTests

open Xunit
open Fandango.Session.Smoke.Tests.ChildSession

let private limit = 120

/// <summary>
/// Feeds a child its steps and then ends its session, or fails the test with what the child printed.
/// </summary>
/// <param name="steps">The submissions and the names their answers are waited for under.</param>
/// <param name="ending">How the session ends once every step has answered.</param>
/// <returns>The exit code, every line the child printed and its error output.</returns>
let private session steps ending =
    let child = start ()

    match converse limit steps child with
    | Error waited -> failwith (failure waited child)
    | Ok lines ->
        match ending lines child with
        | Finished(code, all, errors) -> code, all, errors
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

/// <summary>
/// A sawtooth note played in the first submission returns Ok with the package loaded from the folder feed and the device simulated.
/// </summary>
[<Fact>]
let ``the package loads and a sawtooth note plays on the simulated device returning Ok`` () =
    let code, lines, _ =
        session [ """say "played" (Synth.sawNote A4 |> Audio.play);;""", "played" ] (close limit)

    Assert.Equal("Ok ()", said "played" lines)
    Assert.Equal(1, code)

/// <summary>
/// A player started by one submission accepts an event sent by a later one, and the event is applied.
/// </summary>
[<Fact>]
let ``a player started by one submission is still running at a later one and applies what it is sent`` () =
    let _, lines, _ =
        session
            [ "let player = startedPlayer ();;\nsay \"started\" \"yes\";;", "started"
              """say "sent" (Player.send [ secondStart 2000L ] player);;""", "sent"
              """say "applied" (appliedSequences 100 99L player);;""", "applied" ]
            (close limit)

    Assert.Equal("Ok ()", said "sent" lines)
    Assert.Contains("99L", said "applied" lines)

/// <summary>
/// A player stored in a cell the runtime holds still takes events after the user's name for it is bound to something else.
/// </summary>
[<Fact>]
let ``a value held outside the user's names outlives the rebinding of the name that made it`` () =
    let _, lines, _ =
        session
            [ "let player = startedPlayer ();;\nAppDomain.CurrentDomain.SetData(\"player\", box player);;\nsay \"kept\" \"yes\";;", "kept"
              "let player = \"rebound\";;\nsay \"rebound\" player;;", "rebound"
              """say "sentToKept" (Player.send [ secondStart 4000L ] (AppDomain.CurrentDomain.GetData "player" |> unbox<Player>));;""", "sentToKept"
              """say "stopped" (Player.stop (AppDomain.CurrentDomain.GetData "player" |> unbox<Player>) |> Result.map ignore);;""", "stopped" ]
            (close limit)

    Assert.Equal("\"rebound\"", said "rebound" lines)
    Assert.Equal("Ok ()", said "sentToKept" lines)
    Assert.Equal("Ok ()", said "stopped" lines)

/// <summary>
/// Closing the standard input ends the session: a handler for the end of the process stops the player and F# Interactive leaves with the exit code one.
/// </summary>
[<Fact>]
let ``closing standard input ends the session and a handler for process exit stops the player`` () =
    let code, lines, _ =
        session
            [ "let player = startedPlayer ();;\nAppDomain.CurrentDomain.ProcessExit.Add(fun _ -> say \"stoppedAtExit\" (Player.stop player |> Result.map ignore));;\nsay \"armed\" \"yes\";;", "armed" ]
            (close limit)

    Assert.Equal("Ok ()", said "stoppedAtExit" lines)
    Assert.Equal(1, code)

/// <summary>
/// A failure of work run in the background and named by its type comes back as a value, and the session answers the next submission.
/// </summary>
[<Fact>]
let ``an exception inside background work becomes a value and the session survives`` () =
    let _, lines, _ =
        session
            [ "let background = inBackground (fun () -> invalidOp \"background work failed\" |> ignore);;\nsay \"background\" background.Result;;", "background"
              """say "alive" "yes";;""", "alive" ]
            (close limit)

    Assert.Equal("Error \"background work failed\"", said "background" lines)
    Assert.Equal("\"yes\"", said "alive" lines)

/// <summary>
/// An exception on a thread the user starts and nobody guards ends the whole process, whatever F# Interactive was doing.
/// </summary>
[<Fact>]
let ``an exception on a thread nobody guards ends the process`` () =
    let fault = "let thread = Threading.Thread(Threading.ThreadStart(fun () -> invalidOp \"on a thread nobody guards\"));;\nthread.Start();;"

    let code, _, errors =
        session
            []
            (fun lines child ->
                submit fault child
                dies limit lines child)

    Assert.Contains("Unhandled exception", errors)
    Assert.NotEqual(0, code)

/// <summary>
/// What a simulated device was handed while a player played the one-note piece is, sample by sample, the offline render of the same piece.
/// </summary>
[<Fact>]
let ``what the simulated device receives equals the offline render bit for bit`` () =
    let script =
        "let finished, stopped, length, received = receivedFromDevice ();;\nlet offline = renderedOffline ();;\n"
        + "say \"asked\" finished;;\nsay \"stopped\" stopped;;\nsay \"length\" length;;\nsay \"offline\" (Array.length offline);;\nsay \"received\" (Array.length received);;\n"
        + "say \"bitsEqual\" (Array.take length received |> Array.map BitConverter.SingleToInt32Bits = (offline |> Array.map BitConverter.SingleToInt32Bits));;\n"
        + "say \"restSilent\" (received |> Array.skip length |> Array.forall (fun sample -> BitConverter.SingleToInt32Bits sample = 0));;"

    let _, lines, _ = session [ script, "restSilent" ] (close limit)
    let byHand = int ((0.5 + 0.05 + 0.5) * 48000.0)
    Assert.Equal("true", said "asked" lines)
    Assert.Equal("Ok ()", said "stopped" lines)
    Assert.Equal(string byHand, said "length" lines)
    Assert.Equal(string byHand, said "offline" lines)
    Assert.Equal(string (512 * ((byHand + 511) / 512)), said "received" lines)
    Assert.Equal("true", said "bitsEqual" lines)
    Assert.Equal("true", said "restSilent" lines)
