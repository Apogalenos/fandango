module Fandango.Scene.Tests.DomeTests

open Xunit
open Fandango.Scene

/// <summary>
/// A room of the size of one dot, with the listener at the second dot from the left and from the top.
/// </summary>
/// <returns>The room.</returns>
let private room () = 1.0 |> Dome.behind (1.0, 1.0)

/// <summary>
/// A place of the page is counted as the room counts it, so that a hand on a point of the room is at that point.
/// </summary>
[<Fact>]
let ``a point of the room is under the hand that is on it`` () =
    let room = 40.0 |> Dome.behind (54.0, 100.0)

    for spot in [ 0.0, 0.0, 0.0; 1.0, 0.0, 0.0; -0.4, 1.2, 0.0; 0.3, -0.7, 0.9 ] do
        let point = spot |> Board.seenFrom room.Look
        let across, up = spot |> Dome.point room |> Dome.under room
        Assert.Equal(point.Across, across, 9)
        Assert.Equal(point.Up, up, 9)

/// <summary>
/// Two dots stand beside each other in a character and four under each other, and each character says where it is.
/// </summary>
[<Fact>]
let ``a line is drawn in the raised dots of Braille`` () =
    let line start finish = [ Line(start, finish, 1.0, Inked, 1.0) ] |> Dome.dotted
    Assert.Equal<(int * int * string * Shade) list>([ 0, 0, "⠉", Inked; 1, 0, "⠁", Inked ], line (0.0, 0.0) (2.0, 0.0))
    Assert.Equal<(int * int * string * Shade) list>([ 0, 0, "⡇", Inked; 0, 1, "⠁", Inked ], line (0.0, 0.0) (0.0, 4.0))
    Assert.Equal<(int * int * string * Shade) list>([ 1, 1, "⢀", Inked ], line (3.0, 7.0) (3.0, 7.0))

/// <summary>
/// A sheet is drawn by its edge, back to its first corner, and what has no line is not drawn in dots.
/// </summary>
[<Fact>]
let ``a sheet is closed in dots and a halo is left out`` () =
    let corners = [ 0.0, 0.0; 1.0, 0.0; 1.0, 3.0; 0.0, 3.0 ]
    Assert.Equal<(int * int * string * Shade) list>([ 0, 0, "⣿", Living ], [ Sheet(corners, Floor, Living, 1.0); Halo((9.0, 9.0), 4.0, Living, 1.0) ] |> Dome.dotted)
    Assert.Empty([ Sheet([], Floor, Living, 1.0) ] |> Dome.dotted)
    Assert.NotEmpty(room () |> Dome.ground |> Dome.dotted)

/// <summary>
/// A loudspeaker that sounds is drawn with a halo and with the rounds that leave it, and a channel without a place is not drawn.
/// </summary>
[<Fact>]
let ``only a channel with a place is drawn in the room`` () =
    let board = { BoardTests.board Stopped 0.0 with Rounds = [ 0.5 ] }
    Assert.Empty({ Channel = 0; Where = Low } |> Dome.speaker (room ()) board 1.0)
    Assert.Empty({ Channel = 0; Where = Unstated } |> Dome.speaker (room ()) board 1.0)
    Assert.Equal(3, { Channel = 0; Where = At(0.0, 1.0, 0.0) } |> Dome.speaker (room ()) board 1.0 |> List.length)
    Assert.Equal(4, { Channel = 0; Where = At(0.0, 0.5, 0.8) } |> Dome.speaker (room ()) board 1.0 |> List.length)
