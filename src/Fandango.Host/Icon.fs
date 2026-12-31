namespace Fandango.Host

open Avalonia
open Avalonia.Media
open Avalonia.Media.Immutable

/// <summary>
/// The signs that stand on buttons in place of words.
/// </summary>
[<RequireQualifiedAccess>]
type Icon =
    | Before
    | After
    | Cross
    | Back
    | Less
    | More
    | Accented
    | Resting
    | Ended
    | Struck
    | Above
    | Behind
    | Stacked
    | Apart
    | Pin

/// <summary>
/// What stands on a button.
/// </summary>
type Label =
    | Worded of string
    | Drawn of Icon
    | Both of Icon * string

module Icon =

    let private grid = 24.0

    let private heavy = 2.6

    /// <summary>
    /// The outline of a sign, as the path of an SVG picture of twenty-four by twenty-four.
    /// </summary>
    /// <param name="icon">The sign.</param>
    /// <returns>The path.</returns>
    /// <example><code>Icon.Cross |> Icon.path</code></example>
    let path icon =
        match icon with
        | Icon.Before -> "M15,4.5 L7.5,12 L15,19.5"
        | Icon.After -> "M9,4.5 L16.5,12 L9,19.5"
        | Icon.Cross -> "M5.5,5.5 L18.5,18.5 M18.5,5.5 L5.5,18.5"
        | Icon.Back -> "M8.5,4 L3.5,9 L8.5,14 M3.5,9 H14.5 A5.5,5.5 0 0 1 14.5,20 H9"
        | Icon.Less -> "M4.5,12 H19.5"
        | Icon.More -> "M4.5,12 H19.5 M12,4.5 V19.5"
        | Icon.Accented -> "M4.5,6 L19.5,12 L4.5,18"
        | Icon.Resting -> "M9,3.5 L15,10 L9.5,14 L15,19.5 M15,19.5 C10,16.5 7.5,18.5 11,22"
        | Icon.Ended -> "M6,6 H18 V18 H6 Z"
        | Icon.Struck -> "M12,3.5 A8.5,8.5 0 1 1 11.99,3.5 Z M12,11 A1,1 0 1 1 11.99,11 Z"
        | Icon.Stacked -> "M4,6 H20 M4,12 H20 M4,18 H20"
        | Icon.Apart -> "M3.5,8 H8.5 V16 H3.5 Z M12,4 H20.5 M12,12 H20.5 M12,20 H20.5"
        | Icon.Pin -> "M8,3.5 H16 M9.5,3.5 V10 L6.5,14 H17.5 L14.5,10 V3.5 M12,14 V21"
        | Icon.Above -> "M12,3.5 A8.5,8.5 0 1 1 11.99,3.5 Z M12,3.5 V20.5 M3.5,12 H20.5"
        | Icon.Behind -> "M3.5,16 A8.5,10 0 0 1 20.5,16 M3.5,16 A8.5,3.5 0 0 0 20.5,16 A8.5,3.5 0 0 0 3.5,16"

    /// <summary>
    /// Draws a sign.
    /// </summary>
    /// <param name="size">How large it is.</param>
    /// <param name="paint">What it is drawn with.</param>
    /// <param name="middle">Its middle.</param>
    /// <param name="icon">The sign.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Icon.drawn 20.0 ink (Point(40.0, 20.0)) Icon.Cross</code></example>
    let drawn size paint middle icon drawing =
        let drawing = drawing :> DrawingContext
        let corner = Point.op_Subtraction (middle, Point(size / 2.0, size / 2.0))
        use _ = drawing.PushTransform(Matrix.CreateScale(size / grid, size / grid) * Matrix.CreateTranslation(corner.X, corner.Y))
        drawing.DrawGeometry(null, ImmutablePen(brush = paint, thickness = heavy, lineCap = PenLineCap.Round, lineJoin = PenLineJoin.Round), Geometry.Parse(path icon))
