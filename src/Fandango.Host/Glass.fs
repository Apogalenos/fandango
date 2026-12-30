namespace Fandango.Host

open System
open Avalonia
open Avalonia.Media
open Avalonia.Platform
open Avalonia.Rendering.SceneGraph
open Avalonia.Skia
open SkiaSharp

/// <summary>
/// A piece of thick clear glass over whatever is drawn behind it.
/// </summary>
type Pane =
    {
        /// Where it lies.
        Box: Rect
        /// How round its corners are.
        Round: float
        /// Where the light stands.
        Light: Point
        /// The colour it is stained with.
        Stain: Color
        /// How strongly it is stained, from nought to one.
        Density: float
        /// The colour it glows with, and how strongly, from nought to one.
        Glow: Color * float
        /// How much of it is there, from nought to one.
        Presence: float
    }

module Glass =

    let shade = 30.0

    let private written =
        """
uniform shader behind;
uniform float4 box;
uniform float radius;
uniform float unit;
uniform float density;
uniform float presence;
uniform float taps;
uniform float2 light;
uniform float4 stain;
uniform float4 glow;

float field(float2 at) {
    float2 corner = abs(at - box.xy - box.zw * 0.5) - box.zw * 0.5 + radius;
    return length(max(corner, float2(0.0))) + min(max(corner.x, corner.y), 0.0) - radius;
}

float4 soft(float2 at, float reach) {
    float4 sum = behind.eval(at);
    float total = 1.0;
    for (int turn = 1; turn < 40; turn++) {
        if (float(turn) >= taps) { break; }
        float share = float(turn) / taps;
        float angle = float(turn) * 2.399963;
        float weight = 1.0 - 0.7 * share;
        sum += behind.eval(at + reach * sqrt(share) * float2(cos(angle), sin(angle))) * weight;
        total += weight;
    }
    return sum / total;
}

half4 main(float2 at) {
    float4 bare = behind.eval(at);
    float away = field(at);
    float inside = clamp(0.5 - away, 0.0, 1.0);
    float under = max(field(at - float2(0.0, 7.0 * unit)), 0.0) / (10.0 * unit);
    float shadow = mix(0.38, 0.17, dot(stain.rgb, float3(0.333))) * exp(-0.5 * under * under) * presence;
    float4 shaded = bare * (1.0 - shadow) + float4(0.0, 0.0, 0.0, shadow);
    if (inside <= 0.0) { return half4(shaded); }

    float2 normal = normalize(float2(field(at + float2(1.0, 0.0)) - field(at - float2(1.0, 0.0)), field(at + float2(0.0, 1.0)) - field(at - float2(0.0, 1.0))) + 0.0001);
    float depth = max(-away, 0.0) / unit;
    float slope = pow(clamp(1.0 - depth / 15.0, 0.0, 1.0), 2.2);
    float2 bent = -normal * slope * 26.0 * unit;
    float reach = mix(7.0, 0.8, slope) * unit;
    float4 seen = soft(at + bent, reach);
    if (slope > 0.01) {
        seen.r = behind.eval(at + bent * 0.86).r * slope + seen.r * (1.0 - slope);
        seen.b = behind.eval(at + bent * 1.14).b * slope + seen.b * (1.0 - slope);
    }

    float4 body = mix(seen, float4(stain.rgb, 1.0), density * (1.0 - 0.55 * slope));
    float2 lamp = normalize(light - box.xy - box.zw * 0.5 + 0.0001);
    float facing = dot(normal, lamp);
    float edge = exp(-depth / 1.1);
    float bright = edge * (0.16 + 0.85 * pow(max(facing, 0.0), 2.5) + 0.42 * pow(max(-facing, 0.0), 3.0));
    float inner = exp(-depth / 5.0) * 0.10 * max(facing, 0.0);
    float2 spot = (at - light) / (70.0 * unit);
    float sheen = 0.11 * exp(-0.5 * dot(spot, spot)) + 0.05 * (1.0 - (at.y - box.y) / box.w);
    float lit = clamp(bright + inner + sheen, 0.0, 1.0);
    body = body * (1.0 - lit) + float4(lit);
    float halo = glow.a * (0.55 * exp(-depth / 9.0) + 0.05);
    body = body * (1.0 - halo) + float4(glow.rgb * halo, halo);
    return half4(mix(bare, mix(shaded, body, inside), presence));
}
"""

    let private effect =
        lazy
            (match SKRuntimeEffect.CreateShader written with
             | null, faults -> Error faults
             | made, _ -> Ok made)

    /// <summary>
    /// The faults of the shader, on a machine that cannot run it.
    /// </summary>
    /// <returns>The faults, or nothing.</returns>
    /// <example><code>Glass.refused ()</code></example>
    let refused () =
        match effect.Force() with
        | Ok _ -> None
        | Error faults -> Some faults

    /// <summary>
    /// The four parts of a colour from nought to one.
    /// </summary>
    /// <param name="strength">What its own opacity is multiplied by.</param>
    /// <param name="colour">The colour, its opacity, red, green and blue in one number.</param>
    /// <returns>Red, green, blue and opacity.</returns>
    let private parts strength colour =
        [| 16; 8; 0 |]
        |> Array.map (fun place -> float ((colour >>> place) &&& 255u) / 255.0)
        |> fun three -> Array.append three [| strength |]

    /// <summary>
    /// Draws a pane over what the canvas holds: bent and split in colours at the rim, blurred further in, lit from one side.
    /// </summary>
    /// <param name="pane">The pane.</param>
    /// <param name="made">The shader.</param>
    /// <param name="lease">The canvas.</param>
    let private bending pane made lease =
        let lease = lease :> ISkiaSharpApiLease
        let canvas = lease.SkCanvas
        let matrix = canvas.TotalMatrix
        let place left top right bottom = matrix.MapRect(SKRect(float32 left, float32 top, float32 right, float32 bottom))
        let unit = matrix.MapRadius 1.0f |> float
        let around = pane.Box.Inflate shade
        let whole = SKRectI.Intersect(place around.Left around.Top around.Right around.Bottom |> SKRectI.Ceiling, canvas.DeviceClipBounds)

        match whole.IsEmpty, lease.SkSurface |> Option.ofObj with
        | false, Some surface ->
            use image = surface.Snapshot whole
            use behind = image.ToShader(SKShaderTileMode.Clamp, SKShaderTileMode.Clamp, SKSamplingOptions SKFilterMode.Linear, SKMatrix.CreateTranslation(float32 whole.Left, float32 whole.Top))
            use children = new SKRuntimeEffectChildren(made)
            children.Add("behind", Nullable(new SKRuntimeEffectChild(behind)))
            use uniforms = new SKRuntimeEffectUniforms(made)
            let box = place pane.Box.Left pane.Box.Top pane.Box.Right pane.Box.Bottom
            let light = matrix.MapPoint(float32 pane.Light.X, float32 pane.Light.Y)
            let several name values = uniforms.Add(name, SKRuntimeEffectUniform.op_Implicit (Array.map float32 values))
            let one name value = uniforms.Add(name, SKRuntimeEffectUniform.op_Implicit (float32 value))
            several "box" ([| box.Left; box.Top; box.Width; box.Height |] |> Array.map float)
            several "light" [| float light.X; float light.Y |]
            several "stain" (pane.Stain.ToUInt32() |> parts 1.0)
            several "glow" ((fst pane.Glow).ToUInt32() |> parts (snd pane.Glow))
            one "radius" (pane.Round * unit)
            one "unit" unit
            one "density" pane.Density
            one "presence" pane.Presence

            one
                "taps"
                (match lease.GrContext with
                 | null -> 14.0
                 | _ -> 40.0)

            use shader = made.ToShader(uniforms, children)
            use paint = new SKPaint(Shader = shader, BlendMode = SKBlendMode.Src)
            canvas.Save() |> ignore
            canvas.ResetMatrix()
            canvas.DrawRect(SKRect.op_Implicit whole, paint)
            canvas.Restore()
        | true, _
        | false, None -> ()

    /// <summary>
    /// Draws a plain pane, on a machine that cannot bend what lies behind.
    /// </summary>
    /// <param name="pane">The pane.</param>
    /// <param name="drawing">What is drawn on.</param>
    let private plain pane drawing =
        let drawing = drawing :> DrawingContext
        let brush = Immutable.ImmutableSolidColorBrush(pane.Stain, 0.94 * pane.Presence)
        let rim = Immutable.ImmutablePen(Immutable.ImmutableSolidColorBrush(Colors.White, 0.35 * pane.Presence), 1.0)
        drawing.DrawRectangle(brush, rim, pane.Box, pane.Round, pane.Round, BoxShadows.Parse "0 7 20 0 #50000000")

    /// <summary>
    /// The drawing of a pane.
    /// </summary>
    /// <param name="area">What may be drawn on.</param>
    /// <param name="pane">The pane.</param>
    /// <param name="made">The shader.</param>
    /// <returns>The drawing. It is done on the thread that renders.</returns>
    let private operation area pane made =
        { new ICustomDrawOperation with
            /// <summary>
            /// What it draws on.
            /// </summary>
            member _.Bounds = area

            /// <summary>
            /// Whether a point lies on it.
            /// </summary>
            /// <param name="place">The point.</param>
            /// <returns>Whether it does.</returns>
            member _.HitTest(place: Point) = pane.Box.Contains place

            /// <summary>
            /// Draws it.
            /// </summary>
            /// <param name="context">What is drawn on.</param>
            member _.Render context =
                context.TryGetFeature<ISkiaSharpApiLeaseFeature>()
                |> Option.ofObj
                |> Option.iter (fun feature ->
                    use lease = feature.Lease()
                    lease |> bending pane made)

            /// <summary>
            /// Whether another drawing is the same. None is, so that it is drawn at every frame.
            /// </summary>
            /// <param name="_other">The other.</param>
            /// <returns>Never.</returns>
            member _.Equals _other = false

            /// <summary>
            /// Holds nothing.
            /// </summary>
            member _.Dispose() = () }

    /// <summary>
    /// Draws a pane over everything drawn before it.
    /// </summary>
    /// <param name="pane">The pane.</param>
    /// <param name="drawing">What is drawn on.</param>
    /// <example><code>drawing |> Glass.drawn pane</code></example>
    let drawn pane drawing =
        match effect.Force() with
        | Ok made -> (drawing :> DrawingContext).Custom(operation (pane.Box.Inflate shade) pane made)
        | Error _ -> drawing |> plain pane
