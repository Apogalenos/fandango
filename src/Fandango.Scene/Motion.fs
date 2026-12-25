namespace Fandango.Scene

/// <summary>
/// Something that hangs on a spring: where it was when it was last drawn to a place, how fast it went, and where it is drawn.
/// </summary>
type Spring =
    {
        /// Where it was.
        Place: float
        /// How fast it went, in its own measure a second.
        Speed: float
        /// Where it is drawn.
        Aim: float
        /// When that began.
        Since: float
    }

module Motion =

    /// <summary>
    /// How far something is on its way, from nought to one, quick at first and settling at the end.
    /// </summary>
    /// <param name="starts">When it sets out.</param>
    /// <param name="lasts">How long it takes, above nought.</param>
    /// <param name="now">The moment asked about, on the same clock.</param>
    /// <returns>Nought before it sets out, one once it has arrived.</returns>
    /// <example><code>0.2 |> Motion.eased 0.0 0.4</code></example>
    let eased starts lasts now =
        let left = 1.0 - ((now - starts) / lasts |> max 0.0 |> min 1.0)
        1.0 - left * left * left

    /// <summary>
    /// How brightly a note shines: fully as it is struck, less while it is held, and out soon after it ends.
    /// </summary>
    /// <param name="begins">The beat it is struck.</param>
    /// <param name="lasts">How long it is held, in beats.</param>
    /// <param name="beat">The beat asked about.</param>
    /// <returns>The brightness, from nought to one.</returns>
    /// <example><code>1.5 |> Motion.glow 1.0 1.0</code></example>
    let glow begins lasts beat =
        let age = beat - begins
        let held = 1.0 - 0.45 * (min age lasts / max lasts 0.25 |> min 1.0)

        match age < 0.0, age > lasts with
        | true, _ -> 0.0
        | false, false -> held
        | false, true -> held * (1.0 - ((age - lasts) / 0.4 |> min 1.0))

    /// <summary>
    /// How far one of several things has arrived when they set out one after another.
    /// </summary>
    /// <param name="index">Its place, from nought.</param>
    /// <param name="age">The seconds since the first set out.</param>
    /// <returns>From nought to one.</returns>
    /// <example><code>0.3 |> Motion.arrived 2</code></example>
    let arrived index age =
        age |> eased (0.06 * float (min index 12)) 0.45

    let private swings = 12.0

    let private weight = 0.5

    let resting =
        { Place = 0.0
          Speed = 0.0
          Aim = 0.0
          Since = 0.0 }

    /// <summary>
    /// Where something on a spring is at a moment, and how fast it goes. It passes its aim a little, comes back and settles within a second.
    /// </summary>
    /// <param name="now">The moment, on the clock of the spring.</param>
    /// <param name="spring">The spring.</param>
    /// <returns>The place and the speed.</returns>
    /// <remarks>The closed form of a damped spring, so the answer does not depend on how often it is asked for.</remarks>
    /// <example><code>{ Motion.resting with Aim = 1.0 } |> Motion.sprung 0.2</code></example>
    let sprung now spring =
        let age = now - spring.Since |> max 0.0
        let fading, turning = weight * swings, swings * sqrt (1.0 - weight * weight)
        let off = spring.Place - spring.Aim
        let push = (spring.Speed + fading * off) / turning
        let left, along, across = exp (-fading * age), cos (turning * age), sin (turning * age)

        spring.Aim + left * (off * along + push * across),
        left * ((push * turning - fading * off) * along - (off * turning + fading * push) * across)

    /// <summary>
    /// A spring drawn to another place, from where it is and as fast as it goes.
    /// </summary>
    /// <param name="now">The moment, on the clock of the spring.</param>
    /// <param name="aim">The place.</param>
    /// <param name="spring">The spring.</param>
    /// <returns>The spring.</returns>
    /// <example><code>Motion.resting |> Motion.drawn 0.0 1.0 |> Motion.sprung 0.2</code></example>
    let drawn now aim spring =
        let place, speed = spring |> sprung now

        { Place = place
          Speed = speed
          Aim = aim
          Since = now }

    let settled = 1.8
