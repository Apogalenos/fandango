namespace Fandango.Kernel

open System.Numerics
open Fonia
open Fonia.Music

/// <summary>
/// A pattern: what happens, and when, as plain data. It holds no function, so equality and hashing work on it whenever
/// they work on its values, and asking it what happens in a stretch of time is a pure function of the data.
/// </summary>
type Pattern<'a> =
    | Nothing
    | Rest of Length
    | Value of 'a * Length
    | InOrder of Pattern<'a> list
    | Together of Pattern<'a> list
    | Fitted of Length * Pattern<'a>
    | Shifted of Rational * Pattern<'a>
    | Repeated of Count * Pattern<'a>
    | Forever of Pattern<'a>
    | Turned of Rational * Pattern<'a>
    | Gated of Rational * Length option * Pattern<'a>
    | Slipped of Rational * Length * Pattern<'a>
    | Excerpt of Rational * Length * Pattern<'a>
    | Chosen of Choice<'a> * Pattern<'a>
    | Steered of (Rational * Act) list * Pattern<'a>
    | Mannered of Manner * Pattern<'a>

/// <summary>
/// What a leaf makes while a pattern is asked: a sound together with the value that came before it in its round, or a silence that the choices of chance may fill.
/// </summary>
type private Slot<'a> =
    | Sounding of value: 'a * before: Lazy<'a>
    | Silent

/// <summary>
/// Where in the data the query has got to, handed down from the root: the steps taken, the start inside the round of the
/// leaf about to be reached, and how much the fits above it have stretched time.
/// </summary>
type private Context<'a> =
    {
        /// The seed of chance, handed down for the choices below.
        Seed: Seed
        /// The steps taken from the root, innermost first.
        Steps: PathStep list
        /// The beat inside the round at which what lies below starts, before any move.
        Base: Rational
        /// The factor by which the fits above stretch the beats of what lies below.
        Factor: Rational
        /// The values of the leaves of the round in data order, read only when a mutation asks for the value before a note.
        Ring: Lazy<'a array>
        /// How many leaves with a value came before what lies below, inside the round.
        Index: int
    }

module Pattern =

    /// <summary>
    /// A silence of a length.
    /// </summary>
    /// <param name="length">The length.</param>
    /// <returns>The pattern.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.map Pattern.rest</code></example>
    let rest length = Rest length

    /// <summary>
    /// A value that lasts a length.
    /// </summary>
    /// <param name="value">The value.</param>
    /// <param name="length">The length.</param>
    /// <returns>The pattern.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.map (Pattern.value 'a')</code></example>
    let value value length = Value(value, length)

    /// <summary>
    /// What an in-order of two extents reaches: the lengths add, and nothing follows an endless one.
    /// </summary>
    /// <param name="first">The extent of what comes first.</param>
    /// <param name="second">The extent of what comes after.</param>
    /// <returns>The extent of both.</returns>
    let private followedBy first second =
        match first, second with
        | Empty, other
        | other, Empty -> other
        | Endless, Finite _
        | Endless, Endless
        | Finite _, Endless -> Endless
        | Finite one, Finite other -> Finite(Length.add one other)

    /// <summary>
    /// What a stack of two extents reaches: the longer, and endless when either is.
    /// </summary>
    /// <param name="first">The extent of one voice.</param>
    /// <param name="second">The extent of the other.</param>
    /// <returns>The extent of both.</returns>
    let private alongside first second =
        match first, second with
        | Empty, other
        | other, Empty -> other
        | Endless, Finite _
        | Endless, Endless
        | Finite _, Endless -> Endless
        | Finite one, Finite other -> Finite(Length.longer one other)

    /// <summary>
    /// The smallest whole number of times a length goes over a dividend, rounded up.
    /// </summary>
    /// <param name="dividend">The dividend, above nought.</param>
    /// <param name="divisor">The length divided by.</param>
    /// <returns>The least whole number not below the quotient.</returns>
    let private ceilingQuotient dividend divisor =
        BigInteger.Negate(Time.floor (Time.negate dividend) divisor)

    /// <summary>
    /// How far a slipped pattern reaches, from the reach of what is slipped: the end of the last group that holds anything, counting groups from nought.
    /// </summary>
    /// <param name="step">The distance each group is moved further.</param>
    /// <param name="every">The length of a group.</param>
    /// <param name="reach">The reach of the pattern slipped.</param>
    /// <returns>The reach of the slipped pattern.</returns>
    let private slippedReach step every reach =
        match reach with
        | Empty -> Empty
        | Endless -> Endless
        | Finite(Length.Duration length) ->
            let (Length.Duration size) = every

            let groups =
                match Length.make (Time.minus size step), Length.make (Time.minus step size) with
                | Ok gain, _ -> Some(ceilingQuotient length gain)
                | Error _, Ok overshoot -> Some(ceilingQuotient size overshoot)
                | Error _, Error _ -> None

            match groups |> Option.map (fun count -> Length.make (Time.times (Rational.ofInteger count) size)) with
            | Some(Ok reached) -> Finite reached
            | Some(Error _)
            | None -> Endless

    /// <summary>
    /// How far a pattern reaches in time, found from its data.
    /// </summary>
    /// <param name="pattern">The pattern.</param>
    /// <returns>No extent for the empty pattern, a length for a finite one, and endless for one that repeats for ever.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.map (Pattern.value 'a' >> Pattern.extent)</code></example>
    let rec extent pattern =
        match pattern with
        | Nothing -> Empty
        | Rest length
        | Value(_, length) -> Finite length
        | InOrder children -> children |> List.map extent |> List.fold followedBy Empty
        | Together children -> children |> List.map extent |> List.fold alongside Empty
        | Fitted(length, _) -> Finite length
        | Shifted(distance, inner) ->
            match extent inner, Length.make distance with
            | Finite length, Ok moved -> Finite(Length.add moved length)
            | Finite length, Error _ -> Finite length
            | Empty, _ -> Empty
            | Endless, _ -> Endless
        | Repeated(count, inner) ->
            match extent inner with
            | Finite length -> Finite(Length.repeated count length)
            | Empty -> Empty
            | Endless -> Endless
        | Forever _ -> Endless
        | Turned(_, inner) -> extent inner
        | Gated(_, until, inner) ->
            match extent inner, until with
            | Empty, _ -> Empty
            | Endless, None -> Endless
            | Endless, Some length -> Finite length
            | Finite length, None -> Finite length
            | Finite length, Some stop -> Finite(Length.shorter length stop)
        | Slipped(step, every, inner) -> slippedReach step every (extent inner)
        | Excerpt(_, length, _) -> Finite length
        | Chosen(_, inner)
        | Steered(_, inner)
        | Mannered(_, inner) -> extent inner

    /// <summary>
    /// The parts of a pattern that is put in order after others: its own parts when it is itself in order, none when it is empty.
    /// </summary>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The parts.</returns>
    let private partsInOrder pattern =
        match pattern with
        | InOrder inner -> inner
        | Nothing -> []
        | Rest _
        | Value _
        | Together _
        | Fitted _
        | Shifted _
        | Repeated _
        | Forever _
        | Turned _
        | Gated _
        | Slipped _
        | Excerpt _
        | Chosen _
        | Steered _
        | Mannered _ -> [ pattern ]

    /// <summary>
    /// The parts of a pattern that is put together with others: its own parts when it is itself together, none when it is empty.
    /// </summary>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The parts.</returns>
    let private partsTogether pattern =
        match pattern with
        | Together inner -> inner
        | Nothing -> []
        | Rest _
        | Value _
        | InOrder _
        | Fitted _
        | Shifted _
        | Repeated _
        | Forever _
        | Turned _
        | Gated _
        | Slipped _
        | Excerpt _
        | Chosen _
        | Steered _
        | Mannered _ -> [ pattern ]

    /// <summary>
    /// Patterns one after the other, each starting where the one before ends.
    /// </summary>
    /// <param name="patterns">The patterns.</param>
    /// <returns>The pattern; nested orders and empty parts are flattened away, and what follows an endless part is unreachable and left out.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.map (fun one -> Pattern.inOrder [ Pattern.value 'a' one; Pattern.rest one ])</code></example>
    let inOrder patterns =
        let parts = patterns |> List.collect partsInOrder
        let reachable = parts |> List.takeWhile (fun part -> extent part <> Endless)
        let kept = reachable @ (parts |> List.skip (List.length reachable) |> List.truncate 1)

        match kept with
        | [] -> Nothing
        | [ single ] -> single
        | several -> InOrder several

    /// <summary>
    /// Patterns that all start at the same time.
    /// </summary>
    /// <param name="patterns">The patterns.</param>
    /// <returns>The pattern; nested stacks and empty parts are flattened away.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.map (fun one -> Pattern.together [ Pattern.value 'a' one; Pattern.value 'b' one ])</code></example>
    let together patterns =
        match patterns |> List.collect partsTogether with
        | [] -> Nothing
        | [ single ] -> single
        | several -> Together several

    /// <summary>
    /// A pattern moved later in time.
    /// </summary>
    /// <param name="distance">The distance in beats; below nought only for an endless pattern, which has no start.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The moved pattern, or the fault when a finite pattern would start before nought.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Pattern.shifted (Time.ofInt 2) (Pattern.value 'a' one))</code></example>
    let shifted distance pattern =
        let total, inner =
            match pattern with
            | Shifted(before, under) -> Time.plus distance before, under
            | Nothing
            | Rest _
            | Value _
            | InOrder _
            | Together _
            | Fitted _
            | Repeated _
            | Forever _
            | Turned _
            | Gated _
            | Slipped _
            | Excerpt _
            | Chosen _
            | Steered _
            | Mannered _ -> distance, pattern

        match extent inner, Rational.compare total Rational.zero with
        | Empty, _ -> Ok Nothing
        | _, 0 -> Ok inner
        | Finite _, -1 -> Error ShiftBeforeZero
        | Finite _, _
        | Endless, _ -> Ok(Shifted(total, inner))

    /// <summary>
    /// A finite pattern stretched or squeezed to a length.
    /// </summary>
    /// <param name="length">The length it takes.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The fitted pattern, or the fault when the pattern is endless.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Pattern.fitted one (Pattern.value 'a' one))</code></example>
    let fitted length pattern =
        let inner =
            match pattern with
            | Fitted(_, under) -> under
            | Nothing
            | Rest _
            | Value _
            | InOrder _
            | Together _
            | Shifted _
            | Repeated _
            | Forever _
            | Turned _
            | Gated _
            | Slipped _
            | Excerpt _
            | Chosen _
            | Steered _
            | Mannered _ -> pattern

        match extent inner with
        | Empty -> Ok Nothing
        | Endless -> Error EndlessPattern
        | Finite natural when natural = length -> Ok inner
        | Finite _ -> Ok(Fitted(length, inner))

    /// <summary>
    /// A finite pattern played a number of times, one after the other.
    /// </summary>
    /// <param name="count">The number of times.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The repeated pattern, or the fault when the pattern is endless.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Count.make 3 |> Result.bind (fun three -> Pattern.repeated three (Pattern.value 'a' one)))</code></example>
    let repeated count pattern =
        match extent pattern with
        | Empty -> Ok Nothing
        | Endless -> Error EndlessPattern
        | Finite _ -> Ok(Repeated(count, pattern))

    /// <summary>
    /// A finite pattern played again and again in both directions of time, so that moving it is a phase shift and leaves no gap.
    /// </summary>
    /// <param name="pattern">The pattern, which must have a length.</param>
    /// <returns>The endless pattern, or the fault when the pattern has no length or is endless already.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Pattern.forever (Pattern.value 'a' one))</code></example>
    let forever pattern =
        match extent pattern with
        | Empty -> Error NoLength
        | Endless -> Error EndlessPattern
        | Finite _ -> Ok(Forever pattern)

    /// <summary>
    /// A finite pattern turned like a wheel: everything moves later and what passes the end comes round to the start.
    /// </summary>
    /// <param name="distance">The distance in beats, any sign; it is taken modulo the length of the pattern.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The turned pattern, or the fault when the pattern is endless. A note that crosses the end is split into two events, each with its own onset.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Pattern.turned (Time.ofInt 1) (Pattern.value 'a' one))</code></example>
    let turned distance pattern =
        match extent pattern with
        | Empty -> Ok Nothing
        | Endless -> Error EndlessPattern
        | Finite length ->
            match Time.modulo distance length with
            | amount when amount = Rational.zero -> Ok pattern
            | amount -> Ok(Turned(amount, pattern))

    /// <summary>
    /// A pattern heard only between two moments of absolute time; entering late does not restart it.
    /// </summary>
    /// <param name="from">The moment from which it is heard.</param>
    /// <param name="until">The moment from which it is not heard any more, if there is one.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The gated pattern, which is empty when nothing can be heard. A gate with an end is as long as the end.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Pattern.forever (Pattern.value 'a' one)) |> Result.map (Pattern.gated (Time.ofInt 4) None)</code></example>
    let gated from until pattern =
        match extent pattern, until with
        | Empty, _ -> Nothing
        | Finite _, None
        | Endless, None -> Gated(from, None, pattern)
        | Finite _, Some stop
        | Endless, Some stop ->
            match Length.make stop with
            | Ok length when Time.below from stop -> Gated(from, Some length, pattern)
            | Ok _
            | Error _ -> Nothing

    /// <summary>
    /// A pattern that is let go a step further after every group of beats, so that it comes later and later; a whole that crosses a multiple of the group is cut there.
    /// </summary>
    /// <param name="step">The distance each group is moved further than the one before, in beats.</param>
    /// <param name="every">The length of a group, above nought.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The slipped pattern, or the fault when the group is not above nought. A finite pattern is slipped from time nought on.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Pattern.forever (Pattern.value 'a' one)) |> Result.bind (Pattern.slipped (Time.ofInt 1) (Time.ofInt 4))</code></example>
    let slipped step every pattern =
        match Length.make every, extent pattern with
        | Error _, _ -> Error EveryNotAboveZero
        | Ok _, Empty -> Ok Nothing
        | Ok length, Finite _
        | Ok length, Endless -> Ok(Slipped(step, length, pattern))

    /// <summary>
    /// A window of a pattern, moved to start at nought, with the identity of its events unchanged.
    /// </summary>
    /// <param name="from">Where the window starts in the pattern.</param>
    /// <param name="length">How long the window is, which is the length of the result.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The excerpt, or the fault when the window of a finite pattern is not inside it. An endless pattern can be excerpted anywhere.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Pattern.forever (Pattern.value 'a' one) |> Result.bind (Pattern.excerpt (Time.ofInt 4) one))</code></example>
    let excerpt from length pattern =
        match extent pattern with
        | Empty -> Error ExcerptBeyond
        | Endless -> Ok(Excerpt(from, length, pattern))
        | Finite(Length.Duration size) ->
            let (Length.Duration wanted) = length

            match Time.atMost Rational.zero from && Time.atMost (Time.plus from wanted) size with
            | true -> Ok(Excerpt(from, length, pattern))
            | false -> Error ExcerptBeyond

    /// <summary>
    /// The lengths of every leaf of a pattern, scaled through the fits above them.
    /// </summary>
    /// <param name="factor">The factor the fits above have already applied.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The scaled lengths of the rests and values.</returns>
    let rec private leafLengths factor pattern =
        match pattern with
        | Nothing -> []
        | Rest(Length.Duration length)
        | Value(_, Length.Duration length) -> [ Time.times factor length ]
        | InOrder children
        | Together children -> children |> List.collect (leafLengths factor)
        | Fitted(Length.Duration length, inner) ->
            match extent inner with
            | Finite natural -> leafLengths (Time.times factor (Time.over length natural)) inner
            | Empty
            | Endless -> []
        | Shifted(_, inner)
        | Repeated(_, inner)
        | Forever inner
        | Turned(_, inner)
        | Gated(_, _, inner)
        | Slipped(_, _, inner)
        | Excerpt(_, _, inner)
        | Chosen(_, inner)
        | Steered(_, inner)
        | Mannered(_, inner) -> leafLengths factor inner

    /// <summary>
    /// The natural step of a pattern: the greatest length that goes into the length of every rest and value a whole number of times.
    /// </summary>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The step, or nothing when the pattern has no leaf.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.map (fun one -> Pattern.grid (Pattern.value 'a' one))</code></example>
    let grid pattern =
        leafLengths (Time.ofInt 1) pattern
        |> List.fold Fractions.gcd Rational.zero
        |> Length.make
        |> Result.toOption

    /// <summary>
    /// The results of a list in one result: the list when all are good, the first fault otherwise.
    /// </summary>
    /// <param name="results">The results.</param>
    /// <returns>The values together, or the first fault.</returns>
    let private allGood results =
        List.foldBack
            (fun result collected ->
                match result, collected with
                | Ok one, Ok rest -> Ok(one :: rest)
                | Error fault, _
                | _, Error fault -> Error fault)
            results
            (Ok [])

    /// <summary>
    /// A choice of chance or groove made over a pattern.
    /// </summary>
    /// <param name="choice">The choice.</param>
    /// <param name="pattern">The pattern; a choice over a stack is made on each voice, so that each has the grid of its own.</param>
    /// <returns>The chosen pattern, the pattern itself when it has no leaf, or the fault when the choice is not valid.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Percent.make 58 |> Result.bind (fun share -> Pattern.chosen (Swing share) (Pattern.value 'a' one)))</code></example>
    let rec chosen choice pattern =
        let valid =
            match choice with
            | ChanceAt(index, _) when index < 1 -> Error(StepBelowOne index)
            | Humanise(ms, _) when ms < 0 -> Error(NudgeBelowZero ms)
            | Swing _
            | Ghosts _
            | ChanceAt _
            | Mutate _
            | Humanise _ -> Ok choice

        match valid, grid pattern with
        | Error fault, _ -> Error fault
        | Ok _, None -> Ok pattern
        | Ok _, Some _ ->
            match pattern with
            | Together children -> children |> List.map (chosen choice) |> allGood |> Result.map together
            | Nothing
            | Rest _
            | Value _
            | InOrder _
            | Fitted _
            | Shifted _
            | Repeated _
            | Forever _
            | Turned _
            | Gated _
            | Slipped _
            | Excerpt _
            | Chosen _
            | Steered _
            | Mannered _ -> Ok(Chosen(choice, pattern))

    /// <summary>
    /// A pattern steered by acts, whose beats are counted from the pattern's own beat nought wherever the pattern is then put.
    /// </summary>
    /// <param name="acts">The acts in order, each at its beats after the start; none changes nothing.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The steered pattern: the same events, each carrying the acts and the beat they are counted from.</returns>
    /// <remarks>A fit moves the beat the acts are counted from and does not stretch the acts; a slip and a swing leave it where it is, unless the pattern is one note alone, whose acts go with it.</remarks>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.map (Pattern.value 'a' >> Pattern.steered [ Time.ofInt 0, Steer.set Port.cutoff 800.0&lt;Hz&gt; ])</code></example>
    let steered acts pattern =
        match acts, extent pattern with
        | _, Empty -> Nothing
        | [], _ -> pattern
        | _ :: _, Finite _
        | _ :: _, Endless -> Steered(acts, pattern)

    /// <summary>
    /// A pattern played in a manner, whose rounds are counted from the pattern's own beat nought wherever the pattern is then put.
    /// </summary>
    /// <param name="manner">The manner.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The pattern: the same events, each carrying the manner and the beat it is counted from.</returns>
    /// <remarks>What moves notes moves the manner with them, a fit stretches it, and a swing takes the strengths along with the notes it delays.</remarks>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.map (Pattern.value 'a' >> Pattern.mannered (Volume 4.0))</code></example>
    let mannered manner pattern =
        match extent pattern with
        | Empty -> Nothing
        | Finite _
        | Endless -> Mannered(manner, pattern)

    /// <summary>
    /// The acts that steer endless music as a whole, not those of a finite piece inside it.
    /// </summary>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The acts of each steering, the outermost first.</returns>
    let rec private movements pattern =
        match pattern with
        | Steered(acts, inner) -> acts :: movements inner
        | Mannered(_, inner) -> movements inner
        | Together children -> children |> List.collect movements
        | Shifted(_, inner)
        | Gated(_, _, inner)
        | Slipped(_, _, inner)
        | Chosen(_, inner) -> movements inner
        | Nothing
        | Rest _
        | Value _
        | InOrder _
        | Fitted _
        | Repeated _
        | Forever _
        | Turned _
        | Excerpt _ -> []

    /// <summary>
    /// Endless music whose movements begin at a beat, but for those that were already under way.
    /// </summary>
    /// <param name="beat">The beat at which the new movements begin.</param>
    /// <param name="before">The patterns whose movements are under way and go on as they are.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The pattern with the same events, the acts of each new movement counted from the beat; a finite pattern is returned as it is, since its movements begin where it does.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (Pattern.value 'a' >> Pattern.forever) |> Result.map (Pattern.begunAt (Time.ofInt 8) [])</code></example>
    let begunAt beat before pattern =
        let underWay = before |> List.collect movements

        let started acts =
            match List.contains acts underWay with
            | true -> acts
            | false -> acts |> List.map (fun (after, act) -> Time.plus beat after, act)

        let rec from pattern =
            match extent pattern, pattern with
            | Endless, Steered(acts, inner) -> Steered(started acts, from inner)
            | Endless, Mannered(manner, inner) -> Mannered(manner, from inner)
            | Endless, Together children -> Together(children |> List.map from)
            | Endless, Shifted(distance, inner) -> Shifted(distance, from inner)
            | Endless, Gated(opens, until, inner) -> Gated(opens, until, from inner)
            | Endless, Slipped(step, every, inner) -> Slipped(step, every, from inner)
            | Endless, Chosen(choice, inner) -> Chosen(choice, from inner)
            | Endless, _
            | Finite _, _
            | Empty, _ -> pattern

        from pattern

    /// <summary>
    /// Whether the rounds of a manner go a whole number of times into the round an endless pattern repeats, so that the manner can be put inside it.
    /// </summary>
    /// <param name="manner">The manner.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>True when each round of the pattern has the same manner.</returns>
    let rec private fitsTheRound manner pattern =
        match pattern, manner with
        | Forever inner, (Strengths(round, _) | Pedalling(round, _)) ->
            match extent inner with
            | Finite(Length.Duration size) ->
                let (Rational.Fraction(_, denominator)) = Time.over size round
                denominator = 1I
            | Empty
            | Endless -> false
        | (Chosen(_, inner) | Steered(_, inner) | Mannered(_, inner)), _ -> fitsTheRound manner inner
        | _, _ -> false

    /// <summary>
    /// A change applied to the finite pattern that an endless pattern repeats, with the manners that a test picks put inside the cycle before the change.
    /// </summary>
    /// <param name="carries">Whether a manner over a pattern goes inside its cycle.</param>
    /// <param name="change">What to do to the finite pattern.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The pattern with the change made, or the fault of the change.</returns>
    let rec private changedInside carries change pattern =
        match extent pattern with
        | Empty -> Ok Nothing
        | Finite _ -> change pattern
        | Endless ->
            match pattern with
            | Forever inner -> change inner |> Result.bind forever
            | Gated(from, until, inner) ->
                changedInside carries change inner
                |> Result.map (gated from (until |> Option.map (fun (Length.Duration stop) -> stop)))
            | Shifted(distance, inner) -> changedInside carries change inner |> Result.bind (shifted distance)
            | Slipped(step, Length.Duration every, inner) -> changedInside carries change inner |> Result.bind (slipped step every)
            | Together children -> children |> List.map (changedInside carries change) |> allGood |> Result.map together
            | Chosen(choice, inner) -> changedInside carries change inner |> Result.bind (chosen choice)
            | Steered(acts, inner) -> changedInside carries change inner |> Result.map (steered acts)
            | Mannered(manner, inner) when carries manner inner -> changedInside carries (mannered manner >> change) inner
            | Mannered(manner, inner) -> changedInside carries change inner |> Result.map (mannered manner)
            | Nothing
            | Rest _
            | Value _
            | InOrder _
            | Fitted _
            | Repeated _
            | Turned _
            | Excerpt _ -> Error NoCycleHere

    /// <summary>
    /// A change applied to the finite pattern that an endless pattern repeats, or to the pattern itself when it is finite.
    /// </summary>
    /// <param name="change">What to do to the finite pattern; it is an argument and is never kept in the tree.</param>
    /// <param name="pattern">The pattern; the change is carried through gates, shifts, slips and each voice of a stack.</param>
    /// <returns>The pattern with the change made, or the fault of the change.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Pattern.forever (Pattern.value 'a' one)) |> Result.bind (Pattern.withinCycle (Pattern.turned (Time.ofInt 1)))</code></example>
    let withinCycle change pattern = changedInside (fun _ _ -> false) change pattern

    /// <summary>
    /// A change of the order or the place of what a cycle holds, made as withinCycle makes it, with the strengths and the pedal written over the cycle carried along with its notes.
    /// </summary>
    /// <param name="change">What to do to the finite pattern.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The pattern with the change made, or the fault of the change.</returns>
    /// <remarks>A manner whose rounds do not go into the cycle a whole number of times stays where it is in time.</remarks>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Pattern.forever (Pattern.value 'a' one)) |> Result.bind (Pattern.rearranged (Pattern.turned (Time.ofInt 1)))</code></example>
    let rearranged change pattern = changedInside fitsTheRound change pattern

    /// <summary>
    /// The beats a pattern takes to be heard through once: its own length when it ends, otherwise the end of its first round.
    /// </summary>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The beats; of voices together the longest, of a pattern that enters late a whole round after it enters.</returns>
    let rec private throughOnce pattern =
        match extent pattern, pattern with
        | Finite(Length.Duration beats), _ -> beats
        | Empty, _ -> Rational.zero
        | Endless, Gated(from, _, inner) -> Time.plus from (throughOnce inner)
        | Endless, InOrder children -> children |> List.map throughOnce |> List.fold Time.plus Rational.zero
        | Endless, Together children -> children |> List.map throughOnce |> List.fold Time.later Rational.zero
        | Endless, Forever inner
        | Endless, Shifted(_, inner)
        | Endless, Turned(_, inner)
        | Endless, Slipped(_, _, inner)
        | Endless, Chosen(_, inner)
        | Endless, Steered(_, inner)
        | Endless, Mannered(_, inner)
        | Endless, Repeated(_, inner)
        | Endless, Fitted(_, inner)
        | Endless, Excerpt(_, _, inner) -> throughOnce inner
        | Endless, Nothing
        | Endless, Rest _
        | Endless, Value _ -> Rational.zero

    /// <summary>
    /// A pattern that ends: an endless one is heard through once and stops, any other stays as it is.
    /// </summary>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The pattern; what still sounds at the end of the round is cut there.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Pattern.forever (Pattern.value 'a' one)) |> Result.map Pattern.once</code></example>
    let once pattern =
        match extent pattern with
        | Empty
        | Finite _ -> pattern
        | Endless -> gated Rational.zero (Some(throughOnce pattern)) pattern

    /// <summary>
    /// One of the finite voices that a pattern stacks, with everything done to the stack done to it alone.
    /// </summary>
    /// <param name="number">The voice, counted from one.</param>
    /// <param name="pattern">The pattern; the voice is looked for inside moves, repeats, choices and movements, and in each pattern of an order.</param>
    /// <returns>The voice, or the fault when a stack does not reach that far, when a voice has no end, or when nothing is stacked.</returns>
    /// <remarks>Chance chooses anew: what it chose in the stack was chosen for the place the voice had there.</remarks>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Pattern.together [ Pattern.value 'a' one; Pattern.value 'b' one ] |> Pattern.voice 2)</code></example>
    let rec voice number pattern =
        match pattern with
        | Together children ->
            match children |> List.tryItem (number - 1) |> Option.map (fun child -> child, extent child) with
            | Some(child, Finite _) -> Ok child
            | Some(_, Endless)
            | Some(_, Empty)
            | None -> Error(NoVoiceThere number)
        | InOrder children -> children |> List.map (voice number) |> allGood |> Result.map inOrder
        | Fitted(length, inner) -> voice number inner |> Result.bind (fitted length)
        | Shifted(distance, inner) -> voice number inner |> Result.bind (shifted distance)
        | Repeated(count, inner) -> voice number inner |> Result.bind (repeated count)
        | Forever inner -> voice number inner |> Result.bind forever
        | Turned(distance, inner) -> voice number inner |> Result.bind (turned distance)
        | Gated(from, until, inner) ->
            voice number inner
            |> Result.map (gated from (until |> Option.map (fun (Length.Duration stop) -> stop)))
        | Slipped(step, Length.Duration every, inner) -> voice number inner |> Result.bind (slipped step every)
        | Excerpt(from, length, inner) -> voice number inner |> Result.bind (excerpt from length)
        | Chosen(choice, inner) -> voice number inner |> Result.bind (chosen choice)
        | Steered(acts, inner) -> voice number inner |> Result.map (steered acts)
        | Mannered(manner, inner) -> voice number inner |> Result.map (mannered manner)
        | Nothing
        | Rest _
        | Value _ -> Error(NoVoiceThere number)

    /// <summary>
    /// The values of the leaves of a pattern in the order of the data, which is the order a mutation reads for the note before another.
    /// </summary>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The values, one round of anything repeated.</returns>
    let rec private valueLeaves pattern =
        match pattern with
        | Nothing
        | Rest _ -> []
        | Value(value, _) -> [ value ]
        | InOrder children
        | Together children -> children |> List.collect valueLeaves
        | Fitted(_, inner)
        | Shifted(_, inner)
        | Repeated(_, inner)
        | Forever inner
        | Turned(_, inner)
        | Gated(_, _, inner)
        | Slipped(_, _, inner)
        | Excerpt(_, _, inner)
        | Chosen(_, inner)
        | Steered(_, inner)
        | Mannered(_, inner) -> valueLeaves inner

    /// <summary>
    /// The value that comes before a leaf in its round, taking the last when the leaf is the first; its own value when there is no round to look in.
    /// </summary>
    /// <param name="context">Where the leaf is.</param>
    /// <param name="value">The value of the leaf.</param>
    /// <returns>The value, read only when asked for.</returns>
    let private predecessor context value =
        lazy
            (let ring = context.Ring.Value

             match Array.length ring with
             | 0 -> value
             | count -> ring[((context.Index - 1) % count + count) % count])

    /// <summary>
    /// The context for what lies inside a round of a pattern: the values of its leaves are the ring, counted from the start.
    /// </summary>
    /// <param name="context">The context outside.</param>
    /// <param name="round">The pattern that is one round.</param>
    /// <returns>The context inside the round.</returns>
    let private inRound context round =
        { context with
            Ring = lazy (valueLeaves round |> Array.ofList)
            Index = 0 }

    /// <summary>
    /// Whether chance chooses an event for a purpose at a share per cent.
    /// </summary>
    /// <param name="context">The context, which holds the seed.</param>
    /// <param name="purpose">What the draw is for.</param>
    /// <param name="share">The share, in per cent.</param>
    /// <param name="event">The event.</param>
    /// <returns>True when the draw of the event's identity is below the share.</returns>
    let private selected context purpose share event =
        Chance.unit context.Seed event.Identity purpose < share * 100

    /// <summary>
    /// An event whose steerings and manners have their beat of origin changed.
    /// </summary>
    /// <param name="change">The change of a beat.</param>
    /// <param name="event">The event.</param>
    /// <returns>The event, the same but for the origins of what steers it and how it is played.</returns>
    let private withOrigins change event =
        { event with
            Steerings = event.Steerings |> List.map (fun steering -> { steering with Steering.Origin = change steering.Origin })
            Manners = event.Manners |> List.map (fun placed -> { placed with PlacedManner.Origin = change placed.Origin }) }

    /// <summary>
    /// An event with what steers it alone moved later by a distance, and what steers it together with others left where it is.
    /// </summary>
    /// <param name="distance">The distance, negative to move earlier.</param>
    /// <param name="event">The event.</param>
    /// <returns>The event, the same but for the origins of the steerings of its own.</returns>
    let private followed distance event =
        { event with
            Steerings =
                event.Steerings
                |> List.map (fun steering ->
                    match steering.Keeping with
                    | ToItsNote -> { steering with Steering.Origin = Time.plus distance steering.Origin }
                    | ToTheTime -> steering) }

    /// <summary>
    /// A manner stretched by a factor.
    /// </summary>
    /// <param name="factor">The factor, above nought.</param>
    /// <param name="manner">The manner.</param>
    /// <returns>The manner with every beat of its round multiplied.</returns>
    let private stretchedManner factor manner =
        let longer (Length.Duration round) made =
            Time.times factor round |> Length.make |> Result.map made |> Result.defaultValue manner

        match manner with
        | Strengths(round, shares) -> longer round (fun round -> Strengths(round, shares |> List.map (fun (at, share) -> Time.times factor at, share)))
        | Pedalling(round, stretches) ->
            longer round (fun round ->
                Pedalling(round, stretches |> List.map (fun stretch -> { stretch with Down = Time.times factor stretch.Down; Up = Time.times factor stretch.Up })))
        | Volume _ -> manner
        | Placement(Along voyage) -> Placement(Along(Voyage.stretched factor voyage))
        | Placement(EachAlong voyage) -> Placement(EachAlong(Voyage.stretched factor voyage))
        | Placement(InTurn _) -> manner
        | Gliding beats -> Gliding(Time.times factor beats)

    /// <summary>
    /// An event with the manners a test picks moved later by a distance.
    /// </summary>
    /// <param name="picked">The test.</param>
    /// <param name="distance">The distance, negative to move earlier.</param>
    /// <param name="event">The event.</param>
    /// <returns>The event, the same but for the origins of those manners.</returns>
    let private accompanied picked distance event =
        { event with
            Manners =
                event.Manners
                |> List.map (fun placed ->
                    match picked placed.Manner with
                    | true -> { placed with PlacedManner.Origin = Time.plus distance placed.Origin }
                    | false -> placed) }

    /// <summary>
    /// Whether a manner belongs to each note and not to a stretch of time.
    /// </summary>
    /// <param name="manner">The manner.</param>
    /// <returns>True for strengths.</returns>
    let private ofEachNote manner =
        match manner with
        | Strengths _ -> true
        | Pedalling _
        | Volume _
        | Placement _
        | Gliding _ -> false

    /// <summary>
    /// An event let go later in time by a distance, while what steers it stays where it is.
    /// </summary>
    /// <param name="distance">The distance, negative to move earlier.</param>
    /// <param name="event">The event.</param>
    /// <returns>The event, with its identity and its steerings unchanged.</returns>
    let private delayed distance event =
        { event with
            Whole = Span.shift distance event.Whole
            Part = Span.shift distance event.Part }

    /// <summary>
    /// An event moved later in time by a distance, together with what steers it.
    /// </summary>
    /// <param name="distance">The distance, negative to move earlier.</param>
    /// <param name="event">The event.</param>
    /// <returns>The moved event, with its identity unchanged.</returns>
    let private moved distance event =
        event |> delayed distance |> withOrigins (Time.plus distance)

    /// <summary>
    /// An event with every time multiplied by a factor above nought.
    /// </summary>
    /// <param name="factor">The factor.</param>
    /// <param name="event">The event.</param>
    /// <returns>The scaled event, with its identity unchanged.</returns>
    let private scaled factor event =
        { event with
            Whole = Span.scale factor event.Whole
            Part = Span.scale factor event.Part
            Manners = event.Manners |> List.map (fun placed -> { placed with Manner = stretchedManner factor placed.Manner }) }
        |> withOrigins (Time.times factor)

    /// <summary>
    /// The event a leaf makes inside a window, if the window meets it.
    /// </summary>
    /// <param name="context">Where in the data the leaf is.</param>
    /// <param name="slot">What the leaf makes.</param>
    /// <param name="length">The length of the leaf.</param>
    /// <param name="window">The window asked, in the leaf's own time.</param>
    /// <returns>The event, or none.</returns>
    let private leaf context slot length window =
        let whole = Span.startingAt Rational.zero length

        Span.intersect whole window
        |> Option.map (fun part ->
            { Value = slot
              Whole = whole
              Part = part
              Identity = { Path = List.rev context.Steps; Within = context.Base }
              Nudge = Rational.zero
              Steerings = []
              Manners = [] })
        |> Option.toList

    /// <summary>
    /// The context of the child at an index.
    /// </summary>
    /// <param name="context">The context of the parent.</param>
    /// <param name="index">The index of the child.</param>
    /// <returns>The context with the step into the child added.</returns>
    let private intoChild context index =
        { context with Steps = Child index :: context.Steps }

    /// <summary>
    /// The pieces an event is turned into: moved later, and split in two when it crosses the end.
    /// </summary>
    /// <param name="window">The window asked.</param>
    /// <param name="distance">The distance turned, from nought up to the length.</param>
    /// <param name="size">The length that is turned inside.</param>
    /// <param name="event">The event before the turn.</param>
    /// <returns>Each piece that meets the window, with its own whole and the part inside the window.</returns>
    let private turnedPieces window distance size event =
        let (Span.Bounds(start, stop)) = event.Whole
        let moved = Time.plus start distance
        let ends = Time.plus stop distance

        let wholes =
            match Time.atMost size moved, Time.below size ends with
            | true, _ -> [ Time.minus distance size, Span.between (Time.minus moved size) (Time.minus ends size) ]
            | false, true ->
                [ distance, Span.between moved size
                  Time.minus distance size, Span.between Rational.zero (Time.minus ends size) ]
            | false, false -> [ distance, Span.between moved ends ]

        wholes
        |> List.choose (fun (travelled, whole) ->
            whole
            |> Option.bind (fun whole ->
                Span.intersect whole window
                |> Option.map (fun part -> { event with Whole = whole; Part = part } |> withOrigins (Time.plus travelled))))

    /// <summary>
    /// What a pattern holds inside a window, asked of the pattern placed at an offset in its parent's time and reaching as far as given.
    /// </summary>
    /// <param name="context">The context of the placed pattern.</param>
    /// <param name="window">The window in the parent's time.</param>
    /// <param name="offset">Where the pattern starts in the parent's time.</param>
    /// <param name="reach">How far the pattern reaches.</param>
    /// <param name="child">The pattern.</param>
    /// <returns>The events in the parent's time.</returns>
    let rec private askedReaching context window offset reach child =
        let nowhere =
            match reach with
            | Finite(Length.Duration size) -> Span.within offset (Time.plus offset size) window
            | Endless -> Span.notBefore offset window
            | Empty -> None

        nowhere
        |> Option.map (fun part -> ask context (Span.shift (Time.negate offset) part) child |> List.map (moved offset))
        |> Option.defaultValue []

    /// <summary>
    /// What a pattern holds inside a window, asked of the pattern placed at an offset in its parent's time.
    /// </summary>
    /// <param name="context">The context of the placed pattern.</param>
    /// <param name="window">The window in the parent's time.</param>
    /// <param name="offset">Where the pattern starts in the parent's time.</param>
    /// <param name="child">The pattern.</param>
    /// <returns>The events in the parent's time.</returns>
    and private askedAt context window offset child =
        askedReaching context window offset (extent child) child

    /// <summary>
    /// What the rounds of a repeated pattern hold inside a window.
    /// </summary>
    /// <param name="context">The context of the repeating pattern.</param>
    /// <param name="window">The window.</param>
    /// <param name="length">The length of one round.</param>
    /// <param name="rounds">The numbers of the rounds to ask, which may lie outside the window.</param>
    /// <param name="inner">What each round plays.</param>
    /// <returns>The events of every round.</returns>
    and private askedRounds context window length rounds inner =
        let (Length.Duration size) = length

        rounds
        |> List.collect (fun round ->
            let origin = Time.times (Rational.ofInteger round) size
            let roundContext = { inRound context inner with Steps = Round(int64 round) :: context.Steps }
            askedReaching roundContext window origin (Finite length) inner)

    /// <summary>
    /// What a turned pattern holds inside a window: the events of the pattern whose turned wholes meet it.
    /// </summary>
    /// <param name="context">Where in the data the turned pattern is.</param>
    /// <param name="window">The window.</param>
    /// <param name="distance">The distance turned.</param>
    /// <param name="length">The length turned inside.</param>
    /// <param name="inner">The pattern turned.</param>
    /// <returns>The events.</returns>
    and private askedTurned context window distance length inner =
        let (Length.Duration size) = length

        Span.within Rational.zero size window
        |> Option.map (fun inside ->
            [ Span.shift (Time.negate distance) inside; Span.shift (Time.minus size distance) inside ]
            |> List.choose (Span.within Rational.zero size)
            |> List.collect (fun source -> ask context source inner)
            |> List.distinctBy (fun event -> event.Identity, event.Whole)
            |> List.collect (turnedPieces window distance size))
        |> Option.defaultValue []

    /// <summary>
    /// What a slipped pattern holds inside a window, group by group.
    /// </summary>
    /// <param name="context">Where in the data the slipped pattern is.</param>
    /// <param name="window">The window.</param>
    /// <param name="step">The distance each group is moved further.</param>
    /// <param name="every">The length of a group.</param>
    /// <param name="inner">The pattern slipped.</param>
    /// <returns>The events, each whole cut at the edges of its group.</returns>
    and private askedSlipped context window step every inner =
        let (Length.Duration size) = every

        let reachable =
            match extent inner with
            | Endless -> Some window
            | Finite _
            | Empty -> Span.notBefore Rational.zero window

        reachable
        |> Option.map (fun inside ->
            let (Span.Bounds(start, stop)) = inside

            [ Time.floor start every .. Time.floor stop every ]
            |> List.collect (fun group ->
                let origin = Time.times (Rational.ofInteger group) size
                let edge = Time.plus origin size
                let offset = Time.times step (Rational.ofInteger group)

                Span.within origin edge inside
                |> Option.map (fun piece ->
                    ask context (Span.shift (Time.negate offset) piece) inner
                    |> List.map (delayed offset >> followed offset >> accompanied (fun _ -> true) offset)
                    |> List.choose (fun event -> Span.within origin edge event.Whole |> Option.map (fun whole -> { event with Whole = whole })))
                |> Option.defaultValue []))
        |> Option.defaultValue []

    /// <summary>
    /// What a pattern with a swing holds inside a window: the events on odd steps start later, and the events that end on an odd step end later.
    /// </summary>
    /// <param name="context">Where the pattern is.</param>
    /// <param name="window">The window.</param>
    /// <param name="step">The natural step of the pattern.</param>
    /// <param name="share">The swing in per cent; fifty is straight.</param>
    /// <param name="inner">The pattern swung.</param>
    /// <returns>The events, each with the whole that swing gives it and the part inside the window.</returns>
    and private askedSwing context window step share inner =
        let (Length.Duration size) = step
        let amount = Time.times size (Time.fraction (share - 50) 50)

        let later position =
            let (Rational.Fraction(numerator, denominator)) = Time.over position step

            match denominator = 1I && not numerator.IsEven with
            | true -> amount
            | false -> Rational.zero

        ask context (Span.widen size window) inner
        |> List.choose (fun event ->
            let (Span.Bounds(start, stop)) = event.Whole
            let within = event.Identity.Within

            Span.between (Time.plus start (later within)) (Time.plus stop (later (Time.plus within (Time.minus stop start))))
            |> Option.bind (fun whole -> Span.intersect whole window |> Option.map (fun part -> { event with Whole = whole; Part = part } |> followed (later within) |> accompanied ofEachNote (later within))))

    /// <summary>
    /// What a pattern with ghosts holds inside a window: each silent step gets, by chance, an event of the ghost value, with the slot as its whole.
    /// </summary>
    /// <param name="context">Where the pattern is.</param>
    /// <param name="window">The window.</param>
    /// <param name="step">The natural step of the pattern.</param>
    /// <param name="ghost">The value of a ghost.</param>
    /// <param name="share">The chance, in per cent.</param>
    /// <param name="inner">The pattern.</param>
    /// <returns>The sounding events and the ghosts chosen.</returns>
    and private askedGhosts context window step ghost share inner =
        let (Length.Duration size) = step

        ask context window inner
        |> List.collect (fun event ->
            match event.Value with
            | Sounding _ -> [ event ]
            | Silent ->
                let (Span.Bounds(start, stop)) = event.Whole

                [ 0I .. ceilingQuotient (Time.minus stop start) step - 1I ]
                |> List.choose (fun slot ->
                    let distance = Time.times size (Rational.ofInteger slot)
                    let slotStart = Time.plus start distance
                    let identity = { event.Identity with Within = Time.plus event.Identity.Within distance }

                    Span.between slotStart (Time.earlier stop (Time.plus slotStart size))
                    |> Option.bind (fun whole ->
                        Span.intersect whole window
                        |> Option.map (fun part ->
                            { Value = Sounding(ghost, lazy ghost)
                              Whole = whole
                              Part = part
                              Identity = identity
                              Nudge = event.Nudge
                              Steerings = event.Steerings
                              Manners = event.Manners }))
                    |> Option.filter (selected context GhostSlot share)))

    /// <summary>
    /// What a chosen pattern holds inside a window, by the choice made.
    /// </summary>
    /// <param name="context">Where the pattern is.</param>
    /// <param name="window">The window.</param>
    /// <param name="choice">The choice.</param>
    /// <param name="inner">The pattern chosen over.</param>
    /// <returns>The events.</returns>
    and private askedChosen context window choice inner =
        let inside = inRound context inner

        match grid inner with
        | None -> ask inside window inner
        | Some step ->
            let (Length.Duration size) = step

            match choice with
            | Swing(Percent.Share share) -> askedSwing inside window step share inner
            | Ghosts(ghost, Percent.Share share) -> askedGhosts inside window step ghost share inner
            | ChanceAt(index, Percent.Share share) ->
                let target = Time.times size (Time.ofInt (index - 1))

                ask inside window inner
                |> List.filter (fun event ->
                    match event.Value with
                    | Sounding _ when event.Identity.Within = target -> selected inside KeepStep share event
                    | Sounding _
                    | Silent -> true)
            | Mutate(Percent.Share share) ->
                ask inside window inner
                |> List.map (fun event ->
                    match event.Value with
                    | Sounding(_, before) when selected inside MutateNote share event -> { event with Value = Sounding(before.Value, before) }
                    | Sounding _
                    | Silent -> event)
            | Humanise(ms, Percent.Share share) ->
                ask inside window inner
                |> List.map (fun event ->
                    match event.Value with
                    | Sounding _ when selected inside HumaniseSelect share event ->
                        let drawn = Chance.unit inside.Seed event.Identity HumaniseAmount
                        { event with Nudge = Time.plus event.Nudge (Time.fraction (ms * (drawn % 2001 - 1000)) 1000) }
                    | Sounding _
                    | Silent -> event)

    /// <summary>
    /// What a pattern holds inside a window.
    /// </summary>
    /// <param name="context">Where in the data the pattern is.</param>
    /// <param name="window">The window, in the pattern's own time.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The events, whole and part, in no order.</returns>
    and private ask context window pattern =
        match pattern with
        | Nothing -> []
        | Rest length -> leaf context Silent length window
        | Value(value, length) -> leaf context (Sounding(value, predecessor context value)) length window
        | InOrder children ->
            children
            |> List.indexed
            |> List.mapFold
                (fun (offset, seen) (index, child) ->
                    let stepped = intoChild context index
                    let placed = { stepped with Base = Time.plus context.Base (Time.times context.Factor offset); Index = context.Index + seen }
                    let events = askedAt placed window offset child
                    let after = seen + List.length (valueLeaves child)

                    match extent child with
                    | Finite(Length.Duration size) -> events, (Time.plus offset size, after)
                    | Empty
                    | Endless -> events, (offset, after))
                (Rational.zero, 0)
            |> fst
            |> List.concat
        | Together children ->
            children
            |> List.indexed
            |> List.mapFold
                (fun seen (index, child) ->
                    let stepped = intoChild context index
                    ask { stepped with Index = context.Index + seen } window child, seen + List.length (valueLeaves child))
                0
            |> fst
            |> List.concat
        | Fitted(length, inner) ->
            match extent inner with
            | Finite natural ->
                let (Length.Duration naturalSize) = natural
                let (Length.Duration size) = length
                let factor = Time.over size natural
                let stretched = { context with Factor = Time.times context.Factor factor }

                Span.scale (Time.over naturalSize length) window
                |> Span.within Rational.zero naturalSize
                |> Option.map (fun inside -> ask stretched inside inner |> List.map (scaled factor))
                |> Option.defaultValue []
            | Empty
            | Endless -> []
        | Shifted(distance, inner) -> ask context (Span.shift (Time.negate distance) window) inner |> List.map (moved distance)
        | Repeated(Count.Times count, inner) ->
            match extent inner with
            | Finite length ->
                let (Span.Bounds(start, stop)) = window
                let first = BigInteger.Max(0I, Time.floor start length)
                let last = BigInteger.Min(BigInteger(int64 count) - 1I, Time.floor stop length)
                askedRounds context window length [ first..last ] inner
            | Empty
            | Endless -> []
        | Forever inner ->
            match extent inner with
            | Finite length ->
                let (Span.Bounds(start, stop)) = window
                askedRounds context window length [ Time.floor start length .. Time.floor stop length ] inner
            | Empty
            | Endless -> []
        | Turned(distance, inner) ->
            match extent inner with
            | Finite length -> askedTurned context window distance length inner
            | Empty
            | Endless -> []
        | Gated(from, until, inner) ->
            match until with
            | Some(Length.Duration stop) -> Span.within from stop window
            | None -> Span.notBefore from window
            |> Option.map (fun inside -> ask context inside inner)
            |> Option.defaultValue []
        | Slipped(step, every, inner) -> askedSlipped context window step every inner
        | Excerpt(from, Length.Duration size, inner) ->
            Span.within Rational.zero size window
            |> Option.map (fun inside -> ask context (Span.shift from inside) inner |> List.map (moved (Time.negate from)))
            |> Option.defaultValue []
        | Chosen(choice, inner) -> askedChosen context window choice inner
        | Steered(acts, inner) ->
            let keeping =
                match inner with
                | Value _ -> ToItsNote
                | Nothing
                | Rest _
                | InOrder _
                | Together _
                | Fitted _
                | Shifted _
                | Repeated _
                | Forever _
                | Turned _
                | Gated _
                | Slipped _
                | Excerpt _
                | Chosen _
                | Steered _
                | Mannered _ -> ToTheTime

            ask context window inner
            |> List.map (fun event -> { event with Steerings = event.Steerings @ [ { Origin = Rational.zero; Acts = acts; Keeping = keeping } ] })
        | Mannered(manner, inner) ->
            ask context window inner
            |> List.map (fun event -> { event with Manners = event.Manners @ [ { Origin = Rational.zero; Manner = manner } ] })

    /// <summary>
    /// Whether one event comes before another in the canonical order: by the start of the whole, then by path, then by the start inside the round, then by the end of the whole, then by the part.
    /// </summary>
    /// <param name="first">The first event.</param>
    /// <param name="second">The second event.</param>
    /// <returns>Below nought, nought or above nought as the first comes before, with or after the second.</returns>
    let private canonicalOrder first second =
        let (Span.Bounds(firstStart, firstStop)) = first.Whole
        let (Span.Bounds(secondStart, secondStop)) = second.Whole
        let (Span.Bounds(firstPartStart, _)) = first.Part
        let (Span.Bounds(secondPartStart, _)) = second.Part

        [ Rational.compare firstStart secondStart
          compare first.Identity.Path second.Identity.Path
          Rational.compare first.Identity.Within second.Identity.Within
          Rational.compare firstStop secondStop
          Rational.compare firstPartStart secondPartStart ]
        |> List.tryFind (fun order -> order <> 0)
        |> Option.defaultValue 0

    /// <summary>
    /// The event of a sound, if the event is not a silence.
    /// </summary>
    /// <param name="event">The event as the query finds it.</param>
    /// <returns>The event with the sound as its value, or none for a silence.</returns>
    let private sounding event =
        match event.Value with
        | Sounding(value, _) -> Some { Value = value; Whole = event.Whole; Part = event.Part; Identity = event.Identity; Nudge = event.Nudge; Steerings = event.Steerings; Manners = event.Manners }
        | Silent -> None

    /// <summary>
    /// What happens in a window of time.
    /// </summary>
    /// <param name="seed">The seed of chance.</param>
    /// <param name="window">The window.</param>
    /// <param name="pattern">The pattern.</param>
    /// <returns>The events whose whole meets the window, each with the part inside it, ordered by the start of the whole and then by the path; a window of no length gives none.</returns>
    /// <example><code>Time.ofInt 1 |> Length.make |> Result.bind (fun one -> Span.make (Time.ofInt 0) (Time.ofInt 1) |> Result.map (fun window -> Pattern.query (Seed 0UL) window (Pattern.value 'a' one)))</code></example>
    let query seed window pattern =
        let (Span.Bounds(start, stop)) = window
        let origin = { Seed = seed; Steps = []; Base = Rational.zero; Factor = Time.ofInt 1; Ring = lazy [||]; Index = 0 }

        match Time.below start stop with
        | false -> []
        | true -> ask origin window pattern |> List.choose sounding |> List.sortWith canonicalOrder

    /// <summary>
    /// The fragments of one event, whose parts touch, joined into one event.
    /// </summary>
    /// <param name="fragments">The fragments of one event, in the order of their parts.</param>
    /// <returns>The joined events.</returns>
    let private joinedParts fragments =
        fragments
        |> List.fold
            (fun joined next ->
                match joined with
                | last :: before ->
                    match Span.joined last.Part next.Part with
                    | Some part -> { last with Part = part } :: before
                    | None -> next :: last :: before
                | [] -> [ next ])
            []
        |> List.rev

    /// <summary>
    /// Fragments of one event that touch, joined back together.
    /// </summary>
    /// <param name="events">Events as asked over several windows.</param>
    /// <returns>The events in the canonical order, with the fragments of one whole, one identity and one value that touch joined.</returns>
    /// <example><code>Pattern.merged []</code></example>
    let merged events =
        events
        |> List.groupBy (fun event -> event.Whole, event.Identity, event.Value, event.Nudge, event.Steerings, event.Manners)
        |> List.collect (fun (_, fragments) ->
            fragments
            |> List.sortWith (fun first second ->
                let (Span.Bounds(firstStart, _)) = first.Part
                let (Span.Bounds(secondStart, _)) = second.Part
                Rational.compare firstStart secondStart)
            |> joinedParts)
        |> List.sortWith canonicalOrder

    /// <summary>
    /// Whether an event is an onset: its part starts where its whole starts, so it triggers a sound.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>Something for an onset, nothing for a fragment that begins after its whole began.</returns>
    /// <example><code>match event with Pattern.Onset -> "sounds" | _ -> "silent"</code></example>
    let (|Onset|_|) event =
        let (Span.Bounds(wholeStart, _)) = event.Whole
        let (Span.Bounds(partStart, _)) = event.Part

        match wholeStart = partStart with
        | true -> Some()
        | false -> None
