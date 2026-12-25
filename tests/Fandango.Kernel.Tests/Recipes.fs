module Fandango.Kernel.Tests.Recipes

open FsCheck
open FsCheck.FSharp
open Fonia
open Fandango.Kernel
open Fandango.Kernel.Tests.Fixtures

/// <summary>
/// How to build a pattern, as plain data that tests can generate, build twice and compare.
/// </summary>
type Recipe =
    | Leaf of value: int * numerator: int * denominator: int
    | Silence of numerator: int * denominator: int
    | Sequence of Recipe list
    | Stack of Recipe list
    | Stretch of numerator: int * denominator: int * Recipe
    | Delay of numerator: int * denominator: int * Recipe
    | Times of int * Recipe
    | Loop of Recipe
    | Rotate of numerator: int * denominator: int * Recipe
    | Window of from: int * until: int option * Recipe
    | Slip of stepNumerator: int * stepDenominator: int * every: int * Recipe
    | Cut of from: int * length: int * Recipe
    | Choose of kind: int * share: int * Recipe
    | Steers of value: int * Recipe
    | Plays of kind: int * Recipe

/// <summary>
/// The pattern a maker gave, or the pattern it was given when the maker refused: a recipe always builds something.
/// </summary>
/// <param name="fallback">What to use when the maker refused.</param>
/// <param name="made">What the maker returned.</param>
/// <returns>The made pattern, or the fallback.</returns>
let private orElse fallback made =
    match made with
    | Ok pattern -> pattern
    | Error _ -> fallback

/// <summary>
/// Builds the pattern a recipe describes, through the kernel's makers only.
/// </summary>
/// <param name="recipe">The recipe.</param>
/// <returns>The pattern.</returns>
let rec build recipe =
    match recipe with
    | Leaf(value, numerator, denominator) -> Pattern.value value (lengthOf numerator denominator)
    | Silence(numerator, denominator) -> Pattern.rest (lengthOf numerator denominator)
    | Sequence parts -> parts |> List.map build |> Pattern.inOrder
    | Stack parts -> parts |> List.map build |> Pattern.together
    | Stretch(numerator, denominator, inner) ->
        let pattern = build inner
        Pattern.fitted (lengthOf numerator denominator) pattern |> orElse pattern
    | Delay(numerator, denominator, inner) ->
        let pattern = build inner
        Pattern.shifted (rat numerator denominator) pattern |> orElse pattern
    | Times(count, inner) ->
        let pattern = build inner
        Count.make count |> Result.bind (fun counted -> Pattern.repeated counted pattern) |> orElse pattern
    | Loop inner ->
        let pattern = build inner
        Pattern.forever pattern |> orElse pattern
    | Rotate(numerator, denominator, inner) ->
        let pattern = build inner
        Pattern.turned (rat numerator denominator) pattern |> orElse pattern
    | Window(from, until, inner) -> Pattern.gated (whole from) (until |> Option.map whole) (build inner)
    | Slip(stepNumerator, stepDenominator, every, inner) ->
        let pattern = build inner
        Pattern.slipped (rat stepNumerator stepDenominator) (whole every) pattern |> orElse pattern
    | Cut(from, length, inner) ->
        let pattern = build inner
        Pattern.excerpt (whole from) (lengthOf length 1) pattern |> orElse pattern
    | Choose(kind, share, inner) ->
        let pattern = build inner
        let amount = Percent.make share |> good

        let choice =
            match kind with
            | 0 -> Swing amount
            | 1 -> Ghosts(9, amount)
            | 2 -> ChanceAt(1 + share % 4, amount)
            | 3 -> Mutate amount
            | _ -> Humanise(8, amount)

        Pattern.chosen choice pattern |> orElse pattern
    | Steers(value, inner) -> build inner |> Pattern.steered [ whole 0, Steer.set Port.cutoff (float value * 1.0<Hz>) ]
    | Plays(kind, inner) ->
        let manner =
            match kind with
            | 0 -> Strengths(lengthOf 2 1, [ whole 0, Some 40; whole 1, None; rat 3 2, Some 90 ])
            | 1 -> Pedalling(lengthOf 3 1, [ { Down = whole 0; Up = whole 2; Changed = false; Again = false } ])
            | _ -> Volume 3.0

        build inner |> Pattern.mannered manner

let private lengths = Gen.elements [ 1, 4; 1, 3; 1, 2; 1, 1; 3, 2; 2, 1 ]

/// <summary>
/// Generates recipes of finite patterns, no deeper than a depth.
/// </summary>
/// <param name="chance">Whether the recipes may hold choices of chance and groove.</param>
/// <param name="depth">The greatest depth of nesting.</param>
/// <returns>The generator.</returns>
let rec finiteRecipesWith chance depth =
    let leaf =
        Gen.oneof
            [ Gen.map2 (fun value (numerator, denominator) -> Leaf(value, numerator, denominator)) (Gen.choose (0, 3)) lengths
              Gen.map (fun (numerator, denominator) -> Silence(numerator, denominator)) lengths ]

    let several smaller =
        gen {
            let! count = Gen.choose (1, 3)
            return! Gen.listOfLength count smaller
        }

    match depth with
    | 0 -> leaf
    | _ ->
        let smaller = finiteRecipesWith chance (depth - 1)
        let chosen = Gen.map3 (fun kind share inner -> Choose(kind, share, inner)) (Gen.choose (0, 4)) (Gen.elements [ 0; 25; 40; 50; 58; 66; 100 ]) smaller

        Gen.frequency
            [ 4, leaf
              3, Gen.map Sequence (several smaller)
              2, Gen.map Stack (several smaller)
              1, Gen.map2 (fun (numerator, denominator) inner -> Stretch(numerator, denominator, inner)) lengths smaller
              1, Gen.map2 (fun (numerator, denominator) inner -> Delay(numerator, denominator, inner)) lengths smaller
              1, Gen.map2 (fun count inner -> Times(count, inner)) (Gen.choose (1, 3)) smaller
              2, Gen.map2 (fun (numerator, denominator) inner -> Rotate(numerator, denominator, inner)) (Gen.elements [ 1, 1; 1, 2; 3, 2; 2, 1; 5, 3; 0, 1; 4, 1 ]) smaller
              1, Gen.map2 (fun value inner -> Steers(value, inner)) (Gen.choose (1, 3)) smaller
              1, Gen.map2 (fun kind inner -> Plays(kind, inner)) (Gen.choose (0, 2)) smaller
              1, Gen.map2 (fun (from, length) inner -> Cut(from, length, inner)) (Gen.zip (Gen.choose (0, 2)) (Gen.choose (1, 3))) smaller
              (match chance with
               | true -> 3
               | false -> 0),
              chosen ]

/// <summary>
/// Generates recipes of patterns that may be endless: finite ones, ones that repeat for ever, ones that repeat for ever and are moved earlier or later, and ones that sound together with an endless one.
/// </summary>
/// <param name="chance">Whether the recipes may hold choices of chance and groove.</param>
/// <returns>The generator.</returns>
let anyRecipesWith chance =
    let finite = finiteRecipesWith chance 3
    let looping = Gen.map Loop (finiteRecipesWith chance 2)
    let moved = Gen.map2 (fun (numerator, denominator) inner -> Delay(numerator, denominator, inner)) (Gen.elements [ -3, 2; -1, 3; 1, 2; 5, 3; 2, 1 ]) looping
    let both = Gen.map2 (fun one other -> Stack [ one; other ]) looping finite

    let windowed =
        Gen.map3 (fun from until inner -> Window(from, until, inner)) (Gen.choose (-2, 6)) (Gen.elements [ None; Some 3; Some 7 ]) looping

    let slipped =
        Gen.map3
            (fun (stepNumerator, stepDenominator) every inner -> Slip(stepNumerator, stepDenominator, every, inner))
            (Gen.elements [ 1, 4; 1, 2; 1, 1; 3, 2; 0, 1; -1, 3 ])
            (Gen.elements [ 1; 2; 3; 4 ])
            (Gen.oneof [ looping; finite ])

    let cut = Gen.map2 (fun (from, length) inner -> Cut(from, length, inner)) (Gen.zip (Gen.choose (-1, 6)) (Gen.choose (1, 4))) looping

    let steered = Gen.map2 (fun value inner -> Steers(value, inner)) (Gen.choose (1, 3)) (Gen.oneof [ looping; moved; slipped ])

    let played = Gen.map2 (fun kind inner -> Plays(kind, inner)) (Gen.choose (0, 2)) (Gen.oneof [ looping; moved; slipped ])

    Gen.frequency [ 5, finite; 2, steered; 2, played; 3, looping; 2, moved; 1, both; 2, windowed; 2, slipped; 1, cut ]

/// <summary>
/// Generates recipes of patterns that may be endless and may hold choices of chance and groove.
/// </summary>
/// <returns>The generator.</returns>
let anyRecipes () = anyRecipesWith true

/// <summary>
/// Generates recipes of patterns that may be endless and hold no choice, whose events do not depend on the order their voices are listed in.
/// </summary>
/// <returns>The generator.</returns>
let anyRecipesWithoutChance () = anyRecipesWith false

/// <summary>
/// Generates recipes of finite patterns that may hold choices.
/// </summary>
/// <param name="depth">The greatest depth of nesting.</param>
/// <returns>The generator.</returns>
let finiteRecipes depth = finiteRecipesWith true depth

/// <summary>
/// Generates three times in strict order, as numerators over a denominator from a small set, between minus ten and fifteen beats.
/// </summary>
/// <returns>The generator of four fractions in strict order.</returns>
let orderedTimes () =
    let time =
        gen {
            let! denominator = Gen.elements [ 1; 2; 3; 4; 6 ]
            let! numerator = Gen.choose (-10 * denominator, 15 * denominator)
            return rat numerator denominator
        }

    Gen.listOfLength 4 time
    |> Gen.map (List.sortWith Fonia.Music.Rational.compare)
    |> Gen.filter (fun times -> List.distinct times = times)
    |> Gen.map (fun times -> times[0], times[1], times[2], times[3])
