namespace Fandango.Kernel

open Fonia
open Fonia.Music

type Pattern<'a>

module Pattern =

    val rest: length: Length -> Pattern<'a>

    val value: value: 'a -> length: Length -> Pattern<'a>

    val inOrder: patterns: Pattern<'a> list -> Pattern<'a>

    val together: patterns: Pattern<'a> list -> Pattern<'a>

    val shifted: distance: Rational -> pattern: Pattern<'a> -> Result<Pattern<'a>, KernelFault>

    val fitted: length: Length -> pattern: Pattern<'a> -> Result<Pattern<'a>, KernelFault>

    val repeated: count: Count -> pattern: Pattern<'a> -> Result<Pattern<'a>, KernelFault>

    val forever: pattern: Pattern<'a> -> Result<Pattern<'a>, KernelFault>

    val turned: distance: Rational -> pattern: Pattern<'a> -> Result<Pattern<'a>, KernelFault>

    val gated: from: Rational -> until: Rational option -> pattern: Pattern<'a> -> Pattern<'a>

    val slipped: step: Rational -> every: Rational -> pattern: Pattern<'a> -> Result<Pattern<'a>, KernelFault>

    val excerpt: from: Rational -> length: Length -> pattern: Pattern<'a> -> Result<Pattern<'a>, KernelFault>

    val chosen: choice: Choice<'a> -> pattern: Pattern<'a> -> Result<Pattern<'a>, KernelFault>

    val steered: acts: (Rational * Act) list -> pattern: Pattern<'a> -> Pattern<'a>

    val mannered: manner: Manner -> pattern: Pattern<'a> -> Pattern<'a>

    val begunAt: beat: Rational -> before: Pattern<'a> list -> pattern: Pattern<'b> -> Pattern<'b>

    val withinCycle: change: (Pattern<'a> -> Result<Pattern<'a>, KernelFault>) -> pattern: Pattern<'a> -> Result<Pattern<'a>, KernelFault>

    val rearranged: change: (Pattern<'a> -> Result<Pattern<'a>, KernelFault>) -> pattern: Pattern<'a> -> Result<Pattern<'a>, KernelFault>

    val once: pattern: Pattern<'a> -> Pattern<'a>

    val voice: number: int -> pattern: Pattern<'a> -> Result<Pattern<'a>, KernelFault>

    val extent: pattern: Pattern<'a> -> Extent

    val grid: pattern: Pattern<'a> -> Length option

    val query: seed: Seed -> window: Span -> pattern: Pattern<'a> -> Event<'a> list

    val merged: events: Event<'a> list -> Event<'a> list when 'a: equality

    val (|Onset|_|): event: Event<'a> -> unit option
