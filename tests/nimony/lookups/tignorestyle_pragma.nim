## Under `.feature: "ignoreStyle".` builtin pragma names match the Nim-1
## `cmpIgnoreStyle` rule (fully case-insensitive, underscores ignored,
## including the first character — distinct from the first-char-sensitive
## rule used for ordinary identifiers).

{.feature: "ignoreStyle".}

import std / [assertions, syncio]

func a(): int {.noinline.} = 1
func b(): int {.noInline.} = 2
func c(): int {.no_inline.} = 3
func d(): int {.NoInline.} = 4

# Multi-word pragma name: canonical is `noSideEffect`.
func pureA(): int {.noSideEffect.} = 5
func pureB(): int {.no_side_effect.} = 6
func pureC(): int {.NOSIDEEFFECT.} = 7

assert a() + b() + c() + d() == 10
assert pureA() + pureB() + pureC() == 18

echo "OK"
