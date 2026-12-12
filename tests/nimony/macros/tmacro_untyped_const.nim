# issue #3417: an untyped `const` in a macro with a parameter
import std/[macros, syncio]

macro twice(n: untyped): untyped =
  const factor = 2
  result = newIntLitNode(n.intVal * factor)

macro addSuffix(n: untyped): untyped =
  block:
    const suffix = "!"
    const typed: string = "?"
    result = newStrLitNode(n.strVal & suffix & typed)

discard twice(21)
echo twice(21)
echo addSuffix("hi")
