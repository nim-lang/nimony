# A local that a macro expansion declares is exempt from the unused check,
# as one from a template expansion is: the caller cannot mark it `{.used.}`.
import std / [syncio, macros]

macro declTmp(): untyped =
  result = parseStmt("let tmp = 1\necho \"macro local\"")

proc p() =
  declTmp()
p()
