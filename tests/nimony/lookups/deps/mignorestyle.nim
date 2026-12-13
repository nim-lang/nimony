# Helper for `tignorestyle.nim`. Exports identifiers in a particular spelling
# so the importing test (which opts into `.feature: "ignoreStyle".`) can refer
# to them with varied casing / underscores.

func myProcName*(x: int): int = x + 1

type
  HttpStatus* = enum
    httpOk, httpNotFound

func useFromHere*(x: int): int = myProcName(x)
