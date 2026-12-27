## Const-eval fallback (`executeExpr`) for same-OS cross-CPU targets: the
## initializer is a func call too complex for the native folder (local
## vars, a loop), so the evaluator sub-compile runs. It must be host-built
## -- a target-built evaluator for arm/arm64 cannot execute on an x86_64
## host without an emulator. Regression test for the "Exec format error"
## cross-build failure.

func firstField(s: string): string =
  result = ""
  var i = 0
  while i < s.len and s[i] > ' ':
    result.add s[i]
    inc i

const V = firstField("9.9.9 2026-12-22")

when V != "9.9.9":
  {.error: "const-eval produced the wrong value".}
