proc stop() {.noreturn.}
proc clamp(x: int): int {.ensures: 0 <= result.}
proc setOut(x: out int)
proc gen[T](x: T): T
proc noDecl(): cint {.nodecl.}
