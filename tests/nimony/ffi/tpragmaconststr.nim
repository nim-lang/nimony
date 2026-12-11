# A pragma's string argument may be any constant string expression.
import std/syncio
const pre = "my"
func exported(): int {.exportc: pre & "Exported".} = 42
proc viaC(): cint {.importc: "my" & "Exported", nodecl.}
echo exported(), " ", viaC()
