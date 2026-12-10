# mimalloc is built in release mode: a debug build turns on its error and
# warning messages on stderr (`mi_option_show_errors`, option 0) for every
# program, e.g. a normal fallback warning on 32-bit targets.
import std/syncio

proc miOptionIsEnabled(option: cint): bool {.importc: "mi_option_is_enabled".}

echo miOptionIsEnabled(0)
