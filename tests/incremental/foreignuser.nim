## Driver for the incremental suite's foreign-module phase: the plugin reports
## the pragmas `foreignLog` has in `foreigndep.nim`, a module this module
## imports but whose declarations no part of the plugin's input contains.
import std/syncio
import foreigndep

{.plugin: "deps/mforeignuser".}
foreignLog("x")
