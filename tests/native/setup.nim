## `hastur tests/native`: the native and web back ends' own suite (arkham,
## nifasm, jorogumo, ghast), formerly nativenif's `tests/tester.nim`. The
## tester builds its tools into `tests/native/bin/` (never `bin/`, which the
## rest of the tree runs) and must run from the repository root, which is
## where hastur runs this.
##
## `hastur.mode = skip`: the tree walk would otherwise take `tester.nim` and
## the selftests for test programs. CI runs this suite as a job of its own
## (`native` in .github/workflows/ci.yml), with the cross emulators installed.
import std / [os, osproc]

quit execCmd("nim c -r --hints:off " & quoteShell("tests" / "native" / "tester.nim"))
