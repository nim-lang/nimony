## An explicit `export` still forwards the type's module, so `getN` is in
## scope through the re-export and the call must keep working.
import std/syncio
import deps/mtbo_reexport

echo getN(makeThing())
