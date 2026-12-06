## Type-bound operators that are already in scope still reach the type's
## module: `==` comes from system, so its overload for `Thing` is found in
## `mtbo_type` even though this module does not import it.
import std/syncio
import deps/mtbo_public

echo makeThing() == makeThing()
