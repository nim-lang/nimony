## The dot-call form of the same rule: `getN` is not in scope, so
## `makeThing().getN()` must not find the routine declared next to `Thing`.
import deps/mtbo_public

discard makeThing().getN()
