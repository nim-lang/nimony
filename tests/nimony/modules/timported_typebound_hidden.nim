## An undeclared callee must not be resolved through the module of an
## argument's type. `getN` lives in `mtbo_type`, which this module never
## imports; only `mtbo_public` is in scope.
import deps/mtbo_public

discard getN(makeThing())
