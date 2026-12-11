# A routine whose divisors the prover discharged is published with the
# `(div T a d .)` mark; evaluating it at compile time from another module
# reads that body.
import std/syncio
import deps/mconstdiv

const X = f(14)
echo X
