# Members of a `{.cyclic.}` group export each other, whole or name by name.
import std/syncio
import deps/[mcyc8_a, mcyc8_c]

echo av(), " ", bv()
echo mcyc8_a.bv(), " ", mcyc8_b.bv(), " ", mcyc8_b.av()
echo cv(), " ", dv(), " ", mcyc8_c.dv()
