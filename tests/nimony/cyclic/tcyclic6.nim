# Two `{.cyclic.}` members each use a type-plugin type (`std/vectors`): the
# group runs the plugin round for each, else shoggoth reports "not eliminated".
import std/syncio
import deps/[mcyc6_a, mcyc6_b]

useB()
useA()
