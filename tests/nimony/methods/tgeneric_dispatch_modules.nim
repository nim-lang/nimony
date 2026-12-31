# Methods of a generic instance another module constructed.
import std/syncio
import deps/[mgeninst, mgeninstmaker]

# The slots have the same order in every module, whichever method it calls first.
proc show(x: Base[int]) =
  echo cc(x), " ", aa(x), " ", bb(x), " ", get(x), " ", put(x, @[1])

show makeBase()
show makeDerived()
show makeLeaf()
show Derived[int](v: 1, w: 2)
show Leaf(v: 3)

# the static class is the other module's instance
echo cc(makeDerived()), " ", aa(makeDerived()), " ", bb(makeDerived()), " ",
  get(makeDerived()), " ", put(makeLeaf(), @[1])
echo early(Derived[int](v: 1, w: 2))

proc run() {.passive.} =
  echo later(makeBase()), " ", later(makeDerived())
run()

# a class whose generic base has a method that does not match the instance
echo late(makeText()), " ", only(Plain[int](v: 1))
