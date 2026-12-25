# `of` and checked conversions on a generic instance another module constructed.
import std/syncio
import deps/[mgeninst, mgeninstmaker]

let a = makeDerived()
let b: Base[int] = Derived[int](v: 1, w: 2)
echo a of Derived[int], " ", b of Derived[int], " ", makeBase() of Derived[int]
echo Derived[int](a).w

let f = makeFloat()
echo f of Derived[float], " ", f of Base[float], " ", f of Derived[int], " ", f of Base[int]

let leaf: RootRef = makeLeaf()
echo leaf of Leaf, " ", leaf of Base[int], " ", leaf of Derived[int]

proc isDerived(x: VBase[int]): bool = x of VDerived[int]
proc isBase(x: VBase[int]): bool = x of VBase[int]
echo isDerived(makeValue()), " ", isDerived(gb), " ", isBase(gb)
