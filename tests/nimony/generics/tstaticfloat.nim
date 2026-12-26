import std/syncio

# Two instances that differ only in the value of a `static[float]` argument
# are two instances.

proc value[N: static[float]](): float = N
echo value[0.5](), " ", value[2.5](), " ", value[-3.0]()
echo value[0.0](), " ", value[-0.0]()

type Scale[N: static[float]] = object
proc factor[N: static[float]](s: Scale[N]): float = N
var a: Scale[0.5]
var b: Scale[2.5]
echo factor(a), " ", factor(b)

proc pick(s: Scale[0.5]) = echo "half"
proc pick(s: Scale[2.5]) = echo "two and a half"
pick a
pick b

proc value32[N: static[float32]](): float32 = N
echo value32[0.5'f32](), " ", value32[2.5'f32]()

proc first[A: static[array[2, float]]](): float = A[0]
echo first[[1.5, 2.0]](), " ", first[[2.5, 2.0]]()
