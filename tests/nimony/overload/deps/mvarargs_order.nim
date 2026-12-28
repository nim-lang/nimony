import std/syncio

type
  B* = object of RootObj
  D* = object of B

proc p*(x: D; y: int32 = 1'i32) = echo "imported"
proc q*(x: D; y: int32 = 1'i32) = echo "imported"
