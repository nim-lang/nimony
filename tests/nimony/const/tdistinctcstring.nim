# A string literal or `const` string converts to a `distinct cstring` like it
# does to `cstring`. The values live in procs, where the native back end can
# emit them too; ffi/timportcdistinctcstring has the module-level ones.
import std/syncio

type
  Dist = distinct cstring
  Dist2 = distinct Dist
  Gen[T] = distinct cstring
  Obj = object
    d: Dist

const Text = "const string"

proc show(d: Dist) = echo cstring(d)
proc ret(): Dist = Dist("returned")
proc make[T](): T = T("generic")

proc main =
  show Dist("xy")
  show Dist("a literal too long for a short string")
  show Dist(Text)
  show ret()
  show make[Dist]()
  show Dist(Dist2("direct"))
  show Dist(Dist2(Dist("nested")))
  echo cstring(Gen[int]("instance"))
  let o = Obj(d: Dist("field"))
  show o.d
  let a = [Dist("first"), Dist("second")]
  show a[1]
  echo cstring(Dist(nil)) == nil
main()
