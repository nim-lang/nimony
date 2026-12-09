# What follows a read decides whether it is the last: these pin the answer
# for the statements after it that the analysis does not walk when nothing in
# them can read the location (`mover.readsNothingFrom`). Loops, `and`, `or`
# and `break` all lower to jumps; each pair of procs has a short name (kept
# inside its token) and a long one (kept in the pool).

proc use(x: sink string) = discard
proc useInt(x: int) = discard
proc addTo(d: var string; x: sink string) = d.add x

proc later(n: int) {.report: "lastuse".} =
  # nothing after the read names `a`, a loop and a `break` included
  var a = "3"
  use(a)
  #[  ^lastuse]#
  var i = 0
  while i < n and (i != 3 or n > 5):
    useInt(i)
    if i > 10: break
    inc i
  for j in 0 ..< n:
    useInt(j)

proc laterLongName(n: int) {.report: "lastuse".} =
  var alongname = "3"
  use(alongname)
  #[  ^lastuse]#
  for j in 0 ..< n:
    useInt(j)

proc inLoop(n: int) {.report: "lastuse".} =
  # the loop leads back to the read: nothing after it names `a` either
  var a = "3"
  for j in 0 ..< n:
    use(a)
    #[  ^notlastuse]#
    useInt(j)

proc inLoopLongName(n: int) {.report: "lastuse".} =
  var alongname = "3"
  for j in 0 ..< n:
    use(alongname)
    #[  ^notlastuse]#
    useInt(j)

proc jumpsThenRedefined(n: int) {.report: "lastuse".} =
  # the walk goes through the loop's jumps to the assignment, which ends it
  var a = "3"
  use(a)
  #[  ^lastuse]#
  for j in 0 ..< n:
    if j > 2: break
    useInt(j)
  a = "4"
  use(a)
  #[  ^lastuse]#

proc jumpsThenRead(n: int) {.report: "lastuse".} =
  var alongname = "3"
  use(alongname)
  #[  ^notlastuse]#
  for j in 0 ..< n:
    if j > 2: break
    useInt(j)
  use(alongname)
  #[  ^lastuse]#

proc storeAfter() {.report: "lastuse".} =
  # `addTo` writes through `a` after it has read both operands
  var a = "3"
  addTo(a, a)
  #[       ^notlastuse]#

proc storeAfterLongName() {.report: "lastuse".} =
  var alongname = "3"
  addTo(alongname, alongname)
  #[               ^notlastuse]#

later(2)
laterLongName(2)
inLoop(2)
inLoopLongName(2)
jumpsThenRedefined(2)
jumpsThenRead(2)
storeAfter()
storeAfterLongName()
