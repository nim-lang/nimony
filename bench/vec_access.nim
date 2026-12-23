## vec_access — pointer-backed loop shapes matched by the loop vectorizer.
##
## These are the shapes an inlined `[]=` and direct `ptr UncheckedArray`
## indexing leave behind: a store through a bound pointer temp, a direct
## `(pat BASE I)` load, and a store-only fill from a scalar parameter. The
## kernels are deliberately the same shapes as
## `tests/nimony/opt/topt_vec_ptr_access.nim`; the two openArray views cover
## the by-address and direct-index spellings and the two pointer kernels cover
## pointer parameters.
##
## Run directly for a timing:
##
##   bin/nimony n --opt:speed bench/vec_access.nim
##   bin/nimony c --opt:speed bench/vec_access.nim
##
## Under `-d:benchSmoke` the workload shrinks and only the two checksums are
## printed, so the golden `.output` checks values without depending on timing.

import std / [syncio, monotimes]

const
  smoke = defined(benchSmoke)
    ## `hastur` compiles this file with `-d:benchSmoke` (see `bench/hastur.mode`).
    ## The suite asks whether the kernels still build and agree on their
    ## checksums, not how fast they run — a duration has no golden to diff.
  N = when smoke: 32 else: 4096
  Reps = when smoke: 1 else: 500

proc fillView(dst: var openArray[float64]; value: float64) {.noinline.} =
  let n = dst.len
  for i in 0 ..< n:
    dst[i] = value

proc addScaledView(dst: var openArray[float64]; src: openArray[float64];
                   factor: float64) {.noinline.} =
  let n = dst.len
  for i in 0 ..< n:
    dst[i] = dst[i] + factor * src[i]

proc fillPtr(dst: ptr UncheckedArray[float64]; n: int;
             value: float64) {.noinline.} =
  for i in 0 ..< n:
    dst[i] = value

proc addScaledPtr(dst, src: ptr UncheckedArray[float64]; n: int;
                  factor: float64) {.noinline.} =
  for i in 0 ..< n:
    dst[i] = dst[i] + factor * src[i]

proc checksum(a: openArray[float64]): int64 {.noinline.} =
  ## Values in this workload are exact multiples of 0.25, so scaling by 4 makes
  ## the digest integer-only and identical on every backend.
  result = 0
  for i in 0 ..< a.len:
    result = result + int64(a[i] * 4.0)

proc main =
  var a = newSeq[float64](N)
  var b = newSeq[float64](N)
  for i in 0 ..< N:
    a[i] = float64((i mod 7) + 1)
    b[i] = float64(((N - 1 - i) mod 5) + 1)
  let pa = cast[ptr UncheckedArray[float64]](addr a[0])
  let pb = cast[ptr UncheckedArray[float64]](addr b[0])

  when smoke:
    fillView(a, 2.5)
    addScaledView(b, a, 2.0)
    fillPtr(pa, N, 1.5)
    addScaledPtr(pb, pa, N, 0.5)
    echo checksum(a), " ", checksum(b)
  else:
    let t0 = getMonoTime().ticks
    for r in 0 ..< Reps:
      fillView(a, 2.5)
      addScaledView(b, a, 2.0)
      fillPtr(pa, N, 1.5)
      addScaledPtr(pb, pa, N, 0.5)
    let dt = getMonoTime().ticks - t0
    echo "vec_access: ", N, " elements x ", Reps, " reps, ",
         dt div Reps, " ns/rep"
    echo checksum(a), " ", checksum(b)

main()
