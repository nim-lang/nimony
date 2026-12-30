# Induction-variable strength reduction on aggregate-element arrays:
# walking a pointer per struct array on scaled-index targets avoids recomputing
# `base + idx * sizeof(T)` for every field read/write inside the loop.

import std/syncio

type
  Vec3 = object
    x, y, z, pad: float32
  Health = object
    hp, maxHp: int32
  Pixel = object
    r, g, b: uint8

proc stepPos(p, v: ptr UncheckedArray[Vec3]; n: int) {.noinline.} =
  for i in 0 ..< n:
    p[i].x = p[i].x + v[i].x
    p[i].y = p[i].y + v[i].y
    p[i].z = p[i].z + v[i].z

proc stepMixed(p: ptr UncheckedArray[Vec3]; h: ptr UncheckedArray[Health];
               delta: ptr UncheckedArray[int32]; n: int) {.noinline.} =
  for i in 0 ..< n:
    p[i].x = p[i].x + 1.0'f32
    h[i].hp = h[i].hp + delta[i]

# More pointers than registers: an 8-bit operand that needs an address of its own.
proc blend(dst, src: ptr UncheckedArray[Pixel]; luma, alpha: ptr UncheckedArray[uint8];
           n, shift: int) {.noinline.} =
  for i in 0 ..< n:
    dst[i].r = luma[i] + src[i].r
    dst[i+shift].g = alpha[i] + src[i shr 1].g

proc mirror(dst, src: ptr UncheckedArray[Pixel]; luma, alpha: ptr UncheckedArray[uint8];
            n, shift: int) {.noinline.} =
  for i in 0 ..< n:
    dst[i].r = src[i+shift].r + src[n - i].r + src[i].r
    dst[i].g = luma[i] * alpha[i]

proc run =
  var pos = [
    Vec3(x: 1.0'f32, y: 2.0'f32, z: 3.0'f32, pad: 0.0'f32),
    Vec3(x: 4.0'f32, y: 5.0'f32, z: 6.0'f32, pad: 0.0'f32),
    Vec3(x: 7.0'f32, y: 8.0'f32, z: 9.0'f32, pad: 0.0'f32),
  ]
  var vel = [
    Vec3(x: 0.5'f32, y: 1.0'f32, z: 1.5'f32, pad: 0.0'f32),
    Vec3(x: 2.0'f32, y: 2.5'f32, z: 3.0'f32, pad: 0.0'f32),
    Vec3(x: 3.5'f32, y: 4.0'f32, z: 4.5'f32, pad: 0.0'f32),
  ]
  var hp = [Health(hp: 10'i32, maxHp: 100'i32), Health(hp: 20'i32, maxHp: 100'i32), Health(hp: 30'i32, maxHp: 100'i32)]
  var delta = [1'i32, 2'i32, 3'i32]

  let pp = cast[ptr UncheckedArray[Vec3]](addr pos[0])
  let vp = cast[ptr UncheckedArray[Vec3]](addr vel[0])
  let hpPtr = cast[ptr UncheckedArray[Health]](addr hp[0])
  let dp = cast[ptr UncheckedArray[int32]](addr delta[0])

  # Zero-trip guard
  stepPos(pp, vp, 0)
  stepPos(pp, vp, 3)
  stepMixed(pp, hpPtr, dp, 3)

  var sumX = 0
  var sumY = 0
  var sumZ = 0
  var sumHp = 0
  for i in 0 ..< 3:
    sumX = sumX + int(pos[i].x * 2.0'f32)
    sumY = sumY + int(pos[i].y * 2.0'f32)
    sumZ = sumZ + int(pos[i].z * 2.0'f32)
    sumHp = sumHp + int(hp[i].hp)
  echo sumX, " ", sumY, " ", sumZ, " ", sumHp

  var px = default(array[24, Pixel])
  var pl = default(array[24, uint8])
  for i in 0 ..< 24:
    px[i] = Pixel(r: uint8(i), g: uint8(i), b: uint8(i))
    pl[i] = uint8(100 + i)
  let dst = cast[ptr UncheckedArray[Pixel]](addr px[0])
  let src = cast[ptr UncheckedArray[Pixel]](addr px[12])
  let plane = cast[ptr UncheckedArray[uint8]](addr pl[0])
  blend(dst, src, plane, plane, 6, 1)
  for i in 0 .. 6: write stdout, $px[i].r & "/" & $px[i].g & " "
  echo ""
  mirror(dst, src, plane, plane, 6, 1)
  for i in 0 .. 6: write stdout, $px[i].r & "/" & $px[i].g & " "
  echo ""

run()
