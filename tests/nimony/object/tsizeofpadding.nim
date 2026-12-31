# `sizeof` in a `const` counts the padding before and after a field that is
# itself an array, an object, a tuple or a variant part.

import std/syncio

type
  In = object
    v: int
  WithArray = object
    a: int8
    m: array[1, int]
    b: int8
  WithObject = object
    a: int8
    m: In
    b: int8
  WithString = object
    a: int8
    m: string
    b: int8
  Pair = (int8, In, int8)
  Variant = object
    case k: bool
    of true: x: int
    else: y: array[9, char]
    z: int8
  PackedVariant {.packed.} = object
    p: int8
    case k: bool
    of true: x: int
    else: y: array[9, char]
  PackedUnion {.union, packed.} = object
    x: int
    y: array[9, char]

const
  WithArraySize = sizeof(WithArray)
  WithObjectSize = sizeof(WithObject)
  WithStringSize = sizeof(WithString)
  PairSize = sizeof(Pair)
  VariantSize = sizeof(Variant)
  PackedVariantSize = sizeof(PackedVariant)
  PackedUnionSize = sizeof(PackedUnion)
var
  withArray {.noinit.}: WithArray
  withObject {.noinit.}: WithObject
  withString {.noinit.}: WithString
  pair {.noinit.}: Pair
  variant {.noinit.}: Variant
  packedVariant {.noinit.}: PackedVariant
echo "WithArray ", WithArraySize == sizeof(withArray)
echo "WithObject ", WithObjectSize == sizeof(withObject)
echo "WithString ", WithStringSize == sizeof(withString)
echo "Pair ", PairSize == sizeof(pair)
echo "Variant ", VariantSize == sizeof(variant)
echo "PackedVariant ", PackedVariantSize == sizeof(packedVariant)
echo "PackedUnion ", PackedUnionSize # its largest field, without padding
