# A set of 1, 2, 4 or 8 bytes is aligned like the integer it is stored as, any
# other set like a byte array: a compile-time `sizeof` agrees with the run time.
import std/syncio
type
  Rec[T] = object
    a: int8
    m: T
    b: int8
  Packed {.packed.} = object
    a: int8
    m: set[range[0..63]]
  Union {.union.} = object
    a: array[5, int8]
    m: set[range[0..31]]
const
  S1 = sizeof(Rec[set[range[0..7]]])
  S2 = sizeof(Rec[set[range[0..15]]])
  S3 = sizeof(Rec[set[range[0..23]]])
  S4 = sizeof(Rec[set[range[0..31]]])
  S8 = sizeof(Rec[set[range[0..63]]])
  S9 = sizeof(Rec[set[range[0..71]]])
  S32 = sizeof(Rec[set[char]])
  SP = sizeof(Packed)
  SU = sizeof(Union)
var bytes: array[sizeof(Rec[set[range[0..63]]]), int8]
echo S1, " ", sizeof(Rec[set[range[0..7]]])
echo S2, " ", sizeof(Rec[set[range[0..15]]])
echo S3, " ", sizeof(Rec[set[range[0..23]]])
echo S4, " ", sizeof(Rec[set[range[0..31]]])
echo S8, " ", sizeof(Rec[set[range[0..63]]])
echo S9, " ", sizeof(Rec[set[range[0..71]]])
echo S32, " ", sizeof(Rec[set[char]])
echo SP, " ", sizeof(Packed)
echo SU, " ", sizeof(Union)
echo bytes.len
