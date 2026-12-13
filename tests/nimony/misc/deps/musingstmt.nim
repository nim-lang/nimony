type
  MUsing* = object
    discard

using
  c: MUsing
  y: array[3, float]

func mtest1*(c; y) =
  discard

func mtest2*(c; y: array[3, float]) =
  discard

func mtest3*(c = MUsing(); y; z: int) =
  discard
