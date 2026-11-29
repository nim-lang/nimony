type
  Obj = object
  ObjRef = ref Obj

proc take(b: ObjRef) = discard
#            ^def
