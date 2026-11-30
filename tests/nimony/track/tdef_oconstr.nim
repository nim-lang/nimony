type Obj = object
proc take(a: Obj) = discard

var o = Obj()
#       ^def
take o
