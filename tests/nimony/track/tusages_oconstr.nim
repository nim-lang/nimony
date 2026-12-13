type Obj = object
#    ^usages
proc take(a: Obj) = discard

var o = Obj()
take o
