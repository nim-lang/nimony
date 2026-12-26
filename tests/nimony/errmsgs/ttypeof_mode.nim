# a `typeof` mode that is not a constant is an error, not a crash
proc p() =
  var a: typeof(1, (let m = typeOfProc; m))
  var mode = typeOfIter
  var b: typeof(1, mode)
