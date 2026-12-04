{.emit: "int s = 12;".}

func foo =
  var s = 12
  {.emit: [s, " = ", 3, ";"].}

foo()