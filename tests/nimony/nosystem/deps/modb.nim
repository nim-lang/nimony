
type
  int* {.magic: Int.}

func use*(x: int) = discard

type
  char* {.magic: Char.}
  typedesc*[T] {.magic: TypeDesc.}
  untyped* {.magic: Expr.}

  TypeOfMode* = enum
    typeOfProc,
    typeOfIter

proc typeof(x: untyped; mode = typeOfIter): typedesc {.magic: TypeOf.}

type
  string* = typeof("")

func useOverloaded*(x: string) = discard
func useOverloaded*(x: int) = discard
