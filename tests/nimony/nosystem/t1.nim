

type
  int* {.magic: Int.}         ## Default integer type; bitwidth depends on
                              ## architecture, but is always the same as a pointer.
  float* {.magic: Float.}
  char* {.magic: Char.}
  typedesc*[T] {.magic: TypeDesc.}
  untyped* {.magic: Expr.}

  TypeOfMode* = enum
    typeOfProc,
    typeOfIter

proc typeof(x: untyped; mode = typeOfIter): typedesc {.magic: TypeOf.}

type
  string* = typeof("")

  Color* = enum
    red = 0, blue = 1

  bool* {.magic: Bool.} = enum ## Built-in boolean type.
    false = 0, true = 1

  Student* = object
    id: int
    name: string

  Data* = tuple[a: int, b: string]

proc `+`*(x, y: int): int {.magic: "AddI".}

func foo(x: int; y: string): int =
  var x {.used.} = "abc"
  result = 4

func overloaded() =
  let someInt {.used.} = `+`(23, 90)
  discard foo(34+56, "xyz")

func overloaded(s: string) =
  discard "with string parameter"

type
  MyObject = object
    x, y: int

var global: MyObject

global.x = 45
discard foo(global.x, "123")
discard global.x.foo("123")

overloaded()
overloaded("abc")
"abc".overloaded
"abc".overloaded()

func discardable(x: int): int {.discardable.} =
  result = x + 7

discardable(123)
discard discardable(123)

func foo_block* =
  var x = 12
  x = 3

  block lab:
    var s {.used.} = 12
    break lab

  block other:
    var s {.used.} = 13
    break other

  block lab:
    var s {.used.} = 14
    break lab

  block late:
    block lab:
      var s {.used.} = 12
      break lab
    block lab2:
      break late

func testPragmaInline*() {.inline.} =
  let data {.used.} = 1

proc `==`*(x, y: int): bool {.magic: "EqI".}

func whileStmt =
  while 1 == 2:
    var s {.used.} = 12
    break

func ifExpr(): int =
  let x =
    if 1 == 1:
      123
    else:
      456
  let y {.used.} =
    if 1 == 2:
      "abc"
    elif 1 == 3:
      return 0
    else:
      "def"
  result =
    if 0 == 1:
      x
    else:
      789

var x = [1, 2, 3]
let u8 = 3'u8
let y = {1'u8, u8, 5'u8, 7'u8..9'u8}
var z = (1, "abc")
z = (2, "def")
var t: tuple[x: int, y: string] = (1, "abc")
t = (x: 2, y: "def")
let tx: int = t.x
let ty: string = t.y

var mt: Data = (1, "abc")
let mta: int = mt.a
let mtb: string = mt.b

const Inf* = 0x7FF0000000000000'f64

let s: float = Inf

proc `[]`*[I;T](a: T; i: I): T {.magic: "ArrGet".}

func foo2 =
  var x = [1, 2, 3]
  let m {.used.} = x[1]

type
  Color1 = enum
    Red1, Blue1, Green1

  Color2 = enum
    Red2 = 0, Blue2 = 1, Green2 = 2

  Color3 = enum
    Red3 = "r1", Blue3 = "r2", Green3 = "r3"

  Color4 = enum
    Red4 = (0, "r1"), Blue4 = (1, "r2"), Green4 = (2, "r3")

  Color5 = enum
    Red5 = "456", Blue5 = 5, Green5 = (7, "r3")


func fooColor =
  var x = Red1
  case x
  of Red1:
    let s {.used.} = 1
  of Blue1:
    let s2 {.used.} = 3
  of Green1:
    let s3 {.used.} = 4
