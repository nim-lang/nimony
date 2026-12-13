type int {.magic: Int.}

type Foo = object

func `bar=`(x: Foo; y: int) = discard
func `[]=`(x: Foo; y: int; z: int) = discard

var foo: Foo
foo.bar = 123
foo[123] = 456
