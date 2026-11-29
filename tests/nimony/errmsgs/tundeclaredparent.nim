# An undeclared parent type is reported once, as an undeclared identifier,
# also when the type is constructed or its fields are iterated.
type
  D = object of Nope
    y: int
var d = D(y: 2)
for f in fields(d): discard f
