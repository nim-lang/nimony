{.feature: "implicitGenerics".}
# A named type class binds once, as in Nim 2: the parameters naming it share
# one type, however the name is qualified.
proc f(a: SomeInteger; b: SomeInteger) = discard
f(1'i8, 2'i16)
proc g(a: SomeInteger; b: system.SomeInteger) = discard
g(1'i8, 2'i16)
