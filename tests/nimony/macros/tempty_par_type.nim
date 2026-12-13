# `()` in a type section reaches a macro as an empty `Par` (#3229).
import std/syncio
import deps/marrowtype

type Getter = () --> int

proc answer(): int = 42

let g: Getter = answer
echo g()
