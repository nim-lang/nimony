import std / syncio
import deps / gpupragma

{.plugin: "deps/gpucheck".}

func helper(x: int): int {.gpu.} = x + 1
func kernel(x: int): int {.gpu.} = helper(x) * 2

echo kernel(20)
