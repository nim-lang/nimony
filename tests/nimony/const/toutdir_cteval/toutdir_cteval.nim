# With `--outdir` in `nimony.args`, nested `nimony` builds for compile-time
# evaluation used to link helpers into `outdir` while `runProgram` ran them
# from nimcache (`semos.runProgram` now passes `-o:` into the eval cache).
import std / syncio

func mk(x: int): int = x + 1
const c = mk(3)

when true:
  const w = mk(4)
  echo w

echo c