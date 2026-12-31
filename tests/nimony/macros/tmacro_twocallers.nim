# Two modules that call the same imported macro are checked at once, by a
# process each: every call must get its own expansion.
import std/[syncio, assertions]
import deps/[mcallera, mcallerb]

for i in 0 ..< 20:
  assert valuesA[i] == i
  assert valuesB[i] == 100 + i
echo "ok"
