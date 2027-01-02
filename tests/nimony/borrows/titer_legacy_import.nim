# A loop keeps the `legacyBorrows` of the module that wrote it when an iterator
# carries it into another module.
import std/syncio
import deps/mlegacyiter

for x in replacing(5): echo x

var n = 2
var rounds = 0
for i in 0 ..< n: # this module has the default rules
  n = 10
  inc rounds
echo rounds
