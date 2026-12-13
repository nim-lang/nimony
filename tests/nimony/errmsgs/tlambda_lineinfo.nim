# diagnostics inside a proc literal's body point at their own column
import std/syncio
proc p() =
  let q = proc () =
    let w = 1
    let w = 2
    echo zz
  q()
p()
