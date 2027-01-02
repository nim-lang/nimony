import std / syncio
import deps / mqualifiedtemplate1

let e = E(v: @[4, 5])
echo first(e)
echo twice(first(e))
echo quoted(e.v)
