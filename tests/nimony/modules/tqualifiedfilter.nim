# The filter of an `import` does not apply to qualified access, re-exported
# names included.
import std/syncio
from deps/mqualfilter_nil import nil
from deps/mqualfilter_from import qthree
import deps/mqualfilter_except except qtwo, qthree
from deps/mqualfilter_chain as chain import nil

echo mqualfilter_nil.qthree(), " ", mqualfilter_nil.qtwo()
echo qthree(), " ", mqualfilter_from.qtwo()
echo mqualfilter_except.qthree(), " ", mqualfilter_except.qtwo()
echo chain.qthree(), " ", chain.qtwo()
