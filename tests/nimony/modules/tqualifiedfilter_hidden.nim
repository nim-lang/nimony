# Without a qualifier the filter of an `import` applies, and a qualifier finds
# only what the module exports.
from deps/mqualfilter_nil import nil
from deps/mqualfilter_only import nil

discard qtwo()
discard mqualfilter_only.qone()
