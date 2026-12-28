# The conversion of a slot is named with its module, which the caller does not
# import.
import deps/mvarargs_slot

show("a", 2)
showAfter(1, 3)
Base().show("b")
callback(4)
