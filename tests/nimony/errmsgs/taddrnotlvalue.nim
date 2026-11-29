# An operand `addr` refuses is reported once, also where a subscript checks
# the `addr` again. A conversion to another type is a value, too.

proc f(): int = 1
(addr f())[] += 1
var x = 1
discard addr float(x)
