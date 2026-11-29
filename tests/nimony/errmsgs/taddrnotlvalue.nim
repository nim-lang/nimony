# An operand `addr` refuses is reported once, also where a subscript checks
# the `addr` again.

proc f(): int = 1
(addr f())[] += 1
