# `nimony doc` parses with nifler: a pragma statement on the line after an enum
# is not a pragma of the last field
type E* = enum a, b
{.push inline.}
proc last*(): E = b
{.pop.}
