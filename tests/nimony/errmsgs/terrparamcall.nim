# A call to a routine whose parameter type failed to check.
proc p(x: Undecl): int = 1
discard p(1)
