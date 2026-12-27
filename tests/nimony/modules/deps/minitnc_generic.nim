# No startup code: the `.global` of a generic routine is initialized by the
# module that instantiates the routine, once for each instance.
proc firstValue(): int = 7
proc tally*[T](x: T): int =
  var seen {.global.} = firstValue()
  {.cast(assumeSync).}:
    inc seen
    result = seen
