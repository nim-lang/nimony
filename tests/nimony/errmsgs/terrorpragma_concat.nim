# A top-level `{.error.}` whose message is a constant expression with a call.
when true:
  {.error: "first part, " & "second part".}
const a = "a"
{.error: a & "b".}
# A template parameter or a generic's typevar in the message (llms#574).
template fail(s: string) = {.error: s.}
fail("from a template")
proc p[T](x: T) =
  when T is int:
    {.error: "size " & $sizeof(T).}
p(1.5)
p(1)
