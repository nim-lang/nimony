# A top-level `{.error.}` whose message is a constant expression with a call.
when true:
  {.error: "first part, " & "second part".}
const a = "a"
{.error: a & "b".}
