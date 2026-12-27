# The error quotes the call, which a template's body keeps unexpanded.
template t(x: int) =
  case x
  of instantiationInfo(): discard
  else: discard
