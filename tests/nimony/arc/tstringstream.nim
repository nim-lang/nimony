import imp/mstringstream

func foo*(x: StringStream) =
  discard

var s = newStringStream()
foo(s)

