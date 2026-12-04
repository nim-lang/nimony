
type
  StringStream* = ref object of RootObj
    ## A string stream object.
    data*: string ## A string data.

func newStringStream*(): StringStream =
  result = StringStream()
