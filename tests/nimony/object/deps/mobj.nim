type
  FileStream* = object of RootObj


func newFileStream*(): FileStream =
  result = FileStream()
