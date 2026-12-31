type
  Tm {.importc: "struct tm", header: "<time.h>", incompleteStruct.} = object
    tm_year: int32
