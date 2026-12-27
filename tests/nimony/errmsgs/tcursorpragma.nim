# `cursor` is for local variables and object fields
proc onParam(n {.cursor.}: int): int = n
proc onRoutine() {.cursor.} = discard
type OnType {.cursor.} = object
