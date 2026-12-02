# planetis-m/nimony-bugs-llms#557: a generic routine is not a proc value; the
# error for the quoted `$` carries the name's position
let f: proc (x: int): string {.nimcall.} = `$`
