## Imported by `foreignuser.nim`, whose plugin reads this module's `.s.nif` for
## the pragmas of `foreignLog`; the incremental driver edits them.
type LogEffect* = object

proc foreignLog*(s: string) {.tags: [LogEffect].} = discard
