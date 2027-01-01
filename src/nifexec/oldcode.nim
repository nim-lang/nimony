#
#           nifexec — the "execute" step of the native backend
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

type
  OldCode* = object
    ## A superseded version of a proc.
    start*, stop*: uint64
    digest*, name*: string
    passive*: string          ## the `.passive` proc it is a state of, "": of none
    calls*: string            ## see `nifasm/core/livecalls`
    frame*: string            ## where its return address is

proc shown*(c: OldCode): string =
  ## What to call it when talking to the user, whose source has no states.
  if c.passive.len > 0: c.passive else: c.name
