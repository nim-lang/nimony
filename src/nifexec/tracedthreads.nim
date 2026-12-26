#
#           nifexec — the threads of a traced program
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## What `child_linux` knows about a thread, and what it decides when the thread has
## something to report. The system calls are not here: `proofs/live_patch.nim` runs
## these procs on every input there is, and what they answer is that part of its model.

type
  TracedThread* = object
    known*: bool              ## it has reported in
    due*: bool                ## a SIGSTOP of ours has not been reported yet
    stopped*: bool            ## it is to stay so until `resume`
    signal*: cint             ## the one that had stopped it, to go on with; 0 is none

  Report* = enum
    hasStarted                ## another thread
    gotStop                   ## a SIGSTOP; also the first report of a new thread
    gotSignal                 ## any other signal

  Answer* = enum
    stay
    goOn
    goOnWithSignal

func reported*(t: var TracedThread; what: Report; signal: cint; stopping: bool): Answer =
  ## `stopping`: a stopped thread is to stay so.
  result = if stopping: stay else: goOn
  if not t.known:
    t.known = true                                 # a new thread is born stopped
  elif what == hasStarted:
    result = goOn
  elif what == gotStop and t.due:
    # Late, if a signal of the program had stopped the thread already.
    t.due = false
  elif stopping:
    # It stays where it is: going on with the signal is the only way to pass on
    # who sent it and the value that came with it.
    t.signal = signal
  else:
    result = goOnWithSignal                        # the program's own business
  if result == stay: t.stopped = true

func needsStop*(t: var TracedThread): bool =
  ## Whether to send it a SIGSTOP. One that is still on its way will do.
  result = not t.due
  t.due = true

func resume*(t: var TracedThread): cint =
  ## The signal the stopped thread goes on with.
  result = t.signal
  t.signal = 0
  t.stopped = false
