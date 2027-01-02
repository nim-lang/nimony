import std/syncio

# C stdio output must survive `quit`: exit must flush it, not just `_exit`.
proc printf(fmt: cstring): cint {.importc, header: "<stdio.h>", varargs.}
proc putchar(c: cint): cint {.importc, header: "<stdio.h>".}

discard printf(cstring"hi %d", 42)
discard putchar(cint 10)
echo "end"
quit 0
