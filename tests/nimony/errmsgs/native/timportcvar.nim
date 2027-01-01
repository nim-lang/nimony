import std/syncio
let maxPath {.importc: "PATH_MAX", header: "<limits.h>".}: cint
echo maxPath
