# A branch of a local sum type and an equally named branch of an imported one
# (#3418): the expected type picks the branch, else the local one wins.
import std/[assertions, syncio]
import deps/msumtype_shadow

type
  Command = object
    case
    of Help:
      discard
    of Version:
      discard

proc isVersion(c: Command): bool =
  case c
  of Help: result = false
  of Version: result = true

proc mk(): Command =
  result = Version()

let f: FileVersion = Version(mtime: 3)
assert mtimeOf(f) == 3
assert mtimeOf(Missing()) == -1
assert isVersion(mk())
assert not isVersion(Help())

let local = Version()
assert isVersion(local)

echo "tsumtype_import_shadow: OK"
