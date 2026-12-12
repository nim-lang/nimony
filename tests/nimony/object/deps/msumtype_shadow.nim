type
  FileVersion* = object
    case
    of Missing:
      discard
    of Version:
      mtime*: int

proc mtimeOf*(f: FileVersion): int =
  case f
  of Missing: result = -1
  of Version(mtime): result = mtime
