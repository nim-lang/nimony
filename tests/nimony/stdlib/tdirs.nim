import std/[assertions, dirs, files, os, syncio]

proc main =
  block:
    # issue #2159
    let testdir = getTempDir() / "nimony_test_dir"
    try:
      createDir(path(testdir))
    except:
      quit "createDir test failed"

proc failsToCreate(dir: Path): bool =
  result = false
  try:
    discard existsOrCreateDir(dir)
  except:
    result = true

proc existence() {.raises.} =
  let base = path(getTempDir()) / path("nimony_tdirs_exists")
  removeDir(base)
  assert not dirExists(base)
  assert failsToCreate(base / path("sub")) # does not create parents
  assert not dirExists(base)
  assert not existsOrCreateDir(base)
  assert dirExists(base)
  assert existsOrCreateDir(base)
  assert not fileExists(base)

  let file = base / path("file")
  assert not fileExists(file)
  writeFile($file, "x")
  assert fileExists(file)
  assert not dirExists(file)
  assert failsToCreate(file) # exists, but is no directory
  removeDir(base)

main()
try:
  existence()
except:
  quit "existence test failed"
