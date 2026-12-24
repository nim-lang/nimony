import std/[os, assertions, syncio]
from std/paths import path, `/`, `$`
from std/files import removeFile

when defined(posix):
  assert quoteShellPosix("ls") == "ls"
  assert execShellCmd("ls") == 0
  assert getEnv("PATH").len > 0   # `std/os` re-exports `std/envvars`

proc main =
  let tmpFile = getTempDir() / "nimony_getfilesize_test.tmp"
  try:
    writeFile(tmpFile, "abcd")
    assert getFileSize(tmpFile) == 4'i64
  except:
    quit "getFileSize test failed"
  try:
    writeFile(tmpFile, [byte 0x7F, 0x45, 0x4C, 0x46, 0])   # the `openArray[byte]` overload
    assert getFileSize(tmpFile) == 5'i64
    assert readFile(tmpFile)[1] == 'E'
    setFilePermissions(tmpFile, {fpUserRead, fpUserWrite, fpUserExec})
  except:
    quit "writeFile(bytes)/setFilePermissions test failed"
  var raised = false
  try:
    setFilePermissions(tmpFile & ".missing", {fpUserRead})
  except:
    raised = true
  assert raised

proc pathOverloads() {.raises.} =
  let dir = path(getTempDir())
  let file = dir / path("nimony_tos_path.tmp")
  writeFile($file, "abcd")
  assert getFileSize(file) == 4'i64
  assert fileExists(file)        # `std/os` has the `Path` versions too
  assert not dirExists(file)
  assert dirExists(dir)
  removeFile(file)
  assert not fileExists(file)

main()
try:
  pathOverloads()
except:
  quit "Path overloads test failed"
echo "ok"
