# std/dirs moveDir: a rename within one filesystem, and the same results
# across filesystems. The latter needs /dev/shm, so it runs on Linux only.
import std/[assertions, dirs, files, os, symlinks, syncio]

proc acrossFilesystems(base, dest: Path) {.raises.} =
  let source = base / path("src")
  removeDir(dest)

  # the permissions move, too
  createDir(source / path("private"))
  writeFile($(source / path("private/secret")), "x")
  setFilePermissions(source / path("private/secret"), {fpUserRead, fpUserWrite})
  setFilePermissions(source / path("private"), {fpUserRead, fpUserWrite, fpUserExec})
  moveDir(source, dest)
  assert not dirExists(source)
  assert getFilePermissions(dest / path("private/secret")) == {fpUserRead, fpUserWrite}
  assert getFilePermissions(dest / path("private")) == {fpUserRead, fpUserWrite, fpUserExec}
  removeDir(dest)

  # a missing source is an error and creates nothing
  var err = Success
  try:
    moveDir(source, dest)
  except ErrorCode as e:
    err = e
  assert err == NameNotFound
  assert not dirExists(dest)

  # a symlink to a directory is moved itself, its target is left alone
  createDir(source)
  writeFile($(source / path("f")), "new")
  let link = base / path("link")
  createSymlink(source, link)
  moveDir(link, dest)
  assert not symlinkExists(link)
  assert symlinkExists(dest)
  assert readFile($(source / path("f"))) == "new"
  removeFile(dest)

  # an empty dest is replaced, another one is left alone
  createDir(dest)
  moveDir(source, dest)
  assert readFile($(dest / path("f"))) == "new"
  createDir(source)
  writeFile($(source / path("f")), "newer")
  err = Success
  try:
    moveDir(source, dest)
  except ErrorCode as e:
    err = e
  assert err != Success
  assert readFile($(source / path("f"))) == "newer"
  assert readFile($(dest / path("f"))) == "new"
  removeDir(source)
  removeDir(dest)

proc main() {.raises.} =
  let base = path(getTempDir()) / path("nimony_tmovedir")
  discard tryRemoveFile(base / path("b/f"))
  discard tryRemoveFile(base / path("a/f"))
  removeDir(base / path("a"))
  removeDir(base / path("b"))
  removeDir(base / path("c"))
  removeDir(base)
  createDir(base / path("a"))
  writeFile($(base / path("a/f")), "content")

  moveDir(base / path("a"), base / path("b"))
  echo dirExists($(base / path("a")))
  echo readFile($(base / path("b/f")))

  # a missing source
  var err = Success
  try:
    moveDir(base / path("a"), base / path("c"))
  except ErrorCode as e:
    err = e
  echo err == NameNotFound
  echo dirExists($(base / path("c")))

  when defined(linux):
    if dirExists(path("/dev/shm")):
      acrossFilesystems(base, path("/dev/shm/nimony_tmovedir"))

  removeFile(base / path("b/f"))
  removeDir(base / path("b"))
  removeDir(base)

try:
  main()
except:
  quit "tmovedir: unexpected error"
