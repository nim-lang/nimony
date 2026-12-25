## Runtime smoke checks for the uid/access/flock/poll bindings: each call
## must link and behave on Linux (values are environment-specific, so
## only deterministic facts are asserted). Silent on success.

import std/[assertions, syncio]

when defined(posix) and defined(linux):
  import std/posix/posix

  # Identity getters link and run (effective/real ids are environment data).
  discard getuid()
  discard geteuid()
  discard getgid()
  discard getegid()

  # access: a made-up path does not exist; "/" is searchable by everyone.
  assert access("/nonexistent-nimony-posix-probe", F_OK) != 0
  assert access("/", X_OK) == 0

  # stat: "/" is a directory; st_uid/st_gid are readable typed fields.
  var st = default(Stat)
  assert stat("/", st) == 0
  assert S_ISDIR(st.st_mode)
  discard int(st.st_uid)
  discard int(st.st_gid)

  # flock: second NB locker on a separate fd is refused until unlock.
  var lockPath = "tposixids.lock"
  let fd1 = open(lockPath.toCString, O_CREAT or O_RDWR, Mode(0o600))
  assert fd1 >= 0
  assert flock(fd1, LOCK_EX or LOCK_NB) == 0
  let fd2 = open(lockPath.toCString, O_RDWR)
  assert fd2 >= 0
  assert flock(fd2, LOCK_EX or LOCK_NB) != 0
  assert flock(fd1, LOCK_UN) == 0
  assert flock(fd2, LOCK_EX or LOCK_NB) == 0
  assert flock(fd2, LOCK_UN) == 0
  discard close(fd1)
  discard close(fd2)
  assert unlink(lockPath.toCString) == 0

  # poll: empty pipe times out; after a write it reports POLLIN.
  var fds = default(array[2, cint])
  assert pipe(addr fds[0]) == 0
  var pfd = PollFd(fd: fds[0], events: POLLIN, revents: 0)
  assert poll(addr pfd, 1, 0) == 0
  var ch = 'x'
  assert write(fds[1], addr ch, 1) == 1
  assert poll(addr pfd, 1, 1000) == 1
  assert (pfd.revents and POLLIN) != 0
  discard close(fds[0])
  discard close(fds[1])
