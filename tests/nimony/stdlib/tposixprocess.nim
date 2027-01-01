## `import std/posix`, as in Nim 2, and the calls that a program that runs and stops
## others needs. Silent on success.

import std/[assertions, syncio]

when defined(posix):
  import std/posix

  let me = getpid()
  assert me > 0

  # pread and pwrite leave the position of the file alone.
  var path = "tposixprocess.tmp"
  let fd = open(path.toCString, O_CREAT or O_RDWR or O_TRUNC, Mode(0o600))
  assert fd >= 0
  var written = ['a', 'b', 'c', 'd']
  assert pwrite(fd, addr written[0], 4, Off(3)) == 4
  var got = ['-', '-']
  assert pread(fd, addr got[0], 2, Off(5)) == 2
  assert got[0] == 'c' and got[1] == 'd'
  assert read(fd, addr got[0], 1) == 1
  assert got[0] == '\0'                 # still at the start, in the hole
  assert close(fd) == 0
  assert unlink(path.toCString) == 0

  proc args(a: var array[4, nil cstring]): CCharArray =
    # cast: `execve` takes `char**`, and a `cstring` is `unsigned char*` in C.
    cast[CCharArray](addr a[0])

  proc ended(pid: Pid): cint =
    var status = cint(0)
    assert waitpid(pid, status, 0) == pid
    assert WIFEXITED(status)
    result = WEXITSTATUS(status)

  # execv passes on the environment.
  var sh: array[4, nil cstring] = [cstring("sh"), cstring("-c"), cstring("test -n \"$PATH\" && exit 7"), nil]
  let child = fork()
  if child == 0:
    discard execv(cstring("/bin/sh"), args(sh))
    exitnow 127
  assert ended(child) == 7

  # WUNTRACED tells about a child that is stopped and has not ended.
  let stopped = fork()
  if stopped == 0:
    discard kill(getpid(), SIGSTOP)
    exitnow 3
  var status = cint(0)
  assert waitpid(stopped, status, WUNTRACED) == stopped
  assert WIFSTOPPED(status) and WSTOPSIG(status) == SIGSTOP
  assert kill(stopped, SIGCONT) == 0
  assert ended(stopped) == 3

  when not rawSyscalls:
    proc onSignal(sig: cint) {.noconv.} = exitnow 40 + sig
    let handler = fork()
    if handler == 0:
      signal(SIGHUP, onSignal)
      discard kill(getpid(), SIGHUP)
      exitnow 1
    assert ended(handler) == 40 + SIGHUP

  when defined(osx) or defined(illumos):
    var attr = SpawnAttr()
    assert posix_spawnattr_init(attr) == 0
    var spawned = Pid(0)
    assert posix_spawn(spawned, cstring("/bin/sh"), nil, addr attr, args(sh),
                       cast[CCharArray](posix_environ)) == 0   # cast: see `args`
    assert ended(spawned) == 7
    assert posix_spawnattr_destroy(attr) == 0
