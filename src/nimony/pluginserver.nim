#       Nimony
# (c) Copyright 2026 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## The compiler's side of a plugin's fork server.
##
## Launching a plugin costs far more than running it: exec, the dynamic loader
## and, on macOS, the code-signature/provenance checks for a locally built
## binary take 15-30ms, the plugin's own work a millisecond or two. So a
## plugin is launched once per compiler process, as `<plugin> --serve`, and
## each call is a request to it. The server forks a child per request; the
## child returns into the plugin's normal start-up and runs its body on the
## request's files, from the same state a fresh process would have.
##
## Protocol, one line each way:
##
## - fd 0 of the server: `<in>\t<out>[\t<types>]\n` per call; EOF ends it.
## - fd 3 of the server: `ready\n` once, then the exit code of every call.
##
## stdout and stderr stay the compiler's, as they were for an exec'd plugin.
## A plugin that does not answer `ready` (one built before this existed, or a
## third-party one) is exec'd per call as before; so is every plugin on a
## platform without `fork`.

import std / tables

when defined(posix):
  when defined(nimony):
    import std / posix / posix
    proc execv(path: cstring; argv: ptr UncheckedArray[cstring]): cint {.
      importc: "execv", sideEffect.}
    proc pipeFds(fds: var array[2, cint]): cint = pipe(addr fds[0])
  else:
    import std / posix
    proc pipeFds(fds: var array[2, cint]): cint = pipe(fds)

type
  PluginServer* = object
    pid: int
    toServer: cint    ## write end of the server's stdin
    fromServer: cint  ## read end of the server's fd 3
    usable: bool      ## false: exec the plugin per call

const
  ServeFlag* = "--serve"
  ServerReplyFd = cint 3
  ReadyLine = "ready"

when defined(posix):
  proc writeAll(fd: cint; s: string): bool =
    var s = s
    when defined(nimony):
      let bytes = cast[ptr UncheckedArray[char]](s.toCString)
    else:
      let bytes = cast[ptr UncheckedArray[char]](cstring(s))
    var i = 0
    result = true
    while i < s.len and result:
      let n = write(fd, addr bytes[i], s.len - i)
      if n <= 0:
        result = false
      else:
        i += n

  proc readLineFd(fd: cint; line: var string): bool =
    ## Reads up to the next newline. False on EOF or an error before one.
    line.setLen 0
    var ch = '\0'
    result = false
    var done = false
    while not done:
      if read(fd, addr ch, 1) != 1:
        done = true
      elif ch == '\n':
        result = true
        done = true
      else:
        line.add ch

  proc closeOnExec(fd: cint) =
    # The pipes must not leak into the compiler's other children: a second
    # server holding the write end of the first one's stdin would keep it
    # from ever seeing EOF.
    discard fcntl(fd, F_SETFD, FD_CLOEXEC)

  proc launch(exe: string): PluginServer =
    result = PluginServer(pid: -1, toServer: -1, fromServer: -1, usable: false)
    var req = [cint(-1), cint(-1)]
    var rep = [cint(-1), cint(-1)]
    if pipeFds(req) == 0 and pipeFds(rep) == 0:
      var exeC = exe
      var flag = ServeFlag
      when defined(nimony):
        var argv: array[3, nil cstring] = [exeC.toCString, flag.toCString, nil]
      else:
        var argv = [cstring(exeC), cstring(flag), cstring(nil)]
      let pid = fork()
      if pid == Pid(0):
        # Child: only async-signal-safe work up to execv/_exit.
        discard dup2(req[0], 0)
        discard dup2(rep[1], ServerReplyFd)
        for fd in [req[0], req[1], rep[0], rep[1]]:
          if fd != 0 and fd != ServerReplyFd: discard close(fd)
        when defined(nimony):
          discard execv(exeC.toCString, cast[ptr UncheckedArray[cstring]](addr argv[0]))
        else:
          discard execv(argv[0], cast[cstringArray](addr argv[0]))
        exitnow(127)
      discard close(req[0])
      discard close(rep[1])
      if pid.int < 0:
        discard close(req[1])
        discard close(rep[0])
      else:
        closeOnExec req[1]
        closeOnExec rep[0]
        result.pid = pid.int
        result.toServer = req[1]
        result.fromServer = rep[0]
        var line = ""
        result.usable = readLineFd(result.fromServer, line) and line == ReadyLine

  proc retire(s: var PluginServer) =
    ## Stops using `s`. Closing its stdin ends the server; reaping it here
    ## would wait for that, so a server that already exited is left to init.
    if s.toServer >= 0: discard close(s.toServer)
    if s.fromServer >= 0: discard close(s.fromServer)
    if s.pid > 0:
      var status = cint(0)
      discard waitpid(Pid(s.pid), status, WNOHANG)
    s.toServer = -1
    s.fromServer = -1
    s.usable = false

proc requestLine(inputFile, outputFile, typesFile: string): string =
  result = inputFile & "\t" & outputFile
  if typesFile.len > 0:
    result.add "\t"
    result.add typesFile
  result.add "\n"

proc parseExitCode(line: string; code: var int): bool =
  result = line.len > 0
  code = 0
  for ch in line:
    if ch in {'0'..'9'}:
      code = code * 10 + (ord(ch) - ord('0'))
    else:
      result = false

proc servable(path: string): bool =
  result = true
  for ch in path:
    if ch == '\t' or ch == '\n': result = false

proc serve*(servers: var Table[string, PluginServer];
            exe, inputFile, outputFile, typesFile: string;
            exitCode: var int): bool =
  ## Runs `exe` on the files through its server. False when it has none (the
  ## caller then execs it); `exitCode` is the plugin's otherwise.
  result = false
  when defined(posix):
    if servable(exe) and servable(inputFile) and servable(outputFile) and
        servable(typesFile):
      if not servers.hasKey(exe):
        servers[exe] = launch(exe)
      let s = addr servers.mgetOrPut(exe, PluginServer(pid: -1, toServer: -1,
                                                       fromServer: -1, usable: false))
      if s.usable:
        var line = ""
        if writeAll(s.toServer, requestLine(inputFile, outputFile, typesFile)) and
            readLineFd(s.fromServer, line):
          if parseExitCode(line, exitCode):
            result = true
          else:
            retire s[]
        else:
          # The server died; this call and the later ones are exec'd.
          retire s[]
