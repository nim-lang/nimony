## Bootstrap installer for `hastur install`. Cross-platform.
##
## On **Windows** it downloads a winlibs MinGW+LLVM bundle (gcc 14.2.0 +
## LLVM 19.1.7 — gcc for the default `--cc:gcc` path, clang + ld.lld for
## the `--cc:clang` native-PE-TLS path) plus Nim's Windows DLL deps,
## both into `external/`. Inspired by Nim's `tools/finish.nim` (curl +
## 7z) but without registry mutation.
##
## On **all OSes** it writes virtual-env activation scripts at the
## project root that prepend the toolchain paths to `$PATH` for the
## current shell. Pattern lifted from atlas's `nimenv.nim`: each script
## defines a `deactivate` that restores the original `PATH` and prompt,
## so activation is reversible and never leaks into the user's
## persistent environment. The scripts know:
##   - `<projroot>/bin/`            — Nimony's built tools
##   - `<projroot>/external/...`    — vendored MinGW+LLVM (Windows only)
##
## `tools/install.sh` and `tools/install.ps1` download the `hastur` of the latest
## release on its own and run `hastur install-release [version]`, which unpacks
## that release to `<root>/<version>` and runs its `hastur install`. `<root>` is
## `~/.nimony` or `$NIMONY_ROOT`; nothing outside of it is written.
##
## An **installed release** (made by `hastur package`) is recognized by its `release.txt`. It lives in
## `<root>/<version>`, next to the other installed versions, and
## `<root>/current` is a symlink to the default one; on Windows, where symlinks
## need special rights, it is a directory junction. There
##   - `hastur install` writes the activation script into the release and makes
##     it the default;
##   - `hastur install <version>` downloads that release first, if need be, and
##     leaves the rest to its own `hastur install`.

import std / [os, osproc, strutils, syncio]
import ".." / ".." / lib / std / crypto / sha2
when defined(windows):
  from std / winlean import removeDirectoryW
  import std / widestrs

const
  ReleaseMarker* = "release.txt"
    ## Holds `<version> <platform>`.
  ReleasesUrl = "https://github.com/nim-lang/nimony/releases"
  WinlibsUrl64* =
    "https://github.com/brechtsanders/winlibs_mingw/releases/download/" &
    "14.2.0posix-19.1.7-12.0.0-msvcrt-r3/" &
    "winlibs-x86_64-posix-seh-gcc-14.2.0-llvm-19.1.7-mingw-w64msvcrt-12.0.0-r3.7z"
  WinlibsUrl32* =
    "https://github.com/brechtsanders/winlibs_mingw/releases/download/" &
    "14.2.0posix-19.1.7-12.0.0-msvcrt-r3/" &
    "winlibs-i686-posix-dwarf-gcc-14.2.0-llvm-19.1.7-mingw-w64msvcrt-12.0.0-r3.7z"
  WindepsUrl* = "https://nim-lang.org/download/windeps.zip"
  # SHA-256 of each archive, pinned here so a swapped download is caught
  # before it is unpacked and put on PATH. The winlibs ones are the
  # `.sha256` files of that release; windeps.zip as served since 2021-03-30.
  WinlibsSha64 = "4a0fd9b9621c3a82cc4f2700cc07c73fc056da50ff147d63828f2899ca3d7d8e"
  WinlibsSha32 = "08acfc9cec55bff13e984dba6337264acef8e7e9f263007f78bba249f1e83147"
  WindepsSha = "fcf5eb0c3b17afc08556211a51efc90fa9affaf83ca8a3e7f082e8527f590476"

# --- activation scripts ----------------------------------------------------
#
# `$1` is the `;` (Windows) / `:` (POSIX) joined PATH-prefix string the
# script will prepend to the inherited `PATH`. We keep the original
# `PATH` and prompt aside under `_OLD_NIMONY_*` so `deactivate` can
# restore them. Same shape as atlas's nimenv activation scripts.

# Note: these templates are fed through `strutils.%`, which expands `$1`
# from a positional arg and reads `$$` as a literal `$`. Every shell-level
# `$NAME` / PowerShell `$env:` therefore needs to be written as `$$NAME` /
# `$$env:` so the format step doesn't try to substitute it. Same trick
# atlas's nimenv.nim uses.

const
  ShellActivate = """
# Source from your shell:  source activate.sh
if [ -z "$${_OLD_NIMONY_PATH+x}" ]; then
    export _OLD_NIMONY_PATH="$$PATH"
    export _OLD_NIMONY_PS1="$${PS1:-}"
fi

export PATH="$1:$$PATH"
export PS1="(nimony) $${PS1:-}"

deactivate() {
    if [ -n "$${_OLD_NIMONY_PATH+x}" ]; then
        export PATH="$$_OLD_NIMONY_PATH"
        export PS1="$$_OLD_NIMONY_PS1"
        unset _OLD_NIMONY_PATH
        unset _OLD_NIMONY_PS1
        unset -f deactivate
    else
        echo "Not in an activated nimony environment"
    fi
}
"""

  BatchActivate = """
@echo off
REM Run from cmd:  activate.bat
if not defined _OLD_NIMONY_PATH set "_OLD_NIMONY_PATH=%PATH%"
if not defined _OLD_NIMONY_PROMPT set "_OLD_NIMONY_PROMPT=%PROMPT%"
set "PATH=$1;%PATH%"
set "PROMPT=(nimony) %PROMPT%"
doskey deactivate=if defined _OLD_NIMONY_PATH (set "PATH=%%_OLD_NIMONY_PATH%%" ^& set "PROMPT=%%_OLD_NIMONY_PROMPT%%" ^& set "_OLD_NIMONY_PATH=" ^& set "_OLD_NIMONY_PROMPT=") else (echo Not in an activated nimony environment)
"""

  PowerShellActivate = """
# Source from PowerShell:  . .\activate.ps1
if (-not $$env:_OLD_NIMONY_PATH) {
    $$env:_OLD_NIMONY_PATH = $$env:PATH
    $$global:_OLD_NIMONY_PROMPT = (Get-Item Function:\prompt).ScriptBlock
}

$$env:PATH = "$1;$$env:PATH"

function global:prompt {
    "(nimony) " + (& $$global:_OLD_NIMONY_PROMPT)
}

function global:deactivate {
    if ($$env:_OLD_NIMONY_PATH) {
        $$env:PATH = $$env:_OLD_NIMONY_PATH
        Remove-Item Env:\_OLD_NIMONY_PATH
        Set-Item Function:\prompt $$global:_OLD_NIMONY_PROMPT
        Remove-Variable -Name _OLD_NIMONY_PROMPT -Scope Global
        Remove-Item Function:\deactivate
    } else {
        Write-Host "Not in an activated nimony environment"
    }
}
"""

# --- helpers ---------------------------------------------------------------

proc sha256File*(path: string): string =
  var f = open(path, fmRead)
  defer: close(f)
  var s = initSha256()
  var chunk = newSeq[byte](1 shl 20)
  while true:
    let n = readBuffer(f, addr chunk[0], chunk.len)
    if n <= 0: break
    s.update(toOpenArray(chunk, 0, n - 1))
  result = toHex(finish(s))

proc curlExe(): string =
  result = findExe("curl")
  if result.len == 0:
    quit "hastur install: `curl` not found in PATH" &
         (when defined(windows): " (install via winget: `winget install curl.curl`)"
          else: " (install via your package manager)")

proc fetch(url, dest: string; quiet = false) =
  let cmd = curlExe().quoteShell & (if quiet: " -sS" else: "") & " --proto =https,file -L --fail -o " & dest.quoteShell & " " &
            url.quoteShell
  # Not `execShellCmd`: cmd.exe mangles a command that starts with a quote.
  if execCmd(cmd) != 0:
    quit "hastur install: download failed: " & url

proc download(url, dest, sha256: string) =
  ## Fetch `url` to `dest` and check it against `sha256`; a file that does not
  ## match is deleted, never extracted.
  fetch url, dest
  let got = sha256File(dest)
  if cmpIgnoreCase(got, sha256) != 0:
    removeFile(dest)
    quit "hastur install: checksum mismatch for " & url &
         "\n  expected " & sha256 & "\n  got      " & got

proc tarExe*(): string =
  ## On Windows the system's own: the GNU tar of Git Bash, which may precede it
  ## in PATH, takes the `C:` of a path for a host name.
  when defined(windows):
    result = getEnv("SystemRoot", r"C:\Windows") / "System32" / "tar.exe"
  else:
    result = "tar"

proc extract7z(archive, outDir: string) =
  let z7 = findExe("7z")
  if z7.len == 0:
    quit "hastur install: `7z` not found in PATH" &
         (when defined(windows): " (install via winget: `winget install 7zip.7zip`)"
          else: " (install via your package manager: e.g. `apt install p7zip-full`)")
  let cmd = z7.quoteShell & " x -y " & archive.quoteShell &
            " -o" & outDir.quoteShell
  if execCmd(cmd) != 0:
    quit "hastur install: 7z extraction failed for " & archive

proc writeWindowsScript(path, body: string) =
  ## cmd.exe is fussy about line endings — `@echo off` followed by an
  ## LF-only `REM` line is enough to break parsing on some Windows
  ## builds (the second line gets eaten and `call activate.bat` then
  ## reports "command not found" when invoked from another shell).
  ## Force CRLF so it parses regardless of how the source was checked
  ## out. PowerShell is fine either way but we normalise both for
  ## consistency.
  writeFile(path, body.replace("\n", "\r\n"))

when defined(windows):
  proc joinRelative(dir: string; pathEntries: openArray[string]; scriptDir: string): string =
    ## The PATH prefix, with `scriptDir`, which the script expands to its own
    ## directory, for `dir`: cmd.exe and PowerShell 5 do not read the scripts as
    ## UTF-8, and `dir` can contain a user name like `Jürgen`.
    result = ""
    for e in pathEntries:
      if result.len > 0: result.add ";"
      result.add(if e.startsWith(dir & "\\"): scriptDir & e.substr(dir.len + 1) else: e)

  proc removeJunction(path: string) =
    ## `removeDir` would empty the release that the junction points to.
    if symlinkExists(path) and removeDirectoryW(newWideCString(path)) == 0:
      raiseOSError(osLastError(), path)

proc writeActivateScripts(dir: string; pathEntries: openArray[string]) =
  ## Write platform-appropriate activation scripts into `dir`.
  ## On Windows we write both (cmd / PowerShell users coexist); on
  ## POSIX just the shell script. The first arg-substitution is the
  ## already-joined PATH-prefix string.
  when defined(windows):
    writeWindowsScript(dir / "activate.bat",
      BatchActivate % joinRelative(dir, pathEntries, "%~dp0"))
    writeWindowsScript(dir / "activate.ps1",
      PowerShellActivate % joinRelative(dir, pathEntries, "$PSScriptRoot\\"))
  else:
    let joined = pathEntries.join(":")
    writeFile(dir / "activate.sh", ShellActivate % joined)
    # Make it convenient to `chmod +x` even though sourcing doesn't
    # require execute bit. Best-effort.
    try: inclFilePermissions(dir / "activate.sh", {fpUserExec, fpGroupExec, fpOthersExec})
    except: discard

proc compilersOnPathHint() =
  ## Only a checkout on Windows gets a toolchain of its own; otherwise nudge
  ## the user toward the system one. No hard failure — the activation script is
  ## still useful even before they install gcc/clang.
  let gcc = findExe("gcc")
  let clang = findExe("clang")
  echo ""
  echo "System compilers detected:"
  echo "  gcc:   ", (if gcc.len > 0: gcc else: "not found")
  echo "  clang: ", (if clang.len > 0: clang else: "not found")
  if gcc.len == 0 and clang.len == 0:
    echo "Install at least one to compile programs with the C backend. Examples:"
    when defined(macosx):
      echo "  xcode-select --install   # or: brew install gcc"
    elif defined(windows):
      echo "  winget install BrechtSanders.WinLibs.POSIX.UCRT"
    else:
      echo "  apt install gcc clang    # debian/ubuntu"
      echo "  dnf install gcc clang    # fedora"
      echo "  pacman -S gcc clang      # arch"

# --- installed releases ----------------------------------------------------

proc hostPlatform*(): string =
  ## As in the archive names; `tools/install.sh` and `tools/install.ps1` derive
  ## the same.
  (when defined(macosx): "macos" else: hostOS) & "_" & hostCPU

proc archiveName*(version, platform: string): string =
  "nimony-" & version & "-" & platform & ".tar.gz"

proc installerName*(platform: string): string =
  ## The `hastur` that the install scripts download.
  result = "hastur-" & platform
  when defined(windows): result.add ".exe"

proc releasesUrl(): string =
  ## `NIMONY_RELEASES` is for testing: any URL with the layout of GitHub's.
  getEnv("NIMONY_RELEASES", ReleasesUrl)

proc latestVersion(): string =
  ## GitHub redirects `releases/latest` to `releases/tag/v<version>`.
  let (url, code) = execCmdEx(curlExe().quoteShell & " -fsSL -o " &
    (when defined(windows): "NUL" else: "/dev/null") & " -w " &
    quoteShell("%{url_effective}") & " " & quoteShell(releasesUrl() & "/latest"))
  let p = url.rfind("/tag/v")
  if code != 0 or p < 0:
    quit "hastur install: cannot find the latest release at " & releasesUrl()
  result = url.substr(p + len("/tag/v")).strip()

proc isVersion(s: string): bool =
  ## Digits and dots only: the version becomes part of a path.
  result = s.count('.') == 2
  for part in s.split('.'):
    if part.len == 0 or not part.allCharsInSet(Digits): result = false

proc fetchRelease(root, version, platform: string) =
  ## Unpack the release as `<root>/<version>`. It gets that name last, so an
  ## interrupted install leaves nothing that looks like a release.
  let archive = archiveName(version, platform)
  let url = releasesUrl() & "/download/v" & version & "/" & archive
  let tmp = root / ".tmp-hastur"
  removeDir tmp # left behind by a failed download
  createDir tmp
  fetch url & ".sha256", tmp / "sha256", quiet = true
  download url, tmp / archive, readFile(tmp / "sha256").splitWhitespace()[0]
  let (output, code) = execCmdEx(tarExe().quoteShell & " -xzf " & archive, workingDir = tmp)
  if code != 0:
    quit "hastur install: cannot unpack " & archive & "\n" & output
  moveDir(tmp / version, root / version)
  removeDir tmp

proc makeDefault(root, version: string) =
  let link = root / "current"
  if not symlinkExists(link) and (dirExists(link) or fileExists(link)):
    quit "hastur install: " & link & " is not a symlink"
  let tmp = link & ".tmp"
  when defined(windows):
    removeJunction tmp
    # `quoteShell` leaves the `&` of a path without spaces to cmd.exe.
    let (output, code) = execCmdEx("cmd /c mklink /J \"" & tmp & "\" \"" &
                                   root / version & "\"")
    if code != 0:
      quit "hastur install: cannot create " & tmp & "\n" & output
    # Unlike a symlink on POSIX it cannot be replaced in one step.
    removeJunction link
    moveFile(tmp, link)
  else:
    # Renamed into place: at no point is there no `current`.
    removeFile tmp
    createSymlink(version, tmp)
    moveFile(tmp, link)

proc isInPath(dir: string): bool =
  for p in getEnv("PATH").split(PathSep):
    if cmpPaths(p.strip(leading = false, chars = {DirSep}), dir) == 0: return true
  result = false

proc switchTo(root, version, platform: string) =
  ## Leaves the rest to the `hastur install` of that release.
  if not fileExists(root / version / ReleaseMarker):
    if dirExists(root / version):
      quit "hastur install: " & root / version & " exists but is not a Nimony release"
    fetchRelease(root, version, platform)
  let hastur = root / version / "bin" / "hastur".addFileExt(ExeExt)
  quit execCmd(hastur.quoteShell & " install")

proc resolveVersion(s: string): string =
  result = if s == "latest": latestVersion() else: s
  if not isVersion(result):
    quit "hastur install: not a version: " & result

proc installReleaseCmd*(args: seq[string]) =
  if args.len > 1:
    quit "hastur install-release: too many arguments"
  let root = absolutePath(getEnv("NIMONY_ROOT", getHomeDir() / ".nimony"))
  switchTo(root, resolveVersion(if args.len == 1: args[0] else: "latest"), hostPlatform())

proc installRelease(releaseDir: string; args: seq[string]) =
  ## `releaseDir` is the release this hastur belongs to.
  let fields = readFile(releaseDir / ReleaseMarker).splitWhitespace()
  let (current, platform) = (fields[0], fields[1])
  let root = releaseDir.parentDir
  # Not `releaseDir`: on Windows that is `<root>/current` if hastur was started
  # through it.
  let dir = root / current
  let version = resolveVersion(if args.len == 0: current else: args[0])
  if version != current: switchTo(root, version, platform)

  writeActivateScripts(dir, [dir / "bin"])
  makeDefault(root, version)
  echo "Nimony ", version, " is now the default."
  let bin = root / "current" / "bin"
  if not isInPath(bin):
    echo ""
    when defined(windows):
      echo "To put it on your PATH, run this in PowerShell and open a new terminal:"
      echo "  [Environment]::SetEnvironmentVariable('Path', '", bin.replace("'", "''"),
        ";' + [Environment]::GetEnvironmentVariable('Path', 'User'), 'User')"
    else:
      echo "Add this line to your shell's startup file:"
      echo "  export PATH=", bin.quoteShell, ":\"$PATH\""
  echo ""
  echo "To use Nimony ", version, " in the current shell only:"
  when defined(windows):
    echo "  cmd:        \"", dir / "activate.bat", "\""
    echo "  PowerShell: . '", replace(dir / "activate.ps1", "'", "''"), "'"
  else:
    echo "  . ", quoteShell(dir / "activate.sh")
  if findExe("cc").len + findExe("gcc").len + findExe("clang").len == 0:
    compilersOnPathHint()

# --- main entry point ------------------------------------------------------

proc runInstall*(args: seq[string]) =
  if args.len > 1:
    quit "hastur install: too many arguments"
  let releaseDir = getAppDir().parentDir
  if fileExists(releaseDir / ReleaseMarker):
    installRelease(releaseDir, args)
    return
  if args.len > 0:
    quit "hastur install: `" & args[0] & "`: versions can only be installed by " &
      "an installed release (see tools/install.sh and tools/install.ps1); in a checkout use git"

  let projectRoot = getCurrentDir()
  var pathEntries: seq[string] = @[]
  pathEntries.add absolutePath("bin")        # Nimony's built tools

  when defined(windows):
    let cpu = (when hostCPU == "i386": "i386" else: "amd64")
    let mingwUrl = (if cpu == "i386": WinlibsUrl32 else: WinlibsUrl64)
    let mingwSha = (if cpu == "i386": WinlibsSha32 else: WinlibsSha64)
    let mingwDir = "external" / ("mingw-" & cpu)
    let dllsDir = "external" / ("dlls-" & cpu)

    createDir "external"

    if dirExists(mingwDir):
      echo mingwDir, " already exists; skipping MinGW+LLVM download."
    else:
      let archive = "external" / ("mingw-" & cpu & ".7z")
      echo "Downloading winlibs MinGW+LLVM (~500MB) -> ", archive
      download(mingwUrl, archive, mingwSha)
      echo "Extracting -> ", mingwDir
      extract7z(archive, "external")
      # winlibs unpacks to `mingw64/` or `mingw32/` at the top level.
      let extracted = "external" / (if cpu == "i386": "mingw32" else: "mingw64")
      moveDir(extracted, mingwDir)
      try: removeFile(archive) except: discard
      echo "MinGW+LLVM installed at ", mingwDir

    if dirExists(dllsDir):
      echo dllsDir, " already exists; skipping windeps download."
    else:
      let archive = "external" / "windeps.zip"
      echo "Downloading Nim Windows DLL deps -> ", archive
      download(WindepsUrl, archive, WindepsSha)
      echo "Extracting -> ", dllsDir
      extract7z(archive, dllsDir)
      try: removeFile(archive) except: discard
      echo "DLL deps installed at ", dllsDir

    pathEntries.add absolutePath(mingwDir / "bin")
    pathEntries.add absolutePath(dllsDir)

  else:
    compilersOnPathHint()

  writeActivateScripts(projectRoot, pathEntries)
  echo ""
  echo "Wrote activation script(s) at ", projectRoot
  when defined(windows):
    echo "Activate with one of:"
    echo "  cmd:        activate.bat"
    echo "  PowerShell: . .\\activate.ps1"
  else:
    echo "Activate with:"
    echo "  source activate.sh"
  echo ""
  echo "PATH entries that will be prepended:"
  for e in pathEntries: echo "  ", e
  echo ""
  echo "Once activated, `deactivate` restores the original PATH/prompt."
