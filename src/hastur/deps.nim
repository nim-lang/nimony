## Pinned upstream inputs of the build: Nim's own parser for nifler and Nim's
## cycle collectors for `system/orc`: reading each pin, fetching it, moving it.

import std / [syncio, os, osproc, strutils]
import context

# ---- pins ------------------------------------------------------------------
# A pin file holds a commit hash, then whitespace, then the commit's date. The
# date is for readability only — a diff moving the pin should say *when* it
# moved to without anyone running `git show` — so nothing checks it and only
# the first field is ever compared.

proc firstField(content: string): string =
  ## The commit hash out of a pin file: everything after the first whitespace is
  ## the human-readable date (and any other note someone leaves there), dropped
  ## here so it can never make a pin that matches HEAD look like one that does
  ## not. Also what turns `git ls-remote`'s "<sha>\trefs/heads/devel" into a sha.
  let s = content.strip
  let cut = s.find({' ', '\t', '\n', '\r'})
  result = if cut < 0: s else: s[0 ..< cut]

proc readPin(file: string): string =
  ## A pin is read at runtime, not compiled in: a `slurp`ed copy would let the
  ## file and the binary disagree, so `git checkout <pin>` and `hastur update
  ## parser` would go on enforcing and reporting whatever commit the binary was
  ## last built from — silently, and worst on a stale `bin/hastur`, which is the
  ## exact failure mode these pins exist to end. Missing or empty file means "no
  ## pin", each pin's own escape hatch.
  if fileExists(file): firstField(readFile(file)) else: ""

proc gitIn*(dir, args: string): (string, int) =
  execCmdEx("git -C " & dir.quoteShell & " " & args)

proc commitDate(dir, commit: string): string =
  ## Committer date of `commit`, `YYYY-MM-DD`, for the pin file's comment field.
  ## Best-effort: a date we cannot read is simply left out rather than fatal —
  ## nothing reads it back.
  let (dateOut, dateCode) = gitIn(dir, "show --no-patch --format=%cd --date=short " & commit)
  if dateCode == 0: dateOut.strip else: ""

# ---- Nim's own parser, checked out for nifler ------------------------------
# Nifler parses `.nim` source with the host compiler's parser: `src/nifler/nim.cfg`
# puts `$nim` on the search path and `bridge.nim` imports `compiler / syntaxes`.
# The toolchain can therefore only read the syntax that compiler knows — and one
# construct Nimony's own stdlib uses, concept refinement
#
#   IntegerArithmetic* = concept of Arithmetic          # lib/std/math.nim:14
#
# is in no release: Nim 2.2.10 answers `identifier expected, but got 'keyword of'`
# and every module that reaches `std/math` — which through the plugins is most of
# the tree — fails to parse, long before anything semantic.
#
# `src/nifler/config.nims` redirects the module with `patchFile` to
# `nimparser/parser.nim`. That file is not in this repo and must not be: a copy
# of somebody else's source checked in here is a fork, and a fork nobody
# remembers to re-sync. `hastur build nifler` checks it out instead, at the
# commit `upstream.commit` pins — so what nifler parses with is a recorded,
# reviewable input, and `hastur update parser` is the one sanctioned way to
# move it.

const
  NimParserDir* = "src" / "nifler" / "nimparser"
  NimParserFile* = NimParserDir / "parser.nim"
    ## Where `config.nims`' `patchFile` looks. Git-ignored: it is Nim's file,
    ## not ours.
  NimParserStampFile* = NimParserDir / "parser.fetched"
    ## Which commit `parser.nim` was checked out at. Without it the only way to
    ## answer "is this file the pin?" is to fetch and diff, i.e. every build
    ## would go to the network. Git-ignored alongside the file it describes.
  NimParserCommitFile* = NimParserDir / "upstream.commit"
    ## The pin: hash, whitespace, date (see "pins" above).
    ## Tracked — this is the reviewable half.
  NimRepoUrl* = "https://github.com/nim-lang/Nim"
  NimDevelBranch* = "devel"
  NimParserInRepo = "compiler/parser.nim"
    ## Its path inside the Nim tree — used both as a `git show` object path and
    ## as the tail of the raw-content URL, so it stays spelled with a forward
    ## slash on every host.

proc hostNimTree(): string =
  ## The host compiler's own source checkout, when it has one: `nim` in PATH is
  ## `<tree>/bin/nim`, and a `<tree>/.git` means the blob may already be on this
  ## disk. Worth the lookup — a Nim developer's install is a checkout, so the
  ## common case needs no network at all — and cheap to be wrong about, since
  ## the download below is the fallback either way.
  let exe = findExe("nim")
  if exe.len == 0: return ""
  var resolved = exe
  # choosenim (and a hand-made `~/bin/nim`) put a symlink in PATH; the tree we
  # are after is above the real file, not above the link.
  try: resolved = expandFilename(exe)
  except OSError, IOError: discard
  let tree = resolved.parentDir.parentDir
  # `.git` is a file, not a directory, in a worktree or a submodule.
  result = if dirExists(tree / ".git") or fileExists(tree / ".git"): tree else: ""

proc nimFileFromCheckout(tree, pin, inRepo, dest: string): bool =
  ## `git show <pin>:<inRepo>` out of a Nim checkout that already has the
  ## commit. Deliberately never fetches into it: that tree is someone's working
  ## repo — we read one object out of it and touch nothing else. A commit it
  ## does not have is not an error here, just a "no".
  if gitIn(tree, "cat-file -e " & pin & ":" & inRepo)[1] != 0: return false
  let (blob, code) = gitIn(tree, "show " & pin & ":" & inRepo)
  if code != 0 or blob.len == 0: return false
  writeFile(dest, blob)
  result = true

proc downloadNimFile(pin, inRepo, dest: string): bool =
  ## One file over HTTPS, by exact commit — the whole Nim repo is a ~400 MB
  ## clone to reach 90 KB, and `git archive --remote` is not something github.com
  ## serves. Written through a temporary so a failed transfer cannot leave a
  ## truncated file behind for the next build to compile. `--retry` tries
  ## again after 1, 2, 4, ... seconds when the server says "503 Service Unavailable"
  ## or the like; a file it does not have fails at once.
  let curl = findExe("curl")
  if curl.len == 0: return false
  let url = "https://raw.githubusercontent.com/nim-lang/Nim/" & pin & "/" & inRepo
  let tmp = dest & ".tmp"
  let code = execCmd(curl.quoteShell & " -sSL --fail --retry 5 -o " & tmp.quoteShell & " " & url.quoteShell)
  if code != 0 or not fileExists(tmp) or getFileSize(tmp) == 0:
    removeFile tmp
    return false
  moveFile(tmp, dest)
  result = true

proc fetchNimFiles(what, pin: string; files: openArray[(string, string)]): bool =
  ## Every `(inRepo, dest)` of `files` at Nim commit `pin`: from a Nim checkout
  ## on this machine when it has the commit, else over HTTPS. All or nothing as
  ## far as the caller's stamp is concerned: false if any file is missing.
  let tree = hostNimTree()
  var fromTree = tree.len > 0
  for (inRepo, _) in files:
    if fromTree and gitIn(tree, "cat-file -e " & pin & ":" & inRepo)[1] != 0:
      fromTree = false
  if fromTree:
    result = true
    for (inRepo, dest) in files:
      if not nimFileFromCheckout(tree, pin, inRepo, dest): result = false
    if result:
      echo "[deps] ", what, ": ", pin[0 ..< min(pin.len, 12)], " from ", tree
      return
  echo "[deps] ", what, ": fetching ", pin[0 ..< min(pin.len, 12)], " from ", NimRepoUrl
  result = true
  for (inRepo, dest) in files:
    # the first failure ends it: without a network every file would wait for its retries
    if not downloadNimFile(pin, inRepo, dest): return false

var nimParserChecked = false

proc syncNimParser*() =
  ## Put `nimparser/parser.nim` on the pinned commit before nifler is built from
  ## it. Called by `buildNifler`: asking for the tool by name is enough.
  if nimParserChecked: return
  nimParserChecked = true
  let pin = readPin(NimParserCommitFile)
  if pin.len == 0:
    # No pin is the escape hatch, and it is a real one: `config.nims` applies
    # the patch only if the file is there, so an unpinned tree with no
    # `parser.nim` builds nifler against the host compiler's own parser — which
    # is exactly right on a `devel` install, and the only way out if a pinned
    # parser ever stops compiling against a newer `$nim/compiler`.
    return
  if fileExists(NimParserFile) and readPin(NimParserStampFile) == pin: return

  createDir NimParserDir
  if fetchNimFiles("nifler parser", pin, [(NimParserInRepo, NimParserFile)]):
    writeFile(NimParserStampFile, pin & "\n")
    return

  # Everything below is a warning and not a `quit`: a build that cannot reach
  # the network is still a build, and the host's parser may well be new enough.
  echo "[deps] WARNING: cannot check out ", NimParserInRepo, " @ ", pin,
       " (no Nim checkout holding it, and `curl` failed or is missing)"
  if fileExists(NimParserFile):
    let had = readPin(NimParserStampFile)
    echo "[deps] WARNING: keeping the copy in ", NimParserDir, " — it is ",
         (if had.len > 0: had else: "of unrecorded origin"), ", not the pin"
  else:
    echo "[deps] WARNING: nifler will parse with the HOST compiler's parser; a ",
         "release Nim cannot read `concept of` (lib/std/math.nim) and most of ",
         "the suite will fail to parse"

proc updateParserCmd*() =
  ## `hastur update parser`: re-pin `src/nifler/nimparser/upstream.commit` to the
  ## tip of nim-lang/Nim `devel`, then check that commit out right away — so the
  ## pin is proven fetchable before anyone commits it.
  ##
  ## The parser is compiled against whatever `$nim/compiler` the host ships, so
  ## a newer one can stop building on an older install — moving the pin is a
  ## deliberate decision.
  let (lsOut, lsCode) = execCmdEx("git ls-remote " & NimRepoUrl.quoteShell & " " & NimDevelBranch)
  let tip = firstField(lsOut)
  if lsCode != 0 or tip.len != 40 or not tip.allCharsInSet(HexDigits):
    quit "hastur update parser: cannot resolve " & NimRepoUrl & " " & NimDevelBranch & ":\n" & lsOut
  let pin = readPin(NimParserCommitFile)

  # The date is for readability only, so a machine
  # with no Nim checkout simply writes the hash alone.
  let tree = hostNimTree()
  var date = ""
  if tree.len > 0 and gitIn(tree, "cat-file -e " & tip & "^{commit}")[1] == 0:
    date = commitDate(tree, tip)
  writeFile(NimParserCommitFile,
            (if date.len > 0: tip & " " & date else: tip) & "\n")
  echo "[deps] ", NimParserCommitFile, ": ",
       (if pin.len > 0: pin else: "(unpinned)"), " -> ", tip,
       (if date.len > 0: " (" & date & ")" else: "")
  syncNimParser()

const BootNativeTools* = ["arkham", "nifasm"]
  ## Carried too for a native boot: `nimony n` reaches them through `findTool`,
  ## i.e. relative to the running nimony, so without them in `binN/` stage N
  ## would silently drive `bin/`'s copies.

const HostHasNativeTarget* =
  (defined(linux) and (defined(amd64) or defined(arm64))) or
  (defined(windows) and defined(amd64)) or
  (defined(macosx) and defined(arm64))
  ## Can `nimony n` produce executables for the machine hastur runs on?

proc missingNativeTools*(): seq[string] =
  ## Which of `BootNativeTools` are not in `bin/`: `build all` skips them on a
  ## 32-bit host.
  result = @[]
  for tool in BootNativeTools:
    if not fileExists(binDir() / tool.addFileExt(ExeExt)): result.add tool

# ---- Nim's cycle collectors, included by `system/orc` and `system/yrc` ------
# `--mm:orc` and `--mm:yrc` run Nim's own `lib/system/orc.nim` and `yrc.nim`
# (they say `when defined(nimony)` where the compilers differ), so a fix to
# either collector lands once, in Nim. They are copied into
# `lib/std/system/upstream/` (git-ignored) at the commit
# `lib/std/system/upstream.commit` pins, the same arrangement as the parser
# above. Moving the pin is a plain edit: point it at a pushed Nim commit.

const
  NimRuntimeDir* = "lib" / "std" / "system" / "upstream"
  NimRuntimeCommitFile* = "lib" / "std" / "system" / "upstream.commit"
    ## Tracked. Next to the directory rather than in it: the directory is
    ## git-ignored as a whole.
  NimRuntimeStampFile = NimRuntimeDir / "upstream.fetched"
  NimRuntimeFiles = ["orc.nim", "yrc.nim", "cellseqs_v2.nim"]
    ## In `lib/system/` of the Nim tree, under the same names here.

var nimRuntimeChecked = false

proc syncNimRuntime*() =
  ## Put `lib/std/system/upstream/` on the pinned commit. Called wherever
  ## nimony is built: the copies are part of the stdlib that build serves, and
  ## without them `--mm:orc`/`--mm:yrc` programs do not compile.
  if nimRuntimeChecked: return
  nimRuntimeChecked = true
  let pin = readPin(NimRuntimeCommitFile)
  if pin.len == 0: return # no pin: keep whatever is in the directory
  var present = readPin(NimRuntimeStampFile) == pin
  for f in NimRuntimeFiles:
    if not fileExists(NimRuntimeDir / f): present = false
  if present: return

  createDir NimRuntimeDir
  var files: seq[(string, string)] = @[]
  for f in NimRuntimeFiles:
    files.add ("lib/system/" & f, NimRuntimeDir / f)
  if fetchNimFiles("orc/yrc runtime", pin, files):
    writeFile(NimRuntimeStampFile, pin & "\n")
  else:
    # a warning, like the parser's: only `--mm:orc`/`--mm:yrc` need the files
    echo "[deps] WARNING: cannot check out Nim's lib/system/{orc,yrc,cellseqs_v2}.nim @ ",
         pin, " (no Nim checkout holding it, and `curl` failed or is missing); ",
         "--mm:orc and --mm:yrc will not compile"
