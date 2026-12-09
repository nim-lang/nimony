#
#
#           Leng Compiler
#        (c) Copyright 2024 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

## Leng driver program.

import std / [parseopt, strutils, os, osproc, tables, assertions, syncio,
  dirs, paths]
import codegen, llvmcodegen          # nifcore backends (local to shoggoth/)
import noptions
import ".." / lib / symparser
import ".." / lib / vfs
import ".." / lib / nifbuilder
import ".." / lib / nimversion

include ".." / lib / compat2

template makeDir(p: string) =
  when defined(nimony):
    onRaiseQuit createDir(path(p))
  else:
    onRaiseQuit createDir(Path(p))

const
  Usage = "Leng Compiler. Version " & Version & """

  (c) 2024 Andreas Rumpf
Usage:
  lengc [options] [command] [arguments]
Command:
  c|cpp|llvm file.nif [file2.nif]    convert NIF files to C|C++|LLVM IR

Options:
  -r, --run                 run the makefile and the compiled program
  --compileOnly             compile only, do not run the makefile and the compiled program
  --isMain                  mark the file as the main program
  --cc:SYMBOL               specify the C compiler
  --opt:none|speed|size     optimize not at all or for speed|size
  --lineDir:on|off          generation of #line directive on|off
  --bits:N                  `(i -1)` has N bits; possible values: 64, 32, 16
  --nimcache:PATH           set the path used for generated files
  --app:console|gui|lib|staticlib
                            set the application type (default: console)
  --version                 show the version
  --help                    show this help
"""

proc writeHelp() = quit(Usage, QuitSuccess)
proc writeVersion() = quit(Version & "\n", QuitSuccess)

proc writeRunRecord(s: State; inp, outp: string) =
  ## `<modname>.lengc.nif`, the node's main output, written on every run: the
  ## generated file `outp` is written only when its code changed, so that an
  ## unchanged translation unit is not compiled again (doc/internals/ic.md).
  var b = nifbuilder.open(s.config.nifcacheDir / splitModulePath(inp).name & ".lengc.nif")
  b.withTree "lengc":
    b.addStrLit outp
  b.close()

proc generateBackend(s: var State; action: Action; files: seq[string]; flags: set[GenFlag]) =
  assert action in {atC, atCpp}
  if files.len == 0:
    quit "command takes a filename"
  s.config.backend = if action == atC: backendC else: backendCpp
  let destExt = if action == atC: ".c" else: ".cpp"
  for i in 0..<files.len-1:
    let inp = files[i]
    let outp = s.config.nifcacheDir / splitModulePath(inp).name & destExt
    generateCode s, inp, outp, {}
    writeRunRecord s, inp, outp
  let inp = files[^1]
  let outp = s.config.nifcacheDir / splitModulePath(inp).name & destExt
  generateCode s, inp, outp, flags
  writeRunRecord s, inp, outp

proc generateLLVMBackend(s: var State; files: seq[string]; flags: set[LLVMGenFlag]) =
  if files.len == 0:
    quit "command takes a filename"
  for i in 0..<files.len-1:
    let inp = files[i]
    let outp = s.config.nifcacheDir / splitModulePath(inp).name & ".ll"
    generateLLVMCode s, inp, outp, {}
    writeRunRecord s, inp, outp
  let inp = files[^1]
  let outp = s.config.nifcacheDir / splitModulePath(inp).name & ".ll"
  generateLLVMCode s, inp, outp, flags
  writeRunRecord s, inp, outp

proc handleCmdLine() =
  var toRun = false
  var compileOnly = false
  var isMain = false
  var currentAction = atNone

  var actionTable = initActionTable()

  var s = State(config: ConfigRef(), bits: sizeof(int)*8)
  when defined(macosx): # TODO: switches to default config for platforms
    s.config.cCompiler = ccCLang
  else:
    s.config.cCompiler = ccGcc
  s.config.nifcacheDir = "nimcache"
  s.config.appType = appConsole # console is the default

  for kind, key, val in getopt():
    case kind
    of cmdArgument:
      case key.normalize:
      of "c":
        currentAction = atC
        if not hasKey(actionTable, atC):
          actionTable[atC] = @[]
      of "cpp":
        currentAction = atCpp
        if not hasKey(actionTable, atCpp):
          actionTable[atCpp] = @[]
      of "n":
        currentAction = atNative
        if not hasKey(actionTable, atNative):
          actionTable[atNative] = @[]
      of "llvm":
        currentAction = atLLVM
        if not hasKey(actionTable, atLLVM):
          actionTable[atLLVM] = @[]
      else:
        case currentAction
        of atC:
          getOrQuit(actionTable, atC).add key
        of atCpp:
          getOrQuit(actionTable, atCpp).add key
        of atNative:
          getOrQuit(actionTable, atNative).add key
        of atLLVM:
          getOrQuit(actionTable, atLLVM).add key
        of atNone:
          quit "invalid command: " & key
    of cmdLongOption, cmdShortOption:
      case normalize(key)
      of "bits":
        case val
        of "64": s.bits = 64
        of "32": s.bits = 32
        of "16": s.bits = 16
        else: quit "invalid value for --bits"
      of "os", "cpu", "plat":
        # platform facts for `(defined "a" ...)`: `--os:x`/`--cpu:x` imply `x`
        s.facts.add val
      of "help", "h": writeHelp()
      of "version", "v": writeVersion()
      of "run", "r": toRun = true
      of "compileonly": compileOnly = true
      of "ismain": isMain = true
      of "cc":
        case val.normalize
        of "gcc":
          s.config.cCompiler = ccGcc
        of "clang":
          s.config.cCompiler = ccCLang
        else:
          quit "unknown C compiler: '" & val & "'. Available options are: gcc, clang"
      of "opt":
        case val.normalize
        of "speed":
          s.config.optimizeLevel = Speed
        of "size":
          s.config.optimizeLevel = Size
        of "none":
          s.config.optimizeLevel = None
        else:
          quit "'none', 'speed' or 'size' expected, but '" & val & "' found"
      of "linedir":
        case val.normalize
        of "", "on":
          s.config.options.incl optLineDir
        of "off":
          s.config.options.excl optLineDir
        else:
          quit "'on', 'off' expected, but '" & val & "' found"
      of "nimcache":
        s.config.nifcacheDir = val
      of "out", "o":
        s.config.outputFile = val
      of "app":
        case normalize(val)
        of "console":
          s.config.appType = appConsole
        of "gui":
          s.config.appType = appGui
        of "lib":
          s.config.appType = appLib
        of "staticlib":
          s.config.appType = appStaticLib
        else:
          quit "invalid value for --app; expected console, gui, lib, or staticlib"
      else: writeHelp()
    of cmdEnd: assert false, "cannot happen"

  makeDir(s.config.nifcacheDir)
  if actionTable.len != 0:
    for action in actionTable.keys:
      case action
      of atC, atCpp:
        let isLast = (if compileOnly: isMain else: currentAction == action)
        let flags = if isLast: {codegen.gfMainModule} else: {}
        generateBackend(s, action, getOrQuit(actionTable, action), flags)
      of atNative:
        let args = getOrQuit(actionTable, action)
        if args.len == 0:
          quit "command takes a filename"
        else:
          when defined(enableAsm):
            for inp in items args:
              let outp = changeFileExt(inp, ".S")
              generateAsm inp, s.config.nifcacheDir / outp
          else:
            quit "wasn't built with native target support"
      of atLLVM:
        let isLast = (if compileOnly: isMain else: currentAction == action)
        let llvmFlags = if isLast: {llvmcodegen.gfMainModule} else: {}
        generateLLVMBackend(s, getOrQuit(actionTable, action), llvmFlags)
      of atNone:
        quit "targets are not specified"

    let appName = getOrQuit(actionTable, currentAction)[^1].splitModulePath.name
    if s.config.outputFile == "":
      s.config.outputFile = appName

  else:
    writeHelp()

when isMainModule:
  handleCmdLine()
  dumpVfsProfile("lengc")
