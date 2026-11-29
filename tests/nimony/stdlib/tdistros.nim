import std/[assertions, distros, strutils, syncio]

proc main() {.raises.} =
  assert detectOs(Linux) == defined(linux)
  assert detectOs(Windows) == defined(windows)
  assert ArchLinux in LacksDevPackages
  assert Gentoo in LacksDevPackages
  assert Ubuntu notin LacksDevPackages

  foreignDeps.setLen(0)
  foreignCmd("echo distros")
  foreignCmd("echo distros", requiresSudo = true)
  assert foreignDeps.len == 2
  assert foreignDeps[0] == "echo distros"
  assert foreignDeps[1].contains("echo distros")
  assert foreignDeps[1].len > "echo distros".len

  let (installCmd, needsRoot) = foreignDepInstallCmd("nimony-test")
  assert installCmd.contains("nimony-test")
  discard needsRoot

  foreignDeps.setLen(0)
  foreignDep("nimony-test")
  assert foreignDeps.len == 1
  assert foreignDeps[0].contains("nimony-test")

  foreignDeps.setLen(0)
  foreignCmd("known-command")
  echoForeignDeps()
  echo "distros: OK"

try:
  main()
except:
  quit "tdistros: unexpected exception"
