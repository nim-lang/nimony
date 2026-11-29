#
#
#            Nim's Runtime Library
#        (c) Copyright 2016 Andreas Rumpf
#
#    See the file "copying.txt", included in this
#    distribution, for details about the copyright.
#

## This module implements the basics for operating system distribution ("distro")
## detection and the OS's native package manager. Its primary purpose is to
## produce output for Nimble packages, like:
##
##     To complete the installation, run:
##
##     sudo apt-get install libblas-dev
##     sudo apt-get install libvoodoo
##
## The above output could be the result of a code snippet like:
##
##   ```nim
##   if detectOs(Ubuntu):
##     foreignDep "lbiblas-dev"
##     foreignDep "libvoodoo"
##   ```
##
## See `packaging <packaging.html>`_ for hints on distributing Nim using
## OS packages.
##
## This is the Nimony port. Nimony has no NimScript or Nimble host mode, so
## `foreignDeps` is always a runtime seq; the `nimscript` and `nimble`
## branches from the upstream module are omitted.

from std/strutils import contains, toLowerAscii, startsWith
from std/osproc import execProcess
from std/envvars import existsEnv
import std/syncio

# The command caches and `foreignDeps` are process-global state. Upstream does
# not synchronize them either; Nimony's checker wants the intent spelled out.
{.feature: "assumeSync".}

type
  Distribution* = enum ## the list of known distributions
    Windows                     ## some version of Windows
    Posix                       ## some POSIX system
    MacOSX                      ## some version of OSX
    Linux                       ## some version of Linux
    Ubuntu
    Debian
    Gentoo
    Fedora
    RedHat

    OpenSUSE
    Manjaro
    Elementary
    Zorin
    CentOS
    Deepin
    ArchLinux
    Artix
    Antergos
    PCLinuxOS
    Mageia
    LXLE
    Solus
    Lite
    Slackware
    Androidx86
    Puppy
    Peppermint
    Tails
    AntiX
    Kali
    SparkyLinux
    Apricity
    BlackLab
    Bodhi
    TrueOS
    ArchBang
    KaOS
    WattOS
    Korora
    Simplicity
    RemixOS
    OpenMandriva
    Netrunner
    Alpine
    BlackArch
    Ultimate
    Gecko
    Parrot
    KNOPPIX
    GhostBSD
    Sabayon
    Salix
    Q4OS
    ClearOS
    Container
    ROSA
    Zenwalk
    Parabola
    ChaletOS
    BackBox
    MXLinux
    Vector
    Maui
    Qubes
    RancherOS
    Oracle
    TinyCore
    Robolinux
    Trisquel
    Voyager
    Clonezilla
    SteamOS
    Absolute
    NixOS                       ## NixOS or a Nix build environment
    AUSTRUMI
    Arya
    Porteus
    AVLinux
    Elive
    Bluestar
    SliTaz
    Solaris
    Chakra
    Wifislax
    Scientific
    ExTiX
    Rockstor
    GoboLinux
    Void

    BSD
    FreeBSD
    NetBSD
    OpenBSD
    DragonFlyBSD

    Haiku
    Illumos                     ## some version of illumos

    OpenIndiana
    OmniOS
    SmartOS
    Tribblix

const
  LacksDevPackages* = {Gentoo, Slackware, ArchLinux, Artix, Antergos,
      BlackArch, ArchBang}

# we cache the result of the 'cmdRelease'
# execution for faster platform detections.
var unameRes, osReleaseIDRes, releaseRes, hostnamectlRes, unameVRes: string

proc cmdRelease(cmd: string; cache: var string): string {.raises.} =
  if cache.len == 0:
    cache = execProcess(cmd)
  result = cache

proc uname(): string {.inline, raises.} =
  cmdRelease("uname -a", unameRes)

proc osReleaseID(): string {.inline, raises.} =
  cmdRelease("cat /etc/os-release | grep ^ID=", osReleaseIDRes)

proc release(): string {.inline, raises.} =
  cmdRelease("lsb_release -d", releaseRes)

proc hostnamectl(): string {.inline, raises.} =
  cmdRelease("hostnamectl", hostnamectlRes)

proc unameV(): string {.inline, raises.} =
  toLowerAscii(cmdRelease("uname -v", unameVRes))

proc detectOsWithAllCmd(d: Distribution): bool {.raises.} =
  let dd = toLowerAscii($d)
  result = dd in toLowerAscii(osReleaseID()) or dd in toLowerAscii(release()) or
            dd in toLowerAscii(uname()) or ("operating system: " & dd) in
                toLowerAscii(hostnamectl())

proc detectOsImpl(d: Distribution): bool {.raises.} =
  case d
  of Windows: result = defined(windows)
  of Posix: result = defined(posix)
  of MacOSX: result = defined(macosx)
  of Linux: result = defined(linux)
  of BSD: result = defined(bsd)
  of FreeBSD: result = defined(freebsd)
  of NetBSD: result = defined(netbsd)
  of OpenBSD: result = defined(openbsd)
  of DragonFlyBSD: result = defined(dragonfly)
  of Solaris: result = defined(solaris)
  of Illumos: result = defined(illumos)
  of Haiku: result = defined(haiku)
  else:
    when defined(bsd):
      case d
      of GhostBSD:
        result = "GhostBSD" in uname()
      else:
        result = false
    elif defined(illumos):
      case d
      of OpenIndiana:
        result = unameV().startsWith("oi_")
      of OmniOS:
        result = unameV().startsWith("omnios-")
      of SmartOS:
        result = unameV().startsWith("joyent_")
      of Tribblix:
        result = unameV().startsWith("tribblix-")
      else:
        result = false
    elif defined(linux):
      case d
      of Gentoo:
        result = ("-" & $d & " ") in uname()
      of Elementary, Ubuntu, Debian,
        Fedora, OpenMandriva, CentOS,
        Alpine, Mageia, Zorin,
        Void:
        result = toLowerAscii($d) in osReleaseID()
      of RedHat:
        result = "rhel" in osReleaseID()
      of ArchLinux:
        result = "arch" in osReleaseID()
      of Artix:
        result = "artix" in osReleaseID()
      of NixOS:
        # Check if this is a Nix build or NixOS environment
        result = existsEnv("NIX_BUILD_TOP") or
          existsEnv("__NIXOS_SET_ENVIRONMENT_DONE")
      of OpenSUSE:
        result = "suse" in toLowerAscii(uname()) or
          "suse" in toLowerAscii(release())
      of GoboLinux:
        result = "-Gobo " in uname()
      else:
        result = detectOsWithAllCmd(d)
    else:
      result = false

proc detectOs*(d: Distribution): bool {.inline, raises.} =
  ## Distro/OS detection.
  detectOsImpl(d)

var foreignDeps*: seq[string] = @[]  ## Registered foreign deps.

when defined(sunos):
  const rootCmdPrefix = "pfexec "
elif defined(openbsd):
  const rootCmdPrefix = "doas "
else:
  const rootCmdPrefix = "sudo "

proc foreignCmd*(cmd: string; requiresSudo = false) =
  ## Registers a foreign command to the internal list of commands
  ## that can be queried later.
  let c = (if requiresSudo: rootCmdPrefix else: "") & cmd
  foreignDeps.add(c)

proc foreignDepInstallCmd*(foreignPackageName: string): (string, bool) {.raises.} =
  ## Returns the distro's native command to install `foreignPackageName`
  ## and whether it requires root/admin rights.
  let p = foreignPackageName
  when defined(windows):
    result = ("choco install " & p, false)
  elif defined(illumos):
    if detectOs(Tribblix):
      result = ("zap install TRIB" & p, true)
    elif detectOs(SmartOS):
      result = ("pkgin install " & p, true)
    else:
      result = ("pkg install " & p, true)
  elif defined(solaris) or defined(freebsd) or defined(dragonfly):
    result = ("pkg install " & p, true)
  elif defined(openbsd) or defined(netbsd):
    result = ("pkg_add " & p, true)
  elif defined(linux):
    if detectOs(Ubuntu) or detectOs(Elementary) or
        detectOs(Debian) or detectOs(KNOPPIX) or
        detectOs(SteamOS):
      result = ("apt-get install " & p, true)
    elif detectOs(Gentoo):
      result = ("emerge install " & p, true)
    elif detectOs(Fedora):
      result = ("yum install " & p, true)
    elif detectOs(RedHat):
      result = ("rpm install " & p, true)
    elif detectOs(OpenSUSE):
      result = ("yast -i " & p, true)
    elif detectOs(Slackware):
      result = ("installpkg " & p, true)
    elif detectOs(OpenMandriva):
      result = ("urpmi " & p, true)
    elif detectOs(Zenwalk):
      result = ("netpkg install " & p, true)
    elif detectOs(NixOS):
      result = ("nix-env -i " & p, false)
    elif detectOs(PCLinuxOS):
      result = ("rpm -ivh " & p, true)
    elif detectOs(ArchLinux) or detectOs(Manjaro) or
        detectOs(Artix):
      result = ("pacman -S " & p, true)
    elif detectOs(Void):
      result = ("xbps-install " & p, true)
    else:
      result = ("<your package manager here> install " & p, true)
  elif defined(haiku):
    result = ("pkgman install " & p, true)
  else:
    result = ("brew install " & p, false)

proc foreignDep*(foreignPackageName: string) {.raises.} =
  ## Registers `foreignPackageName` to the internal list of foreign deps.
  ## It is your job to ensure that the package name is correct.
  let (installCmd, sudo) = foreignDepInstallCmd(foreignPackageName)
  foreignCmd(installCmd, sudo)

proc echoForeignDeps*() =
  ## Writes the list of registered foreign deps to stdout.
  for d in foreignDeps:
    echo d
