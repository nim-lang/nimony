#!/bin/sh
#
# Installs a Nimony release:
#   curl -fsSL https://raw.githubusercontent.com/nim-lang/nimony/master/tools/install.sh | sh
#   curl -fsSL https://raw.githubusercontent.com/nim-lang/nimony/master/tools/install.sh | sh -s -- 6.0.2
#
# It runs the latest release's `hastur install <version>`, which does everything
# else, see src/hastur/install.nim. The counterpart for Windows is `install.ps1`.

set -eu

die() { printf 'Error: %s\n' "$*" >&2; exit 1; }

main() {
  os=$(uname -s)
  cpu=$(uname -m)
  # A shell running under Rosetta claims to be x86_64.
  if [ "$os" = Darwin ] && [ "$(sysctl -n hw.optional.arm64 2>/dev/null || :)" = 1 ]; then
    cpu=arm64
  fi
  case $os-$cpu in # as `hostPlatform` in src/hastur/install.nim
    Linux-x86_64) platform=linux_amd64 ;;
    Linux-aarch64|Linux-arm64) platform=linux_arm64 ;;
    Darwin-arm64) platform=macos_arm64 ;;
    *) die "there is no Nimony release for $os on $cpu; build it from source: https://github.com/nim-lang/nimony#installation" ;;
  esac
  command -v curl >/dev/null 2>&1 || die "curl is required"

  url=${NIMONY_RELEASES:-https://github.com/nim-lang/nimony/releases}/latest/download/hastur-$platform
  tmp=$(mktemp -d)
  trap 'rm -rf "$tmp"' EXIT
  trap 'exit 1' HUP INT TERM
  # `file` is for testing; curl never follows a redirect to it.
  curl --proto '=https,file' -fsSL -o "$tmp/hastur" "$url" || die "cannot download $url"
  chmod +x "$tmp/hastur"
  [ $# -gt 0 ] || set -- latest
  "$tmp/hastur" install "$@"
}

# On the last line, so that a truncated download does nothing.
main "$@"
