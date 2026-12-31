#!/bin/sh
#
# Installs a Nimony release:
#   curl -fsSL https://raw.githubusercontent.com/nim-lang/nimony/master/tools/install.sh | sh
#   curl -fsSL https://raw.githubusercontent.com/nim-lang/nimony/master/tools/install.sh | sh -s -- 6.0.2
#
# It unpacks the release to `~/.nimony/<version>` (or `$NIMONY_ROOT/<version>`)
# and runs its `hastur install`, which does everything else. Nothing outside of
# that directory is written.

set -eu

say() { printf '%s\n' "$*" >&2; }
die() { say "Error: $*"; exit 1; }
has() { command -v "$1" >/dev/null 2>&1; }

# `file` is for testing; curl never follows a redirect to it.
fetch() { curl --proto '=https,file' -fsSL "$@"; }

sha256() {
  if has sha256sum; then sha256sum "$1"
  elif has shasum; then shasum -a 256 "$1"
  else die "sha256sum or shasum is required"
  fi | cut -d' ' -f1
}

hostPlatform() { # as `hostPlatform` in src/hastur/install.nim
  os=$(uname -s)
  cpu=$(uname -m)
  # A shell running under Rosetta claims to be x86_64.
  if [ "$os" = Darwin ] && [ "$(sysctl -n hw.optional.arm64 2>/dev/null || :)" = 1 ]; then
    cpu=arm64
  fi
  case $os-$cpu in
    Linux-x86_64) echo linux_amd64 ;;
    Linux-aarch64|Linux-arm64) echo linux_arm64 ;;
    Darwin-arm64) echo macos_arm64 ;;
    *) die "there is no Nimony release for $os on $cpu; build it from source: https://github.com/nim-lang/nimony#installation" ;;
  esac
}

main() {
  releases=${NIMONY_RELEASES:-https://github.com/nim-lang/nimony/releases}
  root=${NIMONY_ROOT:-${HOME:?}/.nimony}
  tmp=
  [ $# -le 1 ] || die "usage: install.sh [version]"
  has curl || die "curl is required"
  has tar || die "tar is required"
  platform=$(hostPlatform)

  version=${1:-latest}
  if [ "$version" = latest ]; then
    # GitHub redirects this to `releases/tag/v<version>`.
    url=$(fetch -o /dev/null -w '%{url_effective}' "$releases/latest") || die "cannot reach $releases"
    case $url in
      */tag/v*) version=${url##*/tag/v} ;;
      *) die "there is no release at $releases" ;;
    esac
  fi
  case $version in
    *[!0-9.]*|.*|*.|*..*) die "not a version: $version" ;;
    *.*.*) ;;
    *) die "not a version: $version" ;;
  esac

  if [ ! -f "$root/$version/release.txt" ]; then
    [ ! -e "$root/$version" ] || die "$root/$version exists but is not a Nimony release"
    archive=nimony-$version-$platform.tar.gz
    url=$releases/download/v$version/$archive
    trap 'if [ -n "$tmp" ]; then rm -rf "$tmp"; fi' EXIT
    trap 'exit 1' HUP INT TERM
    mkdir -p "$root"
    tmp=$(mktemp -d "$root/.tmp-XXXXXX") # in `root` so that `mv` is a rename
    say "Downloading $url"
    fetch -o "$tmp/sha256" "$url.sha256" || die "cannot download $url.sha256"
    fetch -o "$tmp/$archive" "$url" || die "cannot download $url"
    [ "$(sha256 "$tmp/$archive")" = "$(cut -d' ' -f1 "$tmp/sha256")" ] || die "checksum mismatch for $url"
    tar -xzf "$tmp/$archive" -C "$tmp" || die "cannot unpack $archive"
    mv "$tmp/$version" "$root/$version"
  fi
  "$root/$version/bin/hastur" install
}

# On the last line, so that a truncated download does nothing.
main "$@"
