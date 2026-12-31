# Installs a Nimony release:
#   irm https://raw.githubusercontent.com/nim-lang/nimony/master/tools/install.ps1 | iex
#   & ([scriptblock]::Create((irm https://raw.githubusercontent.com/nim-lang/nimony/master/tools/install.ps1))) 6.0.2
#
# It unpacks the release to `~\.nimony\<version>` (or `$env:NIMONY_ROOT\<version>`)
# and runs its `hastur install`, which does everything else. Nothing outside of
# that directory is written. The counterpart for POSIX systems is `install.sh`.
#
# Works with Windows PowerShell 5.1. ASCII only: that one does not expect UTF-8.

# One block, so that a truncated download does nothing and `iex` leaves nothing
# behind in the session. For the same reason errors are thrown: `exit` would
# close the user's terminal.
& {
  param([string]$version = 'latest')
  $ErrorActionPreference = 'Stop'

  # Both are part of Windows since 10 1803. By path, as Git's GNU tar and
  # PowerShell's `curl` alias are something else.
  $curl = "$env:SystemRoot\System32\curl.exe"
  $tar = "$env:SystemRoot\System32\tar.exe"
  foreach ($exe in $curl, $tar) {
    if (-not (Test-Path -LiteralPath $exe)) { throw "$exe is required (Windows 10 1803 or later)" }
  }

  # As `hostPlatform` in src/hastur/install.nim. The second variable is only set
  # in a 32-bit PowerShell on a 64-bit Windows.
  $cpu = $env:PROCESSOR_ARCHITECTURE
  if ($env:PROCESSOR_ARCHITEW6432) { $cpu = $env:PROCESSOR_ARCHITEW6432 }
  if ($cpu -ne 'AMD64') {
    throw "there is no Nimony release for Windows on $cpu; build it from source: https://github.com/nim-lang/nimony#installation"
  }
  $platform = 'windows_amd64'

  $releases = 'https://github.com/nim-lang/nimony/releases'
  if ($env:NIMONY_RELEASES) { $releases = $env:NIMONY_RELEASES }
  $root = "$env:USERPROFILE\.nimony"
  if ($env:NIMONY_ROOT) { $root = $env:NIMONY_ROOT }
  $root = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($root)

  # `file` is for testing; curl never follows a redirect to it.
  $fetch = '--proto', '=https,file', '-fsSL'

  if ($version -eq 'latest') {
    # GitHub redirects this to `releases/tag/v<version>`.
    $url = & $curl @fetch -o NUL -w '%{url_effective}' "$releases/latest"
    if ($LASTEXITCODE -ne 0) { throw "cannot reach $releases" }
    if ($url -notmatch '/tag/v([^/]+)$') { throw "there is no release at $releases" }
    $version = $Matches[1]
  }
  if ($version -notmatch '\A[0-9]+\.[0-9]+\.[0-9]+\z') { throw "not a version: $version" }

  $dir = Join-Path $root $version
  if (-not (Test-Path -LiteralPath "$dir\release.txt")) {
    if (Test-Path -LiteralPath $dir) { throw "$dir exists but is not a Nimony release" }
    $archive = "nimony-$version-$platform.tar.gz"
    $url = "$releases/download/v$version/$archive"
    # In `$root` so that the move is a rename.
    $tmp = Join-Path $root ('.tmp-' + [IO.Path]::GetRandomFileName())
    [void][IO.Directory]::CreateDirectory($tmp)
    try {
      # From inside of it: a relative path has no user name to get garbled.
      Push-Location -LiteralPath $tmp
      try {
        Write-Host "Downloading $url"
        & $curl @fetch -o sha256 "$url.sha256"
        if ($LASTEXITCODE -ne 0) { throw "cannot download $url.sha256" }
        & $curl @fetch -o $archive $url
        if ($LASTEXITCODE -ne 0) { throw "cannot download $url" }
        $expected = (-split (Get-Content -LiteralPath sha256 -Raw))[0]
        if ((Get-FileHash -LiteralPath $archive -Algorithm SHA256).Hash -ne $expected) {
          throw "checksum mismatch for $url"
        }
        & $tar -xzf $archive
        if ($LASTEXITCODE -ne 0) { throw "cannot unpack $archive" }
      } finally {
        Pop-Location
      }
      Move-Item -LiteralPath (Join-Path $tmp $version) -Destination $dir
    } finally {
      Remove-Item -LiteralPath $tmp -Recurse -Force
    }
  }
  & "$dir\bin\hastur.exe" install
  if ($LASTEXITCODE -ne 0) { throw 'hastur install failed' }
} @args
