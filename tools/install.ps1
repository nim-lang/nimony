# Installs a Nimony release:
#   irm https://raw.githubusercontent.com/nim-lang/nimony/master/tools/install.ps1 | iex
#   & ([scriptblock]::Create((irm https://raw.githubusercontent.com/nim-lang/nimony/master/tools/install.ps1))) 6.0.2
#
# It runs the latest release's `hastur install <version>`, which does everything
# else, see src/hastur/install.nim. The counterpart for POSIX is `install.sh`.

# One block, so that a truncated download does nothing. Errors are thrown:
# under `iex` an `exit` would close the user's terminal.
& {
  $ErrorActionPreference = 'Stop'
  # The second variable is only set in a 32-bit PowerShell on a 64-bit Windows.
  if ('AMD64' -notin $env:PROCESSOR_ARCHITECTURE, $env:PROCESSOR_ARCHITEW6432) {
    throw 'there is no Nimony release for this CPU; build it from source: https://github.com/nim-lang/nimony#installation'
  }
  $releases = 'https://github.com/nim-lang/nimony/releases'
  if ($env:NIMONY_RELEASES) { $releases = $env:NIMONY_RELEASES }
  $url = "$releases/latest/download/hastur-windows_amd64.exe"
  $exe = Join-Path ([IO.Path]::GetTempPath()) "hastur-$([guid]::NewGuid()).exe"
  try {
    # `file` is for testing; curl never follows a redirect to it.
    & "$env:SystemRoot\System32\curl.exe" --proto '=https,file' -fsSL -o $exe $url
    if ($LASTEXITCODE -ne 0) { throw "cannot download $url" }
    $version = if ($args) { $args } else { 'latest' }
    & $exe install $version
    if ($LASTEXITCODE -ne 0) { throw 'the installation failed' }
  } finally {
    Remove-Item -LiteralPath $exe -ErrorAction SilentlyContinue
  }
} @args
