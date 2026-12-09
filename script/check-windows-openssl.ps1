# Filesystem-only fixtures, usable in Windows PowerShell 5.1 and PowerShell 7.
$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest
. (Join-Path (Split-Path -Parent $PSScriptRoot) 'bin/autolith-openssl.ps1')

function Assert-OpenSsl([bool]$Condition, [string]$Message) {
  if (-not $Condition) { throw $Message }
  $script:checks++
}

function New-OpenSslPair([string]$Directory, [int]$Major) {
  New-Item -ItemType Directory -Force -Path $Directory | Out-Null
  foreach ($library in 'crypto', 'ssl') {
    Set-Content -LiteralPath (Join-Path $Directory "lib$library-$Major-x64.dll") -Value "$library $Major"
  }
}

$checks = 0
$temporary = Join-Path ([IO.Path]::GetTempPath()) ( 'autolith-openssl-' + [guid]::NewGuid().ToString('N'))
$oldOpenSslDirectory = $env:AUTOLITH_OPENSSL_DIRECTORY
$oldCryptoLibrary = $env:AUTOLITH_OPENSSL_CRYPTO_LIBRARY
$oldSslLibrary = $env:AUTOLITH_OPENSSL_SSL_LIBRARY
$oldPath = $env:PATH
try {
  $source = Join-Path $temporary 'source'
  $local = Join-Path $source 'native/openssl'
  $override = Join-Path $temporary 'override with spaces'
  $git = Join-Path $temporary 'Git/cmd/git.exe'
  $gitBin = Join-Path $temporary 'Git/mingw64/bin'
  New-Item -ItemType Directory -Force -Path $source | Out-Null
  # Supply an absent Git path and empty override to isolate the host installation.
  $arguments = @{ SourceRoot = $source; OpenSslDirectory = ''; GitCommand = $git }
  Assert-OpenSsl ($null -eq (Find-AutolithOpenSsl @arguments)) 'Absence must return null.'

  foreach ($major in 3, 4) {
    New-OpenSslPair $gitBin $major
    $pair = Find-AutolithOpenSsl @arguments
    Assert-OpenSsl ($pair.Major -eq $major) "OpenSSL $major was not selected."
    Assert-OpenSsl ((Split-Path -Leaf $pair.Crypto) -eq "libcrypto-$major-x64.dll") 'Wrong crypto ABI.'
    Assert-OpenSsl ((Split-Path -Leaf $pair.Ssl) -eq "libssl-$major-x64.dll") 'Wrong SSL ABI.'
    Set-AutolithOpenSslEnvironment -Libraries $pair
    Assert-OpenSsl ($env:AUTOLITH_OPENSSL_CRYPTO_LIBRARY -eq [IO.Path]::GetFullPath($pair.Crypto)) 'Export the selected crypto DLL path.'
    Assert-OpenSsl ($env:AUTOLITH_OPENSSL_SSL_LIBRARY -eq [IO.Path]::GetFullPath($pair.Ssl)) 'Export the selected SSL DLL path.'
    Assert-OpenSsl (($env:PATH -split ';', 2)[0] -eq $pair.Directory) 'Prepend the selected DLL directory to PATH.'
    $bundle = Join-Path $temporary "bundle-$major"
    New-Item -ItemType Directory -Path $bundle | Out-Null
    foreach ($dll in $pair.Crypto, $pair.Ssl) { Copy-Item -LiteralPath $dll -Destination $bundle }
    Assert-OpenSsl (@(Get-ChildItem -LiteralPath $bundle).Count -eq 2) 'Bundle must contain exactly one pair.'
    Remove-Item -LiteralPath $gitBin -Recurse -Force
  }

  foreach ($layout in 'ucrt64', 'mingw64') {
    $libraryDirectory = Join-Path $temporary "Git/$layout/bin"
    New-OpenSslPair $libraryDirectory 4
    foreach ($entry in 'cmd/git.exe', 'bin/git.exe', "$layout/bin/git.exe") {
      $pair = Find-AutolithOpenSsl -SourceRoot $source -OpenSslDirectory '' -GitCommand (Join-Path $temporary "Git/$entry")
      Assert-OpenSsl ($pair.Directory -eq [IO.Path]::GetFullPath($libraryDirectory)) "Git entry '$entry' must find $layout libraries."
    }
    Remove-Item -LiteralPath $libraryDirectory -Recurse -Force
  }
  $modernBin = Join-Path $temporary 'Git/ucrt64/bin'
  New-OpenSslPair $modernBin 3
  New-OpenSslPair $gitBin 4
  Assert-OpenSsl ((Find-AutolithOpenSsl @arguments).Directory -eq [IO.Path]::GetFullPath($modernBin)) 'Prefer the current Git UCRT64 layout.'
  Remove-Item -LiteralPath $modernBin -Recurse -Force

  New-OpenSslPair $gitBin 4
  New-OpenSslPair $local 3
  $pair = Find-AutolithOpenSsl @arguments
  Assert-OpenSsl ($pair.Directory -eq [IO.Path]::GetFullPath($local)) 'Local OpenSSL must precede Git.'
  New-OpenSslPair $override 3
  $arguments.OpenSslDirectory = $override
  $env:AUTOLITH_OPENSSL_DIRECTORY = $override
  $pair = Find-AutolithOpenSsl -SourceRoot $source -GitCommand $git
  Assert-OpenSsl ($pair.Directory -eq [IO.Path]::GetFullPath($override)) 'Environment override must precede local OpenSSL.'
  $pair = Find-AutolithOpenSsl @arguments
  Assert-OpenSsl ($pair.Directory -eq [IO.Path]::GetFullPath($override)) 'Override must precede local OpenSSL.'
  New-OpenSslPair $override 4
  Assert-OpenSsl ((Find-AutolithOpenSsl @arguments).Major -eq 4) 'Prefer 4 when both complete ABIs exist.'

  # Partial pairs fail instead of combining libraries across ABIs or directories.
  foreach ($names in @(
    @('libcrypto-3-x64.dll'),
    @('libssl-4-x64.dll'),
    @('libcrypto-4-x64.dll', 'libssl-3-x64.dll'),
    @('libcrypto-3-x64.dll', 'libssl-3-x64.dll', 'libcrypto-4-x64.dll')
  )) {
    Remove-Item -LiteralPath $override -Recurse -Force
    New-Item -ItemType Directory -Path $override | Out-Null
    foreach ($name in $names) { Set-Content -LiteralPath (Join-Path $override $name) -Value 'fixture' }
    $rejected = $false
    try { $null = Find-AutolithOpenSsl @arguments } catch {
      if ($_.Exception.Message -notlike 'Incomplete OpenSSL * pair in *') { throw }
      $rejected = $true
    }
    Assert-OpenSsl $rejected 'Partial or mismatched ABI must fail, even with a valid lower-priority directory.'
  }
  Remove-Item -LiteralPath $override -Recurse -Force
  Assert-OpenSsl ((Find-AutolithOpenSsl @arguments).Directory -eq [IO.Path]::GetFullPath($local)) 'Missing override must fall through.'
  Write-Host "OpenSSL discovery: $checks checks passed in PowerShell $($PSVersionTable.PSVersion)."
} finally {
  $env:AUTOLITH_OPENSSL_DIRECTORY = $oldOpenSslDirectory
  $env:AUTOLITH_OPENSSL_CRYPTO_LIBRARY = $oldCryptoLibrary
  $env:AUTOLITH_OPENSSL_SSL_LIBRARY = $oldSslLibrary
  $env:PATH = $oldPath
  if (Test-Path -LiteralPath $temporary) { Remove-Item -LiteralPath $temporary -Recurse -Force }
}
