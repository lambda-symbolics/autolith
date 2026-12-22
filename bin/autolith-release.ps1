$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

# The packaged runtime manifest selects UTF-8 for Windows narrow APIs.
$releaseRoot = Split-Path -Parent $PSScriptRoot
$sourceRoot = Join-Path $releaseRoot 'libexec\autolith'
$daemon = (Split-Path -Leaf $PSCommandPath) -eq 'autolithd.ps1'
if (-not $daemon -and $args.Count -gt 0 -and $args[0] -ceq 'uninstall') {
  & (Join-Path $sourceRoot 'script\uninstall-windows.ps1') -ReleaseRoot $releaseRoot -Operands @($args | Select-Object -Skip 1)
  exit $LASTEXITCODE
}
$runtime = Join-Path $releaseRoot 'runtime\sbcl.exe'
$runtimeSource = Join-Path $releaseRoot 'libexec\sbcl-source'
$record = Join-Path $releaseRoot 'RELEASE'
if (-not (Test-Path -LiteralPath $record)) { throw 'Autolith release failed: RELEASE is missing.' }
$fields = @{}; Get-Content -LiteralPath $record | ForEach-Object { if ($_ -match '^([^=]+)=(.*)$') { $fields[$Matches[1]] = $Matches[2] } }
if ($fields.platform -ne 'x86_64-windows') { throw "Autolith release failed: RELEASE platform $($fields.platform) is not x86_64-windows." }
if (-not (Test-Path -LiteralPath $runtime) -or -not (Test-Path -LiteralPath (Join-Path $runtimeSource 'version.lisp-expr'))) { throw 'Autolith release failed: bundled SBCL runtime or source is missing.' }
$env:AUTOLITH_SBCL = $runtime
$env:AUTOLITH_SBCL_SOURCE_ROOT = $runtimeSource
$env:SBCL_HOME = Join-Path $releaseRoot 'runtime'
$native = Join-Path $releaseRoot 'native'
$fff = Get-ChildItem -LiteralPath $native -Filter '*fff*.dll' -File | Select-Object -First 1
$color = Get-ChildItem -LiteralPath $native -Filter '*colorlisp*.dll' -File | Select-Object -First 1
if (-not $fff -or -not $color) { throw 'Autolith release failed: bundled native libraries are missing.' }
$env:AUTOLITH_FFF_LIBRARY = $fff.FullName
$env:COLORLISP_NATIVE_LIBRARY = $color.FullName
. (Join-Path $sourceRoot 'bin\autolith-sandbox.ps1')
Set-AutolithSandboxDefault (Join-Path $native 'sandbox')
. (Join-Path $sourceRoot 'bin\autolith-openssl.ps1')
$openssl = Find-AutolithOpenSsl -SourceRoot $sourceRoot -OpenSslDirectory $native
if (-not $openssl -or $openssl.Directory -ne [IO.Path]::GetFullPath($native)) {
  throw 'Autolith release failed: a complete bundled OpenSSL DLL pair is missing.'
}
Set-AutolithOpenSslEnvironment -Libraries $openssl
$env:GIT_OPTIONAL_LOCKS = '0'
if ($args.Count -gt 0 -and $args[0] -eq '--autolith-release-probe') {
  "version=$($fields.version)"; "tag=$($fields.tag)"; "commit=$($fields.commit)"; "platform=$($fields.platform)"; "source=$sourceRoot"; "runtime=$runtime"; exit 0
}
$dataRoot = Join-Path (Join-Path $env:LOCALAPPDATA (Get-AutolithDirectoryName)) 'data'
$userIdentity = [System.Security.Principal.WindowsIdentity]::GetCurrent().User.Value
$imageRoot = Join-Path $releaseRoot (Join-Path '.autolith-images' $userIdentity)
$activeCore = Join-Path $imageRoot 'active\autolith-active.core'
$recoveryCore = Join-Path $imageRoot 'recovery\autolith-recovery.core'
$marker = Join-Path $dataRoot 'release-images'
$identity = "$($fields.tag):$($fields.platform)"
$usable = (Test-Path -LiteralPath $activeCore) -and (Test-Path -LiteralPath $recoveryCore) -and (Test-Path -LiteralPath $marker) -and ((Get-Content -Raw -LiteralPath $marker).Trim() -eq $identity)
if (-not $usable) {
  [Console]::Error.WriteLine('Building Autolith images for this machine. This happens once per release.')
  New-Item -ItemType Directory -Force -Path (Split-Path -Parent $activeCore),(Split-Path -Parent $recoveryCore),(Split-Path -Parent $marker) | Out-Null
  $previousSetup = $env:AUTOLITH_RELEASE_DEPENDENCY_SETUP
  try {
    $env:AUTOLITH_RELEASE_DEPENDENCY_SETUP = & $runtime --script (Join-Path $sourceRoot 'script\release-dependencies.lisp') $sourceRoot
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
    & $runtime --script (Join-Path $sourceRoot 'script\build-recovery.lisp') $recoveryCore
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
    & $runtime --script (Join-Path $sourceRoot 'script\build-active.lisp') $activeCore
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
  } finally {
    $env:AUTOLITH_RELEASE_DEPENDENCY_SETUP = $previousSetup
  }
  Set-Content -Encoding ascii -NoNewline -LiteralPath $marker -Value $identity
}
$env:AUTOLITH_ACTIVE_CORE = $activeCore
$env:AUTOLITH_RECOVERY_CORE = $recoveryCore
$entry = if ($daemon) {
  'bin\autolithd.lisp'
} else {
  'script\launcher.lisp'
}
& $runtime --script (Join-Path $sourceRoot 'script\runtime.lisp') --script (Join-Path $sourceRoot $entry) @args
exit $LASTEXITCODE
