# Exercise the installer with a local release archive in either PowerShell host.
$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest
$installer = Join-Path $PSScriptRoot 'install.ps1'
$root = Join-Path ([IO.Path]::GetTempPath()) ('autolith installer ' + [guid]::NewGuid())
$previousHome = $env:LOCALAPPDATA
$environment = Get-Item HKCU:\Environment
$previousPath = $environment.GetValue('Path', '', 'DoNotExpandEnvironmentNames')
$previousPathKind = if ($environment.GetValueNames() -contains 'Path') { $environment.GetValueKind('Path') } else { 'ExpandString' }

$version = 'v0.0.0'
$name = "autolith-$version-x86_64-windows"

function New-AuiFixtureArchive([string]$Source, [string]$Version, [string]$Label) {
  $name = "autolith-$Version-x86_64-windows"
  $fixture = Join-Path $root $name
  Copy-Item -Recurse -LiteralPath $Source -Destination $fixture
  $code = Join-Path $root 'aui-fixture.cs'
  Set-Content -Encoding ascii -LiteralPath $code -Value @"
using System;
public static class AuiFixture {
    public static int Main(string[] args) {
        Console.WriteLine("$Label" + ":" + String.Join("|", args));
        return 37;
    }
}
"@
  $compiler = Join-Path $env:WINDIR 'Microsoft.NET\Framework64\v4.0.30319\csc.exe'
  $exe = Join-Path $fixture 'bin\aui.exe'
  & $compiler /nologo /target:exe "/out:$exe" $code | Out-Host
  if ($LASTEXITCODE -ne 0) { throw 'Could not compile the AUI fixture.' }
  $zip = Join-Path $root "$name.zip"
  Compress-Archive -LiteralPath $fixture -DestinationPath $zip
  $hash = (Get-FileHash -LiteralPath $zip -Algorithm SHA256).Hash
  Set-Content -Encoding ascii -LiteralPath "$zip.sha256" -Value "$hash *$name.zip"
  return $zip
}

function Assert-AuiCommands([string]$Directory, [string]$Label) {
  $PSNativeCommandUseErrorActionPreference = $false
  foreach ($extension in 'ps1', 'cmd') {
    $launcher = Join-Path $Directory "aui.$extension"
    $output = @(& $launcher '--fixture' 'two words')
    if ($LASTEXITCODE -ne 37 -or $output.Count -ne 1 -or $output[0] -cne "${Label}:--fixture|two words") {
      throw "aui.$extension did not run the selected executable with its arguments and exit status."
    }
  }
}

function Assert-AutolithCommand([string]$Directory) {
  $PSNativeCommandUseErrorActionPreference = $false
  $previousCommandPath = $env:PATH
  try {
    foreach ($windowsPowerShell in $false, $true) {
      $env:PATH = if ($windowsPowerShell) {
        "$env:SystemRoot\System32;$env:SystemRoot\System32\WindowsPowerShell\v1.0"
      } else { $previousCommandPath }
      foreach ($status in 0, 64) {
        foreach ($remove in $false, $true) {
          $command = Join-Path $Directory ('autolith-exit-' + [guid]::NewGuid() + '.cmd')
          Copy-Item -LiteralPath (Join-Path $Directory 'autolith.cmd') -Destination $command
          $operands = @('-Status', "$status", '-Operand', 'space ! marker')
          if ($remove) { $operands += @('-RemoveCommand', '-CommandPath', $command) }
          $output = @(& $command @operands 2>&1)
          $major = if ($windowsPowerShell) { 5 } else { 7 }
          if ($LASTEXITCODE -ne $status -or $output.Count -ne 1 -or $output[0] -cne "${major}:space ! marker") {
            throw "The CMD launcher lost arguments or exit status $status (self-removal=$remove, Windows PowerShell=$windowsPowerShell)."
          }
          if ((Test-Path -LiteralPath $command) -ne (-not $remove)) {
            throw 'The CMD fixture did not perform the requested self-removal.'
          }
          if (-not $remove) { Remove-Item -LiteralPath $command }
        }
      }
    }
  } finally { $env:PATH = $previousCommandPath }

  # Verify that a CMD caller can continue after the invoked launcher removes itself.
  $caller = Join-Path $Directory ('autolith-caller-' + [guid]::NewGuid() + '.cmd')
  $command = Join-Path $Directory ('autolith-exit-' + [guid]::NewGuid() + '.cmd')
  Copy-Item -LiteralPath (Join-Path $Directory 'autolith.cmd') -Destination $command
  Set-Content -Encoding ascii -LiteralPath $caller -Value @'
@echo off
setlocal DisableDelayedExpansion
call "%~1" -Status 64 -Operand "space ! marker" -RemoveCommand -CommandPath "%~1"
set "status=%errorlevel%"
echo CMD caller resumed
exit /b %status%
'@
  try {
    $output = @(& $caller $command 2>&1)
    if ($LASTEXITCODE -ne 64 -or $output.Count -ne 2 -or $output[0] -cne '7:space ! marker' -or
        $output[1] -cne 'CMD caller resumed' -or (Test-Path -LiteralPath $command)) {
      throw 'The CMD caller did not resume with the expected status after self-removal.'
    }
  } finally { Remove-Item -LiteralPath $caller }
}

try {
  $source = Join-Path $root $name
  $sourceBin = Join-Path $source 'bin'
  New-Item -ItemType Directory -Force -Path $sourceBin | Out-Null
  Set-Content -Encoding ascii -LiteralPath (Join-Path $source 'RELEASE') -Value 'platform=x86_64-windows'
  Copy-Item -LiteralPath (Join-Path (Split-Path -Parent $PSScriptRoot) 'bin\autolith.cmd') -Destination $sourceBin
  Set-Content -Encoding ascii -LiteralPath (Join-Path $sourceBin 'autolith.ps1') -Value @'
param([int]$Status = 0, [string]$Operand = 'fixture launched', [switch]$RemoveCommand, [string]$CommandPath)
if ($RemoveCommand) { Remove-Item -LiteralPath $CommandPath }
if ($PSBoundParameters.ContainsKey('Status')) { "$($PSVersionTable.PSVersion.Major):$Operand" } else { $Operand }
exit $Status
'@
  Set-Content -Encoding ascii -LiteralPath (Join-Path $sourceBin 'autolithd.ps1') -Value @("'server launched'", 'exit 0')
  $archive = Join-Path $root "$name.zip"
  Compress-Archive -LiteralPath $source -DestinationPath $archive
  $checksum = "$archive.sha256"
  $hash = (Get-FileHash -LiteralPath $archive -Algorithm SHA256).Hash
  Set-Content -Encoding ascii -LiteralPath $checksum -Value "$hash *$name.zip"
  $env:LOCALAPPDATA = Join-Path $root 'local app data'
  $installation = Join-Path $env:LOCALAPPDATA 'autolith\installation'
  $bin = Join-Path $env:LOCALAPPDATA 'autolith\bin'
  $target = Join-Path $installation "releases\$version-x86_64-windows"
  $pointer = Join-Path $installation 'current'

  foreach ($attempt in 1..2) {
    & $installer -Version $version -ArchiveUrl $archive -ChecksumUrl $checksum
    if ((Get-Content -Raw -LiteralPath $pointer) -cne $target) {
      throw 'The installed release pointer does not name the extracted release.'
    }
    foreach ($launcher in 'autolith.ps1', 'autolith.cmd', 'autolithd.ps1') {
      if (-not (Test-Path -LiteralPath (Join-Path $bin $launcher) -PathType Leaf)) {
        throw "The installer did not create $launcher."
      }
    }
    $userPath = [Environment]::GetEnvironmentVariable('Path', 'User')
    if (@($userPath -split ';' | Where-Object { $_ -eq $bin }).Count -ne 1) {
      throw 'The launcher directory must occur once in the user PATH.'
    }
    $receipt = Get-Content -Raw -Encoding UTF8 -LiteralPath (Join-Path $installation 'uninstall.json') | ConvertFrom-Json
    if ($receipt.Bindings[0].PathEntry -cne $bin) { throw 'The appended user PATH entry was not recorded.' }
  }
  foreach ($extension in 'ps1', 'cmd') {
    if (Test-Path -LiteralPath (Join-Path $bin "aui.$extension")) {
      throw "The installer exposed aui.$extension without a bundled executable."
    }
  }
  $output = & (Join-Path $bin 'autolith.ps1')
  if ($LASTEXITCODE -ne 0 -or $output -ne 'fixture launched') {
    throw 'The installed PowerShell launcher did not run the selected release.'
  }
  $output = & (Join-Path $bin 'autolithd.ps1')
  if ($LASTEXITCODE -ne 0 -or $output -ne 'server launched') {
    throw 'The installed server launcher did not run the selected release.'
  }

  Assert-AutolithCommand $bin
  Assert-AutolithCommand (Join-Path $target 'bin')

  Set-Content -Encoding ascii -LiteralPath $checksum -Value (('0' * 64) + " *$name.zip")
  $rejected = $false
  try {
    & $installer -Version $version -ArchiveUrl $archive -ChecksumUrl $checksum
  } catch {
    if ($_.Exception.Message -notlike '*archive checksum is wrong*') { throw }
    $rejected = $true
  }
  if (-not $rejected) { throw 'The installer accepted an archive with the wrong checksum.' }
  if ((Get-Content -Raw -LiteralPath $pointer) -cne $target) {
    throw 'A rejected archive replaced the installed release pointer.'
  }

  Set-Content -Encoding ascii -LiteralPath $checksum -Value "$hash *$name.zip"
  $firstAui = New-AuiFixtureArchive $source 'v0.0.1' 'first'
  $nextAui = New-AuiFixtureArchive $source 'v0.0.2' 'second'
  $customRoot = Join-Path $root "custom installation's root"
  $customBin = Join-Path $root 'custom command directory'
  $custom = @{ InstallRoot = $customRoot; BinDirectory = $customBin }
  $first = @{ Version = 'v0.0.1'; ArchiveUrl = $firstAui; ChecksumUrl = "$firstAui.sha256" }
  $next = @{ Version = 'v0.0.2'; ArchiveUrl = $nextAui; ChecksumUrl = "$nextAui.sha256" }
  $headless = @{ Version = $version; ArchiveUrl = $archive; ChecksumUrl = $checksum }

  & $installer @custom @first -WithoutCommandLink
  if ((Test-Path -LiteralPath $customBin) -or
      ([Environment]::GetEnvironmentVariable('Path', 'User') -split ';') -contains $customBin) {
    throw 'WithoutCommandLink exposed the AUI command in a fresh installation.'
  }
  $rawPath = (Get-Item HKCU:\Environment).GetValue('Path', '', 'DoNotExpandEnvironmentNames')
  $customPath = "$rawPath;$customBin;;"
  Set-ItemProperty HKCU:\Environment Path $customPath -Type $previousPathKind
  & $installer @custom @first
  $receipt = Get-Content -Raw -Encoding UTF8 -LiteralPath (Join-Path $customRoot 'uninstall.json') | ConvertFrom-Json
  if ($null -ne $receipt.Bindings[0].PathEntry) {
    throw 'The pre-existing user PATH entry must not be recorded as owned.'
  }
  if ((Get-Item HKCU:\Environment).GetValue('Path', '', 'DoNotExpandEnvironmentNames') -cne $customPath) {
    throw 'The pre-existing user PATH was changed.'
  }
  Assert-AuiCommands $customBin 'first'
  & $installer @custom @next -WithoutCommandLink
  Assert-AuiCommands $customBin 'second'

  $auiPs = Join-Path $customBin 'aui.ps1'
  $auiCmd = Join-Path $customBin 'aui.cmd'
  & $installer @custom @headless
  if ((Test-Path -LiteralPath $auiPs) -or (Test-Path -LiteralPath $auiCmd)) {
    throw 'Switching to a release without AUI did not remove the owned shims.'
  }
  & $installer @custom @first
  Set-Content -Encoding ascii -LiteralPath $auiPs -Value "'independent AUI'"
  & $installer @custom @headless -WithoutCommandLink
  if ((& $auiPs) -ne 'independent AUI' -or (Test-Path -LiteralPath $auiCmd)) {
    throw 'Headless installation did not preserve the independent AUI shim and remove the owned one.'
  }
  Write-Host "Installer checks passed in PowerShell $($PSVersionTable.PSVersion)."
} finally {
  $env:LOCALAPPDATA = $previousHome
  Set-ItemProperty HKCU:\Environment Path $previousPath -Type $previousPathKind
  $dummy = [guid]::NewGuid().ToString()
  [Environment]::SetEnvironmentVariable($dummy, '1', 'User')
  [Environment]::SetEnvironmentVariable($dummy, [NullString]::value, 'User')
  if (Test-Path -LiteralPath $root) { Remove-Item -Recurse -Force -LiteralPath $root }
}

# The fixture programs return nonzero statuses by design.
exit 0
