param([string]$Version,[string]$ReleaseBaseUrl=$(if($env:AUTOLITH_RELEASE_BASE_URL){$env:AUTOLITH_RELEASE_BASE_URL}else{'https://sh.lambda-symbolics.com/releases'}),[string]$ArchiveUrl,[string]$ChecksumUrl,[string]$InstallRoot,[string]$BinDirectory,[switch]$WithoutCommandLink)
$ErrorActionPreference='Stop'; Set-StrictMode -Version Latest
function Fail([string]$m){throw "Autolith installation failed: $m"}
function Fetch([string]$source,[string]$destination){if(Test-Path -LiteralPath $source -PathType Leaf){Copy-Item -LiteralPath $source -Destination $destination}else{Invoke-WebRequest -UseBasicParsing $source -OutFile $destination}}

function Get-AuiShimState([string]$Path, [string]$Contents) {
  $item = Get-Item -LiteralPath $Path -Force -ErrorAction SilentlyContinue
  if (-not $item) { return 'missing' }
  if (-not $item.PSIsContainer -and -not ($item.Attributes -band [IO.FileAttributes]::ReparsePoint) -and
      [IO.File]::ReadAllText($item.FullName) -ceq $Contents) {
    return 'owned'
  }
  return 'other'
}

function Sync-AuiShims([string]$Pointer, [string]$Directory, [bool]$HasAui, [bool]$Publish) {
  if ($HasAui -and -not $Publish) { return }

  # Encode the pointer once so it is literal in both PowerShell and CMD.
  $pointerId = [Convert]::ToBase64String([Text.Encoding]::UTF8.GetBytes($Pointer))
  $psContents = @'
$ErrorActionPreference = 'Stop'
$pointer = [Text.Encoding]::UTF8.GetString([Convert]::FromBase64String('{0}'))
$target = (Get-Content -Raw -Encoding UTF8 -LiteralPath $pointer).Trim()
$program = Join-Path $target 'bin\aui.exe'
if (-not (Test-Path -LiteralPath $program -PathType Leaf)) {{
  throw 'The selected Autolith release does not provide AUI.'
}}
$PSNativeCommandUseErrorActionPreference = $false
& $program @args
exit $LASTEXITCODE
'@ -f $pointerId
  $cmdContents = @'
@echo off
rem Autolith AUI pointer: {0}
setlocal DisableDelayedExpansion
where pwsh.exe >nul 2>nul
if errorlevel 1 goto windows_powershell
pwsh.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0aui.ps1" %*
exit /b %errorlevel%
:windows_powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0aui.ps1" %*
exit /b %errorlevel%
'@ -f $pointerId
  # Use CRLF for CMD regardless of the checkout line endings.
  $cmdContents = ($cmdContents -split '\r?\n' -join "`r`n") + "`r`n"
  $psContents = ($psContents -split '\r?\n' -join "`n") + "`n"

  $psShim = Join-Path $Directory 'aui.ps1'
  $cmdShim = Join-Path $Directory 'aui.cmd'
  $psState = Get-AuiShimState $psShim $psContents
  $cmdState = Get-AuiShimState $cmdShim $cmdContents
  if (-not $HasAui) {
    if ($psState -eq 'owned') { Remove-Item -LiteralPath $psShim }
    if ($cmdState -eq 'owned') { Remove-Item -LiteralPath $cmdShim }
  } elseif ($psState -ne 'other' -and $cmdState -ne 'other') {
    if ($psState -eq 'missing') { Set-Content -LiteralPath $psShim -Encoding utf8 -NoNewline -Value $psContents }
    if ($cmdState -eq 'missing') { Set-Content -LiteralPath $cmdShim -Encoding ascii -NoNewline -Value $cmdContents }
  }
  if ($HasAui) {
    if ((Get-AuiShimState $psShim $psContents) -eq 'owned') { $psShim }
    if ((Get-AuiShimState $cmdShim $cmdContents) -eq 'owned') { $cmdShim }
  }
}
function Sync-AutolithCommands {
  param([string]$Pointer, [string]$Directory, [string]$Receipt, [string]$Release, [bool]$HasAui, [bool]$Publish)
  $releases = @([IO.Path]::GetFileName($Release))
  $bindings = @()
  if (Test-Path -LiteralPath $Receipt) {
    $previous = Get-Content -Raw -Encoding UTF8 -LiteralPath $Receipt | ConvertFrom-Json
    if ($previous.Version -ne 1) { Fail 'The command ownership record is not supported.' }
    $bindings = @($previous.Bindings | Where-Object { $_.Directory -ne $Directory })
    $binding = $previous.Bindings | Where-Object { $_.Directory -eq $Directory }
    $releases = @($previous.Releases) + $releases
  } else {
    $binding = $null
  }
  $directoryCreated = -not (Test-Path -LiteralPath $Directory)
  if ($Publish) { New-Item -ItemType Directory -Force -Path $Directory | Out-Null }
  $auiCommands = @(Sync-AuiShims $Pointer $Directory $HasAui $Publish)
  if (-not $Publish) {
    if ($null -ne $binding) { $bindings += $binding }
  } else {
    if ($binding -and $binding.DirectoryCreated) { $directoryCreated = $true }
    $pointerId = [Convert]::ToBase64String([Text.Encoding]::UTF8.GetBytes($Pointer))
    foreach ($name in 'autolith', 'autolithd') {
      $retry = if ($name -eq 'autolith') {
        '$pending = Join-Path (Split-Path -Parent $pointer) ''uninstall-pending.ps1'''
        'if ($args.Count -gt 0 -and $args[0] -ceq ''uninstall'' -and (Test-Path -LiteralPath $pending -PathType Leaf)) {'
        '  & $pending -Operands @($args | Select-Object -Skip 1)'
        '  exit $LASTEXITCODE'
        '}'
      }
      $shim = Join-Path $Directory "$name.ps1"
      @('$ErrorActionPreference = ''Stop''',
        ('$pointer = [Text.Encoding]::UTF8.GetString([Convert]::FromBase64String(''{0}''))' -f $pointerId)) + @($retry | Where-Object { $_ }) + @(
        '$target = (Get-Content -Raw -Encoding UTF8 -LiteralPath $pointer).Trim()',
        ('& (Join-Path $target ''bin\{0}.ps1'') @args' -f $name),
        'exit $LASTEXITCODE') | Set-Content -LiteralPath $shim -Encoding UTF8
    }
    @('@echo off',
      "rem Autolith pointer: $pointerId",
      'setlocal DisableDelayedExpansion',
      'set "autolith_powershell=powershell.exe"',
      'where pwsh.exe >nul 2>nul',
      'if not errorlevel 1 set "autolith_powershell=pwsh.exe"',
      'rem An unlabeled GOTO ends this batch before PowerShell can remove it.',
      'rem CMD runs the rest of the line in the caller and keeps the PowerShell status.',
      '(goto) 2>nul & %autolith_powershell% -NoProfile -ExecutionPolicy Bypass -File "%~dp0autolith.ps1" %*') |
      Set-Content -LiteralPath (Join-Path $Directory 'autolith.cmd') -Encoding ascii

    $environment = Get-Item HKCU:\Environment
    $userPath = $environment.GetValue('Path', '', 'DoNotExpandEnvironmentNames')
    $pathEntry = $null
    if ($null -ne $binding) { $pathEntry = $binding.PathEntry }
    if (($userPath -split ';') -notcontains $Directory) {
      $pathEntry = $Directory
      $nextPath = if ($userPath) { "$userPath;$pathEntry" } else { $pathEntry }
      $kind = if ($environment.GetValueNames() -contains 'Path') { $environment.GetValueKind('Path') } else { 'ExpandString' }
      Set-ItemProperty HKCU:\Environment Path $nextPath -Type $kind
      $signal = [guid]::NewGuid().ToString()
      [Environment]::SetEnvironmentVariable($signal, '1', 'User')
      [Environment]::SetEnvironmentVariable($signal, [NullString]::value, 'User')
    }
    $commandPaths = @('autolith.ps1', 'autolith.cmd', 'autolithd.ps1' | ForEach-Object { Join-Path $Directory $_ })
    $commands = @(foreach ($path in ($commandPaths + $auiCommands)) {
      @{ Name = [IO.Path]::GetFileName($path); Hash = (Get-FileHash -LiteralPath $path -Algorithm SHA256).Hash }
    })
    $bindings += @{ Directory = $Directory; DirectoryCreated = $directoryCreated; PathEntry = $pathEntry; Commands = $commands }
  }
  $next = "$Receipt.$PID"
  try {
    @{ Version = 1; Releases = @($releases | Select-Object -Unique); Bindings = $bindings } | ConvertTo-Json -Depth 5 |
      Set-Content -LiteralPath $next -Encoding UTF8
    if (Test-Path -LiteralPath $Receipt) {
      [IO.File]::Replace($next, $Receipt, [NullString]::Value)
    } else {
      [IO.File]::Move($next, $Receipt)
    }
  } finally {
    if (Test-Path -LiteralPath $next) { Remove-Item -LiteralPath $next -Force }
  }
}
if(-not $env:LOCALAPPDATA){Fail 'LOCALAPPDATA is not set.'}
$p='x86_64-windows'
if(-not $Version){$r=[Net.WebRequest]::Create("$ReleaseBaseUrl/latest/$p").GetResponse();try{$Version=$r.ResponseUri.Segments[-1].Trim('/')}finally{$r.Dispose()}}
if($Version -notmatch '^v?\d+\.\d+\.\d+(?:-dev\.\d+)?$'){Fail 'version is malformed.'};if(-not $Version.StartsWith('v')){$Version="v$Version"}
$name="autolith-$Version-$p";if(-not $ArchiveUrl){$ArchiveUrl="$ReleaseBaseUrl/$Version/$name.zip"};if(-not $ChecksumUrl){$ChecksumUrl="$ArchiveUrl.sha256"}
if(-not $InstallRoot){$InstallRoot=Join-Path $env:LOCALAPPDATA 'autolith\installation'};if(-not $BinDirectory){$BinDirectory=Join-Path $env:LOCALAPPDATA 'autolith\bin'}
$InstallRoot = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($InstallRoot)
$BinDirectory = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($BinDirectory)
if ($BinDirectory.Contains(';')) { Fail 'The command directory cannot contain a semicolon.' }
$pointer = Join-Path $InstallRoot 'current'
if (Test-Path -LiteralPath (Join-Path $InstallRoot 'uninstall-pending.ps1')) {
  Fail 'An uninstall is incomplete. Finish it before reinstalling.'
}
$releases=Join-Path $InstallRoot 'releases';New-Item -ItemType Directory -Force -Path $releases|Out-Null;$temp=Join-Path $releases ".install.$PID"
try{New-Item -ItemType Directory -Force $temp|Out-Null;$zip=Join-Path $temp "$name.zip";$sum="$zip.sha256";Fetch $ArchiveUrl $zip;Fetch $ChecksumUrl $sum
 $line=@(Get-Content $sum|Where-Object{$_.Trim()});if($line.Count-ne 1-or $line[0]-notmatch '^([0-9A-Fa-f]{64})\s+\*?([^\\/]+)$'-or $Matches[2]-ne "$name.zip"){Fail 'checksum record is malformed.'};if((Get-FileHash $zip -Algorithm SHA256).Hash-ne $Matches[1]){Fail 'archive checksum is wrong.'}
 Expand-Archive $zip $temp;$src=Join-Path $temp $name;if(-not(Test-Path(Join-Path $src 'bin\autolith.cmd'))-or-not((Get-Content(Join-Path $src 'RELEASE'))-contains "platform=$p")){Fail 'archive layout is invalid.'}
 if (-not (Test-Path (Join-Path $src 'bin\autolithd.ps1') -PathType Leaf)) { Fail 'The server launcher is missing.' }
 $target = Join-Path $releases "$Version-$p"
 if (Test-Path -LiteralPath $target) { Remove-Item -Recurse -Force -LiteralPath $target }
 Move-Item -LiteralPath $src -Destination $target
 $hasAui = Test-Path -LiteralPath (Join-Path $target 'bin\aui.exe') -PathType Leaf
 Sync-AutolithCommands -Pointer $pointer -Directory $BinDirectory -Receipt (Join-Path $InstallRoot 'uninstall.json') `
   -Release $target -HasAui $hasAui -Publish (-not $WithoutCommandLink)
 $next = Join-Path $InstallRoot ".current.$PID"
 try {
   Set-Content -Encoding utf8 -NoNewline -LiteralPath $next -Value $target
   if (Test-Path -LiteralPath $pointer) {
     [IO.File]::Replace($next, $pointer, [NullString]::Value)
   } else {
     [IO.File]::Move($next, $pointer)
   }
 } finally {
   [IO.File]::Delete($next)
 }
 "Installed Autolith $($Version.TrimStart('v'))."
}finally{if(Test-Path $temp){Remove-Item -Recurse -Force $temp}}
