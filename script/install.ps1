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
}
if(-not $env:LOCALAPPDATA){Fail 'LOCALAPPDATA is not set.'}
$p='x86_64-windows'
if(-not $Version){$r=[Net.WebRequest]::Create("$ReleaseBaseUrl/latest/$p").GetResponse();try{$Version=$r.ResponseUri.Segments[-1].Trim('/')}finally{$r.Dispose()}}
if($Version -notmatch '^v?\d+\.\d+\.\d+(?:-dev\.\d+)?$'){Fail 'version is malformed.'};if(-not $Version.StartsWith('v')){$Version="v$Version"}
$name="autolith-$Version-$p";if(-not $ArchiveUrl){$ArchiveUrl="$ReleaseBaseUrl/$Version/$name.zip"};if(-not $ChecksumUrl){$ChecksumUrl="$ArchiveUrl.sha256"}
if(-not $InstallRoot){$InstallRoot=Join-Path $env:LOCALAPPDATA 'autolith\installation'};if(-not $BinDirectory){$BinDirectory=Join-Path $env:LOCALAPPDATA 'autolith\bin'}
$InstallRoot = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($InstallRoot)
$pointer = Join-Path $InstallRoot 'current'
$releases=Join-Path $InstallRoot 'releases';New-Item -ItemType Directory -Force -Path $releases|Out-Null;$temp=Join-Path $releases ".install.$PID"
try{New-Item -ItemType Directory -Force $temp|Out-Null;$zip=Join-Path $temp "$name.zip";$sum="$zip.sha256";Fetch $ArchiveUrl $zip;Fetch $ChecksumUrl $sum
 $line=@(Get-Content $sum|Where-Object{$_.Trim()});if($line.Count-ne 1-or $line[0]-notmatch '^([0-9A-Fa-f]{64})\s+\*?([^\\/]+)$'-or $Matches[2]-ne "$name.zip"){Fail 'checksum record is malformed.'};if((Get-FileHash $zip -Algorithm SHA256).Hash-ne $Matches[1]){Fail 'archive checksum is wrong.'}
 Expand-Archive $zip $temp;$src=Join-Path $temp $name;if(-not(Test-Path(Join-Path $src 'bin\autolith.cmd'))-or-not((Get-Content(Join-Path $src 'RELEASE'))-contains "platform=$p")){Fail 'archive layout is invalid.'}
 if (-not (Test-Path (Join-Path $src 'bin\autolithd.ps1') -PathType Leaf)) { Fail 'The server launcher is missing.' }
 $target=Join-Path $releases "$Version-$p";if(Test-Path $target){Remove-Item -Recurse -Force $target};Move-Item $src $target;$next=Join-Path $InstallRoot ".current.$PID";Set-Content -Encoding utf8 -NoNewline -LiteralPath $next -Value $target;Move-Item -Force $next $pointer
 if(-not $WithoutCommandLink){New-Item -ItemType Directory -Force $BinDirectory|Out-Null;@('$ErrorActionPreference=''Stop''','$root=Split-Path -Parent $PSScriptRoot','$target=(Get-Content -Raw (Join-Path $root ''installation\current'')).Trim()','& (Join-Path $target ''bin\autolith.ps1'') @args','exit $LASTEXITCODE')|Set-Content -Encoding utf8 (Join-Path $BinDirectory 'autolith.ps1');@('@echo off','where pwsh >nul 2>nul','if %ERRORLEVEL% equ 0 (pwsh -NoProfile -ExecutionPolicy Bypass -File "%~dp0autolith.ps1" %* & exit /b %ERRORLEVEL%)','powershell -NoProfile -ExecutionPolicy Bypass -File "%~dp0autolith.ps1" %*')|Set-Content -Encoding ascii (Join-Path $BinDirectory 'autolith.cmd');$k=Get-Item HKCU:\Environment;$u=$k.GetValue('Path','','DoNotExpandEnvironmentNames');if(-not(($u-split ';')-contains $BinDirectory)){Set-ItemProperty HKCU:\Environment Path (($u.TrimEnd(';')+';'+$BinDirectory).TrimStart(';')) -Type $(if($k.GetValueNames()-contains'Path'){$k.GetValueKind('Path')}else{'ExpandString'});$d=[guid]::NewGuid().ToString();[Environment]::SetEnvironmentVariable($d,'1','User');[Environment]::SetEnvironmentVariable($d,[NullString]::value,'User')}}
 if (-not $WithoutCommandLink) {
   @('$ErrorActionPreference=''Stop''',
     '$root=Split-Path -Parent $PSScriptRoot',
     '$target=(Get-Content -Raw (Join-Path $root ''installation\current'')).Trim()',
     '& (Join-Path $target ''bin\autolithd.ps1'') @args',
     'exit $LASTEXITCODE') | Set-Content -Encoding utf8 (Join-Path $BinDirectory 'autolithd.ps1')
 }
 $hasAui = Test-Path -LiteralPath (Join-Path $target 'bin\aui.exe') -PathType Leaf
 Sync-AuiShims $pointer $BinDirectory $hasAui (-not $WithoutCommandLink)
 "Installed Autolith $($Version.TrimStart('v'))."
}finally{if(Test-Path $temp){Remove-Item -Recurse -Force $temp}}
