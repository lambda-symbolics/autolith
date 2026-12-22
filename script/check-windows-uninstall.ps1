param([Parameter(Mandatory = $true)][string]$Archive)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest
$archivePath = (Get-Item -LiteralPath $Archive).FullName
if ([IO.Path]::GetFileName($archivePath) -cnotmatch '^autolith-(v\d+\.\d+\.\d+(?:-dev\.\d+)?)-x86_64-windows\.zip\z') {
  throw 'Expected an addressed Windows release ZIP and its checksum sidecar.'
}
$version = $Matches[1]
$installer = Join-Path $PSScriptRoot 'install.ps1'
$powerShell = (Get-Process -Id $PID).Path
$root = Join-Path ([IO.Path]::GetTempPath()) ('autolith uninstall ' + [guid]::NewGuid())
$registry = Get-Item HKCU:\Environment
$hadPath = $registry.GetValueNames() -contains 'Path'
$previousPath = $registry.GetValue('Path', '', 'DoNotExpandEnvironmentNames')
$previousKind = if ($hadPath) { $registry.GetValueKind('Path') }
$variables = @{}
foreach ($name in 'LOCALAPPDATA', 'APPDATA', 'XDG_DATA_HOME', 'XDG_STATE_HOME', 'XDG_CACHE_HOME', 'XDG_CONFIG_HOME', 'AUTOLITH_DIRECTORY_NAME') {
  $variables[$name] = [Environment]::GetEnvironmentVariable($name, 'Process')
}

function Invoke-Uninstall([string]$Launcher, [string]$Flags, [string]$Answer) {
  $start = New-Object Diagnostics.ProcessStartInfo
  if ($Launcher.EndsWith('.cmd')) {
    $start.FileName = $env:ComSpec
    $start.Arguments = '/d /s /c ""{0}" uninstall {1}"' -f $Launcher, $Flags
  } else {
    $start.FileName = $powerShell
    $start.Arguments = '-NoProfile -ExecutionPolicy Bypass -File "{0}" uninstall {1}' -f $Launcher, $Flags
  }
  $start.UseShellExecute = $false
  $start.RedirectStandardInput = $true
  $start.RedirectStandardOutput = $true
  $start.RedirectStandardError = $true
  $process = [Diagnostics.Process]::Start($start)
  try {
    $output = $process.StandardOutput.ReadToEndAsync()
    $errors = $process.StandardError.ReadToEndAsync()
    if ($Answer) { $process.StandardInput.WriteLine($Answer) }
    $process.StandardInput.Close()
    $process.WaitForExit()
    [pscustomobject]@{ Status = $process.ExitCode; Text = $output.Result + $errors.Result }
  } finally {
    $process.Dispose()
  }
}

function Assert-Exit($Result, [int]$Expected) {
  if ($Result.Status -ne $Expected) {
    throw "Expected exit $Expected, received $($Result.Status): $($Result.Text)"
  }
}

function Set-FixtureFile([string]$Path) {
  [IO.Directory]::CreateDirectory((Split-Path -Parent $Path)) | Out-Null
  [IO.File]::WriteAllText($Path, 'fixture')
  $Path
}

function Assert-Preserved([string[]]$Paths) {
  foreach ($path in $Paths) {
    if (-not [IO.File]::Exists($path) -or [IO.File]::ReadAllText($path) -cne 'fixture') {
      throw "The preserved file was removed or changed: $path"
    }
  }
}

function Assert-Absent([string[]]$Paths) {
  foreach ($path in $Paths) {
    if (Test-Path -LiteralPath $path) { throw "Not removed: $path" }
  }
}

function Assert-UserPath([string]$Value) {
  $current = Get-Item HKCU:\Environment
  if ($current.GetValue('Path', '', 'DoNotExpandEnvironmentNames') -cne $Value -or
      $current.GetValueKind('Path') -ne [Microsoft.Win32.RegistryValueKind]::ExpandString) {
    throw 'The raw user PATH or its registry type did not match.'
  }
}

try {
  foreach ($name in $variables.Keys) {
    [Environment]::SetEnvironmentVariable($name, [NullString]::Value, 'Process')
  }
  foreach ($layout in 'default', 'custom') {
    $env:LOCALAPPDATA = Join-Path $root "$layout local"
    $env:APPDATA = Join-Path $root "$layout roaming"
    $app = Join-Path $env:LOCALAPPDATA 'autolith'
    $options = @{}
    if ($layout -eq 'default') {
      $installation = Join-Path $app 'installation'
      $bin = Join-Path $app 'bin'
      $data = Join-Path $app 'data'
      $cache = Join-Path $app 'cache'
      $rawPath = '%SystemRoot%\System32;;C:\unrelated;'
    } else {
      $installation = Join-Path $root "custom installation's root"
      $bin = Join-Path $root 'custom command directory'
      $options = @{ InstallRoot = $installation; BinDirectory = $bin }
      $env:XDG_DATA_HOME = Join-Path $root 'xdg data'
      $env:XDG_CACHE_HOME = Join-Path $root 'xdg cache'
      $data = Join-Path $env:XDG_DATA_HOME 'autolith'
      $cache = Join-Path $env:XDG_CACHE_HOME 'autolith'
      $rawPath = "%SystemRoot%\System32;$bin;;C:\unrelated;"
    }
    Set-ItemProperty HKCU:\Environment Path $rawPath -Type ExpandString
    $registryPath = if ($layout -eq 'default') { "$rawPath;$bin" } else { $rawPath }
    & $installer -Version $version -ArchiveUrl $archivePath -ChecksumUrl "$archivePath.sha256" @options
    Assert-UserPath $registryPath
    $release = (Get-Content -Raw -Encoding UTF8 -LiteralPath (Join-Path $installation 'current')).Trim()
    $launcher = Join-Path $bin 'autolith.ps1'
    $command = Join-Path $bin 'autolith.cmd'
    $server = Join-Path $bin 'autolithd.ps1'
    $pending = Join-Path $installation 'uninstall-pending.ps1'
    $preserved = @(
      (Set-FixtureFile (Join-Path $data 'conversations\saved.sexp'))
      (Set-FixtureFile (Join-Path $data 'image-commits\saved.sexp'))
      (Set-FixtureFile (Join-Path $app 'state\credentials.sexp'))
      (Set-FixtureFile (Join-Path $env:APPDATA 'autolith\init.lisp'))
      (Set-FixtureFile (Join-Path $bin 'other-tool.cmd'))
      (Set-FixtureFile (Join-Path $root 'source checkout\.git\HEAD'))
    )
    $managed = @(
      (Set-FixtureFile (Join-Path $data 'runtimes\managed\sbcl.exe'))
      (Set-FixtureFile (Join-Path $data 'active\autolith-active.core'))
      (Set-FixtureFile (Join-Path $cache 'downloads\cached.bin'))
    )
    $image = Set-FixtureFile (Join-Path $release '.autolith-images\fixture\autolith-active.core')

    if ($layout -eq 'default') {
      Assert-Exit (Invoke-Uninstall $command '--help' '') 0
      Assert-Exit (Invoke-Uninstall $command '--unknown' '') 64
      $refusal = Invoke-Uninstall $launcher '' 'n'
      Assert-Exit $refusal 1
      if ($refusal.Text -notmatch 'Continue\?') { throw 'No confirmation prompt was presented.' }
      Assert-Preserved ($preserved + $managed + $image)
      Assert-UserPath $registryPath
      Assert-Absent @($pending)
      $junction = Join-Path $cache 'linked checkout'
      $checkout = Join-Path $root 'source checkout'
      New-Item -ItemType Junction -Path $junction -Target $checkout | Out-Null
      try {
        Assert-Exit (Invoke-Uninstall $launcher '--yes' '') 1
        Assert-Preserved ($preserved + $managed + $image)
        Assert-Absent @($pending)
      } finally {
        [IO.Directory]::Delete($junction)
      }
      $alias = Join-Path $root 'preserved config alias'
      $aliasedConfig = Set-FixtureFile (Join-Path $cache 'autolith\init.lisp')
      New-Item -ItemType Junction -Path $alias -Target $cache | Out-Null
      $env:XDG_CONFIG_HOME = $alias
      try {
        Assert-Exit (Invoke-Uninstall $launcher '--yes' '') 1
        Assert-Preserved ($preserved + $managed + $image + $aliasedConfig)
        Assert-Absent @($pending)
      } finally {
        [Environment]::SetEnvironmentVariable('XDG_CONFIG_HOME', [NullString]::Value, 'Process')
        [IO.Directory]::Delete($alias)
        [IO.File]::Delete($aliasedConfig)
      }
      $env:XDG_CACHE_HOME = $installation
      $inside = Set-FixtureFile (Join-Path $installation 'autolith\unrecorded.txt')
      try {
        Assert-Exit (Invoke-Uninstall $launcher '--yes' '') 1
        Assert-Preserved ($preserved + $managed + $image + $inside)
        Assert-Absent @($pending)
      } finally {
        [Environment]::SetEnvironmentVariable('XDG_CACHE_HOME', [NullString]::Value, 'Process')
        [IO.File]::Delete($inside)
        [IO.Directory]::Delete((Split-Path -Parent $inside))
      }

      $runtime = Join-Path $release 'runtime\sbcl.exe'
      $lock = [IO.File]::Open($runtime, 'Open', 'Read', 'Read')
      try {
        $blocked = Invoke-Uninstall $launcher '' 'yes'
        Assert-Exit $blocked 1
        foreach ($file in $runtime, $launcher, $command, $pending) {
          if (-not [IO.File]::Exists($file)) { throw "No retry route after a sharing failure: $file" }
        }
        Assert-UserPath $registryPath
      } finally {
        $lock.Dispose()
      }
      Assert-Exit (Invoke-Uninstall $command '--yes' '') 0
      Assert-Absent @($server, $installation)
    } else {
      $preserved += Set-FixtureFile $server
      $unrecorded = Join-Path $installation 'releases\v99.0.0-x86_64-windows'
      $preserved += Set-FixtureFile (Join-Path $unrecorded '.git\HEAD')
      Set-Content -LiteralPath (Join-Path $unrecorded 'RELEASE') -Value 'platform=x86_64-windows', 'tag=v99.0.0'
      $result = Invoke-Uninstall $launcher '' 'y'
      Assert-Exit $result 0
      if ($result.Text -notmatch 'Continue\?') { throw 'No confirmation prompt was presented.' }
    }
    Assert-Absent ($managed + @($cache, $image, $release, $launcher, $command, $pending,
      (Join-Path $installation 'current'), (Join-Path $installation 'uninstall.json')))
    Assert-Preserved $preserved
    Assert-UserPath $rawPath
    "Verified packaged uninstall for the $layout installation."
  }
  foreach ($name in 'XDG_DATA_HOME', 'XDG_CACHE_HOME') {
    [Environment]::SetEnvironmentVariable($name, [NullString]::Value, 'Process')
  }
  $env:LOCALAPPDATA = Join-Path $root 'shared local'
  $env:APPDATA = Join-Path $root 'shared roaming'
  $first = Join-Path $root 'first installation'
  $second = Join-Path $root 'second installation'
  $bin = Join-Path $root 'shared commands'
  $rawPath = '%SystemRoot%\System32;C:\unrelated'
  Set-ItemProperty HKCU:\Environment Path $rawPath -Type ExpandString
  & $installer -Version $version -ArchiveUrl $archivePath -ChecksumUrl "$archivePath.sha256" -InstallRoot $first -BinDirectory $bin
  $firstRelease = (Get-Content -Raw -Encoding UTF8 -LiteralPath (Join-Path $first 'current')).Trim()
  & $installer -Version $version -ArchiveUrl $archivePath -ChecksumUrl "$archivePath.sha256" -InstallRoot $second -BinDirectory $bin
  $shared = Join-Path $bin 'autolith.ps1'
  $contents = [IO.File]::ReadAllText($shared)
  Assert-Exit (Invoke-Uninstall (Join-Path $firstRelease 'bin\autolith.ps1') '--yes' '') 0
  Assert-Absent @($first)
  if ([IO.File]::ReadAllText($shared) -cne $contents) { throw 'The other installation command was changed.' }
  Assert-UserPath "$rawPath;$bin"
  Assert-Exit (Invoke-Uninstall $shared '--help' '') 0
  'Verified shared command-directory preservation.'
} finally {
  try {
    if ($hadPath) {
      Set-ItemProperty HKCU:\Environment Path $previousPath -Type $previousKind
    } else {
      Remove-ItemProperty HKCU:\Environment Path -ErrorAction SilentlyContinue
    }
    $signal = [guid]::NewGuid().ToString()
    [Environment]::SetEnvironmentVariable($signal, '1', 'User')
    [Environment]::SetEnvironmentVariable($signal, [NullString]::Value, 'User')
    foreach ($name in $variables.Keys) {
      $value = if ($null -eq $variables[$name]) { [NullString]::Value } else { $variables[$name] }
      [Environment]::SetEnvironmentVariable($name, $value, 'Process')
    }
  } finally {
    if (Test-Path -LiteralPath $root) { Remove-Item -LiteralPath $root -Force -Recurse }
  }
}
