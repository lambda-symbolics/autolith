param([string]$ReleaseRoot, [string[]]$Operands)
$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

function Get-AbsolutePath([string]$Path) {
  if ($Path -notmatch '^(?:[A-Za-z]:[\\/]|\\\\[^\\/]+[\\/][^\\/]+)') {
    throw "Expected an absolute Windows path: $Path"
  }
  $full = [IO.Path]::GetFullPath($Path)
  if ($full -eq [IO.Path]::GetPathRoot($full)) { return $full }
  return $full.TrimEnd('\', '/')
}

function Test-Within([string]$Path, [string]$Root) {
  return $Path -eq $Root -or $Path.StartsWith($Root.TrimEnd('\') + '\', [StringComparison]::OrdinalIgnoreCase)
}

function Get-ExistingItem([string]$Path) {
  try { Get-Item -LiteralPath $Path -Force } catch [System.Management.Automation.ItemNotFoundException] { }
}

function Assert-PlainPath([string]$Path) {
  # Refuse to delete through a junction or symlink, including at the target.
  for ($itemPath = $Path; $itemPath; $itemPath = [IO.Path]::GetDirectoryName($itemPath)) {
    $item = Get-ExistingItem $itemPath
    if ($item -and ($item.Attributes -band [IO.FileAttributes]::ReparsePoint)) {
      throw "The path contains a junction or symlink: $itemPath"
    }
  }
}

function Assert-PlainTree([string]$Path) {
  foreach ($item in Get-ChildItem -LiteralPath $Path -Force) {
    if ($item.Attributes -band [IO.FileAttributes]::ReparsePoint) {
      throw "The directory contains a junction or symlink: $($item.FullName)"
    }
    if ($item.PSIsContainer) { Assert-PlainTree $item.FullName }
  }
}

function Remove-ManagedPath([string]$Path) {
  Assert-PlainPath $Path
  $item = Get-ExistingItem $Path
  if (-not $item) { return }
  if ($item.PSIsContainer) { Assert-PlainTree $Path }
  Remove-Item -LiteralPath $Path -Force -Recurse
  [Console]::Error.WriteLine("Removed $Path")
}

function Assert-InstalledRelease([string]$Path) {
  Assert-PlainPath $Path
  $item = Get-ExistingItem $Path
  if (-not $item) { return }
  if (-not $item.PSIsContainer) { throw "The installed release path is not a directory: $Path" }
  $marker = Join-Path $Path 'RELEASE'
  Assert-PlainPath $marker
  if (-not (Get-ExistingItem $marker)) {
    if (Get-ChildItem -LiteralPath $Path -Force | Select-Object -First 1) {
      throw "The installed release marker is missing: $marker"
    }
    return
  }
  $tag = $item.Name -replace '-x86_64-windows\z', ''
  $fields = Get-Content -LiteralPath $marker
  if ($fields -cnotcontains "tag=$tag" -or $fields -cnotcontains 'platform=x86_64-windows') {
    throw "The installed release marker does not identify this release: $marker"
  }
}

function Remove-InstalledRelease([string]$Path) {
  Assert-InstalledRelease $Path
  if (-not (Get-ExistingItem $Path)) { return }
  # Keep the marker until all other entries are gone so retry can verify ownership.
  foreach ($item in Get-ChildItem -LiteralPath $Path -Force) {
    if ($item.Name -cne 'RELEASE') { Remove-ManagedPath $item.FullName }
  }
  Remove-ManagedPath (Join-Path $Path 'RELEASE')
  [IO.Directory]::Delete($Path)
  [Console]::Error.WriteLine("Removed release $Path")
}

function Remove-EmptyDirectory([string]$Path) {
  Assert-PlainPath $Path
  $item = Get-ExistingItem $Path
  if ($item -and $item.PSIsContainer -and -not (Get-ChildItem -LiteralPath $Path -Force | Select-Object -First 1)) {
    [IO.Directory]::Delete($Path)
  }
}

function Get-ApplicationRoot([string]$Override, [string]$Fallback) {
  if ($Override -match '^(?:[A-Za-z]:[\\/]|\\\\[^\\/]+[\\/][^\\/]+)') {
    return (Get-AbsolutePath (Join-Path $Override $directoryName))
  }
  return (Get-AbsolutePath $Fallback)
}

function Get-OwnedCommands($Binding) {
  $directory = Get-AbsolutePath $Binding.Directory
  Assert-PlainPath $directory
  foreach ($command in $Binding.Commands) {
    if ($command.Name -cnotin 'autolith.ps1', 'autolith.cmd', 'autolithd.ps1', 'aui.ps1', 'aui.cmd' -or
        $command.Hash -cnotmatch '^[0-9A-F]{64}\z') {
      throw "Invalid command ownership record for $directory."
    }
    $path = Join-Path $directory $command.Name
    $item = Get-ExistingItem $path
    if ($item -and -not $item.PSIsContainer -and -not ($item.Attributes -band [IO.FileAttributes]::ReparsePoint) -and
        (Get-FileHash -LiteralPath $path -Algorithm SHA256).Hash -ceq $command.Hash) {
      $path
    } elseif ($item) {
      [Console]::Error.WriteLine("Modified command was kept: $path")
    }
  }
}

function Get-UserPathParts([string]$Entry) {
  $key = Get-Item HKCU:\Environment
  $value = $key.GetValue('Path', '', 'DoNotExpandEnvironmentNames')
  $parts = @($value -split ';')
  if (@($parts | Where-Object { $_ -ceq $Entry }).Count -gt 1) {
    throw "The user PATH contains duplicate entries for $Entry. Leave one entry and retry."
  }
  $parts
}

function Remove-UserPathEntry([string]$Entry) {
  $parts = @(Get-UserPathParts $Entry)
  if ($parts -cnotcontains $Entry) { return }
  $next = ($parts | Where-Object { $_ -cne $Entry }) -join ';'
  $key = Get-Item HKCU:\Environment
  Set-ItemProperty HKCU:\Environment Path $next -Type $key.GetValueKind('Path')
  $signal = [guid]::NewGuid().ToString()
  [Environment]::SetEnvironmentVariable($signal, '1', 'User')
  [Environment]::SetEnvironmentVariable($signal, [NullString]::value, 'User')
  [Console]::Error.WriteLine("Removed user PATH entry $Entry")
}

$usage = 'Usage: autolith uninstall [--yes] [--help]'
if ($Operands -and $Operands[-1] -ceq '--') {
  $Operands = if ($Operands.Count -gt 1) { $Operands[0..($Operands.Count - 2)] }
}
if (@($Operands | Where-Object { $_ -cnotin '--yes', '--help', '-h' }).Count -gt 0) {
  [Console]::Error.WriteLine($usage)
  exit 64
}
if ($Operands -ccontains '--help' -or $Operands -ccontains '-h') {
  $usage
  'Remove installed Autolith commands, runtimes, built images, and caches. Keep user data and configuration.'
  exit 0
}

try {
  $resuming = -not $ReleaseRoot
  if ($resuming -and [IO.Path]::GetFileName($PSCommandPath) -cne 'uninstall-pending.ps1') {
    throw 'Run uninstall from the packaged Windows launcher.'
  }
  $release = if (-not $resuming) { Get-AbsolutePath $ReleaseRoot }
  $directoryName = if ($env:AUTOLITH_DIRECTORY_NAME) { $env:AUTOLITH_DIRECTORY_NAME } else { 'autolith' }
  if ($directoryName -cnotmatch '^[A-Za-z0-9][A-Za-z0-9._-]*\z' -or $directoryName.EndsWith('.')) {
    throw 'AUTOLITH_DIRECTORY_NAME is not a Windows directory name.'
  }
  $local = Get-AbsolutePath $env:LOCALAPPDATA
  $app = Join-Path $local $directoryName
  $defaultData = Join-Path $app 'data'
  $installerData = Join-Path $local 'autolith\data'
  $data = Get-ApplicationRoot $env:XDG_DATA_HOME $defaultData
  $state = Get-ApplicationRoot $env:XDG_STATE_HOME (Join-Path $app 'state')
  $roaming = Get-AbsolutePath $env:APPDATA
  $config = Get-ApplicationRoot $env:XDG_CONFIG_HOME (Join-Path $roaming $directoryName)
  $cache = Get-ApplicationRoot $env:XDG_CACHE_HOME (Join-Path $app 'cache')
  $preserved = @($data, $defaultData, $installerData, $config, $state, (Join-Path $app 'state'), (Join-Path $roaming $directoryName))
  foreach ($root in ($preserved | Select-Object -Unique)) { Assert-PlainPath $root }

  $targets = @(foreach ($root in ($data, $defaultData, $installerData | Select-Object -Unique)) {
    foreach ($entry in 'active', 'recovery', 'generations', 'lisp-images', 'runtimes', 'native', 'asdf-cache', 'recovery-worktrees', 'release-images', 'images.built-for') {
      Join-Path $root $entry
    }
  })
  $targets += $cache
  $installation = if ($resuming) { Get-AbsolutePath $PSScriptRoot } else {
    Split-Path -Parent (Split-Path -Parent $release)
  }
  $releases = Join-Path $installation 'releases'
  $receipt = Join-Path $installation 'uninstall.json'
  $pointer = Join-Path $installation 'current'
  $pending = Join-Path $installation 'uninstall-pending.ps1'
  $installedReleases = @()
  $bindings = @()
  $managed = $resuming -or ((Split-Path -Parent $release) -eq $releases -and (Get-ExistingItem $pointer))
  if ($managed) {
    foreach ($file in $pointer, $receipt, $pending) { Assert-PlainPath $file }
    if (-not $resuming -and (Get-Content -Raw -Encoding UTF8 -LiteralPath $pointer).Trim() -ne $release) {
      throw 'Run uninstall from the current installed release.'
    }
    if (-not $resuming -and (Get-ExistingItem $pending)) {
      & $pending -Operands $Operands
      exit $LASTEXITCODE
    }
    if (Get-ExistingItem $receipt) {
      $ownership = Get-Content -Raw -Encoding UTF8 -LiteralPath $receipt | ConvertFrom-Json
      if ($ownership.Version -ne 1) { throw 'The command ownership record is not supported.' }
      $bindings = @($ownership.Bindings)
      $installedReleases = @(foreach ($name in $ownership.Releases) {
        if ($name -cnotmatch '^v\d+\.\d+\.\d+(?:-dev\.\d+)?-x86_64-windows\z') {
          throw "Invalid release ownership record: $name"
        }
        Join-Path $releases $name
      })
      if (-not $resuming -and $installedReleases -notcontains $release) {
        throw "The installed release could not be verified: $release"
      }
    } elseif ($resuming -and -not (Get-ExistingItem $pointer)) {
      $targets = @()
    } else {
      throw 'Re-run the Windows installer to record command ownership, then retry.'
    }
  } else {
    # The extracted package itself is not owned by the installer.
    $identity = [Security.Principal.WindowsIdentity]::GetCurrent().User.Value
    $targets += Join-Path $release ".autolith-images\$identity"
  }

  $commands = @(foreach ($binding in $bindings) {
    if ($binding.PathEntry) {
      if ($binding.PathEntry -cne $binding.Directory) { throw 'Invalid user PATH ownership record.' }
      $null = Get-UserPathParts $binding.PathEntry
    }
    Get-OwnedCommands $binding
  })
  foreach ($target in ($targets + $installedReleases | Select-Object -Unique)) {
    Assert-PlainPath $target
    foreach ($root in $preserved) {
      if (Test-Within $root $target) {
        throw "The cleanup path overlaps a preserved directory: $target"
      }
    }
    foreach ($root in $state, $config, (Join-Path $app 'state'), (Join-Path $roaming $directoryName)) {
      if (Test-Within $target $root) { throw "The cleanup path overlaps a preserved directory: $target" }
    }
    if ($release -and $target -notin $installedReleases -and (Test-Within $release $target)) {
      throw "The cleanup path contains the release: $target"
    }
    if ($managed -and $target -notin $installedReleases -and (Test-Within $installation $target)) {
      throw "The cleanup path contains the installation: $target"
    }
    if ($managed -and $target -notin $installedReleases -and (Test-Within $target $installation)) {
      throw "The cleanup path is inside the installation: $target"
    }
    if ($target -in $installedReleases) { Assert-InstalledRelease $target }
    $item = Get-ExistingItem $target
    if ($item -and $item.PSIsContainer) { Assert-PlainTree $target }
  }
  [Console]::Error.WriteLine('Autolith uninstall removes:')
  foreach ($target in ($targets + $installedReleases + $commands | Select-Object -Unique)) {
    if (Get-ExistingItem $target) { [Console]::Error.WriteLine("  $target") }
  }
  foreach ($binding in $bindings) {
    if ($binding.PathEntry) { [Console]::Error.WriteLine("  User PATH entry: $($binding.PathEntry)") }
  }
  [Console]::Error.WriteLine('Autolith user data, configuration, and credentials are kept.')
  if ($Operands -cnotcontains '--yes') {
    [Console]::Error.Write('Continue? [y/N] ')
    $answer = [Console]::ReadLine()
    if ($null -eq $answer -or $answer.Trim() -notin 'y', 'yes') {
      [Console]::Error.WriteLine('Autolith was not removed.')
      exit 1
    }
  }
} catch {
  [Console]::Error.WriteLine("Autolith uninstall could not start: $_")
  exit 1
}

try {
  if ($managed -and -not $resuming) {
    # Keep a copy outside the release so a partial deletion can be retried.
    $temporary = "$pending.$([guid]::NewGuid())"
    try {
      [IO.File]::Copy($PSCommandPath, $temporary)
      [IO.File]::Move($temporary, $pending)
    } finally {
      [IO.File]::Delete($temporary)
    }
  }
  foreach ($target in ($targets | Select-Object -Unique)) { Remove-ManagedPath $target }
  if ($managed) {
    foreach ($target in $installedReleases) { Remove-InstalledRelease $target }
    foreach ($binding in $bindings) {
      $owned = @(Get-OwnedCommands $binding)
      $changed = @($binding.Commands | Where-Object {
        $path = Join-Path $binding.Directory $_.Name
        (Get-ExistingItem $path) -and $path -notin $owned
      })
      if ($binding.PathEntry) {
        if ($changed) {
          [Console]::Error.WriteLine("User PATH entry was kept because installed commands changed: $($binding.PathEntry)")
        } else {
          Remove-UserPathEntry $binding.PathEntry
        }
      }
      foreach ($target in $owned) { Remove-ManagedPath $target }
      if ($binding.DirectoryCreated) { Remove-EmptyDirectory $binding.Directory }
    }
    Remove-ManagedPath $pointer
    Remove-ManagedPath $receipt
    Remove-EmptyDirectory $releases
    Remove-ManagedPath $pending
    Remove-EmptyDirectory $installation
    if (Get-ExistingItem $installation) {
      [Console]::Error.WriteLine("Unrecorded files were kept in $installation")
    }
  } else {
    [Console]::Error.WriteLine("The extracted release was kept: $release")
  }
  [Console]::Error.WriteLine('Autolith uninstall finished.')
  exit 0
} catch {
  [Console]::Error.WriteLine("Autolith uninstall did not finish: $_")
  [Console]::Error.WriteLine('Close other Autolith processes, release any file locks, and retry.')
  if ($managed -and (Test-Path -LiteralPath $pending -PathType Leaf)) {
    [Console]::Error.WriteLine("To retry directly, run in PowerShell: & '$($pending.Replace("'", "''"))'")
  }
  exit 1
}