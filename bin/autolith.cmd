@echo off
rem Run the stable Windows launcher from cmd.exe, preferring PowerShell 7.
setlocal DisableDelayedExpansion
set "autolith_powershell=powershell.exe"
where pwsh.exe >nul 2>nul
if not errorlevel 1 set "autolith_powershell=pwsh.exe"
rem An unlabeled GOTO ends this batch before PowerShell can remove it.
rem CMD runs the rest of the line in the caller and keeps the PowerShell status.
(goto) 2>nul & %autolith_powershell% -NoProfile -ExecutionPolicy Bypass -File "%~dp0autolith.ps1" %*
