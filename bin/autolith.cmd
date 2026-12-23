@echo off
rem Run the stable Windows launcher from cmd.exe, preferring PowerShell 7.
setlocal DisableDelayedExpansion
where pwsh.exe >nul 2>nul
if errorlevel 1 goto windows_powershell
rem Read the invocation and exit together because uninstall can remove this file.
pwsh.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0autolith.ps1" %* & call exit /b %%errorlevel%%
:windows_powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0autolith.ps1" %* & call exit /b %%errorlevel%%
