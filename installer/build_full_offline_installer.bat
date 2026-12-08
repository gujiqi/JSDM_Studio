@echo off
setlocal
if "%~3"=="" (
  echo Usage: %~nx0 "audited staging directory" "offline dependency kit" "new release directory"
  echo Prepare the self-contained .NET 10 x64 launcher first. See docs\WINDOWS_BUILD.md.
  exit /b 2
)
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0Build_Windows_Setups.ps1" -StageRoot "%~1" -DependencyKitRoot "%~2" -ReleaseDirectory "%~3"
exit /b %ERRORLEVEL%
