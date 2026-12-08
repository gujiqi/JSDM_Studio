@echo off
call "%~dp0build_full_offline_installer.bat" %*
exit /b %ERRORLEVEL%
