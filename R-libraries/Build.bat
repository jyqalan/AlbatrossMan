@echo off
rem Builds the AlbatrossMan R library and installs it in R on this computer.
rem The package file (AlbatrossMan_*.zip) is written to this folder. It does not go in Git.
rem R must be on the PATH.

rem Work from the folder this file is in
cd /d "%~dp0"

rem Remove the old package file, then install the library and make a new one
del /q AlbatrossMan_*.zip 2>nul
R CMD INSTALL --build AlbatrossMan || goto failed

echo.
echo Done. The AlbatrossMan library is installed, and its package file is in this folder.
exit /b 0

:failed
echo BUILD FAILED
exit /b 1
