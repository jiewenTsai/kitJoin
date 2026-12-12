@echo off
rem kitJoin launcher for Windows: double-click to start the app (no RStudio needed).
rem
rem Keep this file ASCII only. After "chcp 65001", cmd reads a batch file with Chinese text from
rem the wrong place (it jumps into the middle of a line and runs the rest as a command). The
rem Chinese messages are in scripts\msg\*.txt (UTF-8, printed with "type"); the English text after
rem each "call :say" is used only when that file is missing.
chcp 65001 >nul
setlocal
cd /d "%~dp0"
set "HERE=%~dp0"
title KIT kitJoin

echo.
echo  ========================================
call :say title "  kitJoin - KIT data processing tool"
echo  ========================================
echo.
call :say folder " Folder: "
echo "%CD%"
echo.

if not exist "%HERE%scripts\run_app.R" goto no_run_app
if not exist "%HERE%app.R" goto no_app

set "RSCRIPT="

rem The R with the highest version (the same rule as the kitverse installer): every R in the
rem registry and the usual folders. Only when that fails (for example PowerShell is blocked) are
rem the older places below searched in order.
call :say finding "Looking for R..."
if exist "%~dp0scripts\find_r.ps1" (
  for /f "usebackq delims=" %%i in (`powershell -NoProfile -ExecutionPolicy Bypass -File "%~dp0scripts\find_r.ps1"`) do set "RSCRIPT=%%i"
)
if defined RSCRIPT goto run

where Rscript.exe >nul 2>&1
if not errorlevel 1 (
  for /f "delims=" %%i in ('where Rscript.exe') do ( set "RSCRIPT=%%i" & goto run )
)

for /f "tokens=2*" %%a in ('reg query "HKLM\SOFTWARE\R-core\R64" /v InstallPath 2^>nul') do (
  if exist "%%b\bin\x64\Rscript.exe" ( set "RSCRIPT=%%b\bin\x64\Rscript.exe" & goto run )
  if exist "%%b\bin\Rscript.exe"     ( set "RSCRIPT=%%b\bin\Rscript.exe"     & goto run )
)

for /f "tokens=2*" %%a in ('reg query "HKCU\SOFTWARE\R-core\R64" /v InstallPath 2^>nul') do (
  if exist "%%b\bin\x64\Rscript.exe" ( set "RSCRIPT=%%b\bin\x64\Rscript.exe" & goto run )
  if exist "%%b\bin\Rscript.exe"     ( set "RSCRIPT=%%b\bin\Rscript.exe"     & goto run )
)

for /f "tokens=2*" %%a in ('reg query "HKLM\SOFTWARE\R-core\R" /v InstallPath 2^>nul') do (
  if exist "%%b\bin\x64\Rscript.exe" ( set "RSCRIPT=%%b\bin\x64\Rscript.exe" & goto run )
  if exist "%%b\bin\Rscript.exe"     ( set "RSCRIPT=%%b\bin\Rscript.exe"     & goto run )
)

if exist "%ProgramFiles%\R" (
  for /f "delims=" %%i in ('dir /b /ad /o-d "%ProgramFiles%\R\R-*" 2^>nul') do (
    if exist "%ProgramFiles%\R\%%i\bin\x64\Rscript.exe" (
      set "RSCRIPT=%ProgramFiles%\R\%%i\bin\x64\Rscript.exe" & goto run
    )
    if exist "%ProgramFiles%\R\%%i\bin\Rscript.exe" (
      set "RSCRIPT=%ProgramFiles%\R\%%i\bin\Rscript.exe" & goto run
    )
  )
)

call :say no_r "[Error] R was not found. Install R from https://cran.csie.ntu.edu.tw/ and run run.bat again."
pause & exit /b 1

:run
call :say using_r "R: "
echo "%RSCRIPT%"
echo.
call :say checking "Checking packages; the first time installs them (3-10 minutes, keep the internet on). Keep this window open while you use the app; close it to quit."
echo.

set "ROOT=%~dp0."
"%RSCRIPT%" "%~dp0scripts\run_app.R" "%ROOT%"
rem Error handling stays outside parentheses: a folder name with ")" (for example
rem "kitJoin-main (1)") would end a parenthesized block early where %~dp0 is expanded.
if errorlevel 1 goto fail

endlocal
exit /b 0

:no_run_app
call :say no_run_app "[Error] scripts\run_app.R is missing. Unzip the ZIP file again."
pause & exit /b 1

:no_app
call :say no_app "[Error] app.R is missing. Unzip the ZIP file again."
pause & exit /b 1

:fail
echo.
call :say fail_log "[Error] kitJoin did not start. The reason is written in: "
echo "%HERE%kitjoin_log.txt"
call :say fail_report "Paste the content of this file into https://github.com/jiewenTsai/kitJoin/issues"
echo.
pause
exit /b 1

rem Print scripts\msg\<name>.txt (UTF-8), or its English text when the file is missing.
rem A message file without a final line break leaves the cursor on its line (label + path).
:say
if not exist "%HERE%scripts\msg\%~1.txt" goto say_en
type "%HERE%scripts\msg\%~1.txt"
exit /b 0
:say_en
echo %~2
exit /b 0
