@echo off
REM Launch GCic with the GnuCOBOL runtime on PATH.
REM Double-click this, or run: run-gcic Colors.cbl

set "GC_HOME=C:\Users\user\GnuCOBOL"
if not exist "%GC_HOME%\bin\libcob-4.dll" (
  echo ERROR: GnuCOBOL runtime not found at "%GC_HOME%\bin\libcob-4.dll"
  echo Install GnuCOBOL or edit GC_HOME in this script.
  pause
  exit /b 1
)

call "%GC_HOME%\set_env.cmd" >nul 2>&1
if errorlevel 1 (
  REM Fallback if set_env is picky about being "called already"
  set "PATH=%GC_HOME%\bin;%PATH%"
  set "COB_CONFIG_DIR=%GC_HOME%\config"
  set "COB_COPY_DIR=%GC_HOME%\copy"
  set "COB_LIBRARY_PATH=%GC_HOME%\extras;%~dp0"
  set "COB_CFLAGS=-I"%GC_HOME%\include""
  set "COB_LDFLAGS=-L"%GC_HOME%\lib""
)

cd /d "%~dp0"
if "%~1"=="" (
  GCic.exe
) else (
  GCic.exe %*
)
exit /b %ERRORLEVEL%
