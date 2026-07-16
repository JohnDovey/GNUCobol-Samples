@echo off
REM Launch PEOPLE CRUD with the GnuCOBOL runtime on PATH.
set "GC_HOME=C:\Users\user\GnuCOBOL"
if not exist "%GC_HOME%\bin\libcob-4.dll" (
  echo ERROR: GnuCOBOL runtime not found at "%GC_HOME%\bin\libcob-4.dll"
  echo Install GnuCOBOL or edit GC_HOME in this script.
  pause
  exit /b 1
)

set "PATH=%GC_HOME%\bin;%PATH%"
set "COB_CONFIG_DIR=%GC_HOME%\config"
set "COB_COPY_DIR=%GC_HOME%\copy;%~dp0"
set "COB_LIBRARY_PATH=%GC_HOME%\extras;%~dp0"
set "COB_CFLAGS=-I"%GC_HOME%\include""
set "COB_LDFLAGS=-L"%GC_HOME%\lib""

cd /d "%~dp0"
if not exist "PEOPLE.exe" (
  echo Compiling PEOPLE.exe ...
  cobc -x -free -o PEOPLE.exe PEOPLE.cbl
  if errorlevel 1 (
    echo Compile failed.
    pause
    exit /b 1
  )
)
PEOPLE.exe %*
exit /b %ERRORLEVEL%
