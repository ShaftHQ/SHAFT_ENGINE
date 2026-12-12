@echo off
REM SHAFT Agent Hook Fast-Path Launcher for Windows (<150ms, Store 9009 safe)
REM Probes `py -3` BEFORE `python3`/`python` and skips 0-byte WindowsApps stubs.
setlocal EnableExtensions

for %%I in ("%~dp0..\..") do set "REPO_ROOT=%%~fI"
if defined PYTHONPATH (
    set "PYTHONPATH=%REPO_ROOT%;%PYTHONPATH%"
) else (
    set "PYTHONPATH=%REPO_ROOT%"
)

if defined SHAFT_HOOK_PYTHON (
    call :try_candidate "%SHAFT_HOOK_PYTHON%"
    if not errorlevel 1 goto :run_selected
)

where py >nul 2>nul
if not errorlevel 1 (
    py -3 -S -c "import sys; raise SystemExit(0 if sys.version_info >= (3, 9) else 1)" >nul 2>nul
    if not errorlevel 1 goto :run_py_launcher
)

set "SELECTED_PY="
for %%N in (python3.exe python.exe) do (
    for /f "delims=" %%P in ('where %%N 2^>nul') do (
        if not defined SELECTED_PY (
            call :try_candidate "%%~fP"
        )
    )
)

if defined SELECTED_PY goto :run_selected

echo {"decision":"block","reason":"Python 3.9+ required for SHAFT agent guard (install Python 3 or py -3 launcher)."}
exit /b 2

:run_py_launcher
py -3 -S -m scripts.agents.guard %*
exit /b %ERRORLEVEL%

:run_selected
"%SELECTED_PY%" -S -m scripts.agents.guard %*
exit /b %ERRORLEVEL%

:try_candidate
if "%~1"=="" exit /b 1
if not exist "%~1" exit /b 1
echo "%~1" | findstr /i "\\WindowsApps\\ /WindowsApps/" >nul 2>nul
if not errorlevel 1 exit /b 1
for %%F in ("%~1") do (
    if "%%~zF"=="0" exit /b 1
)
"%~1" -S -c "import sys; raise SystemExit(0 if sys.version_info >= (3, 9) else 1)" >nul 2>nul
if errorlevel 1 exit /b 1
set "SELECTED_PY=%~1"
exit /b 0
