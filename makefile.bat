@echo off
setlocal EnableDelayedExpansion
cd /d "%~dp0"

rem Uso: makefile build | run | clean
rem   build  monta a ROM (wandquest.nes) e o arquivo de labels (wandquest.lbl)
rem   run    abre a ROM no FCEUX
rem   clean  apaga os arquivos gerados pelo build
rem
rem O cc65 (ca65/ld65) e o FCEUX vêm do PATH; se não estiverem lá, usa as
rem cópias em toolchain\cc65\bin e toolchain\fceux.

where ca65 >nul 2>nul
if errorlevel 1 if exist "%~dp0toolchain\cc65\bin\ca65.exe" set "PATH=%~dp0toolchain\cc65\bin;%PATH%"
set "FCEUX=qfceux"
where qfceux >nul 2>nul
if errorlevel 1 if exist "%~dp0toolchain\fceux\fceux64.exe" (
    set "FCEUX=%~dp0toolchain\fceux\fceux64.exe"
)

if "%1" == "build" (
    call :build
    exit /b !errorlevel!
) else if "%1" == "clean" (
    echo Cleaning files...
    del /Q *.o *.nes *.lbl *.map 2>nul
    echo Files clean.
) else if "%1" == "run" (
    echo Execution emulate...
    "%FCEUX%" wandquest.nes
) else (
    echo Unknown command. Try to use "build", "clean" or "run".
)
exit /b 0

:build
echo Building the project...
where ca65 >nul 2>nul
if errorlevel 1 (
    echo ca65 nao encontrado: instale o cc65 ^(https://cc65.github.io^) ou coloque-o em toolchain\cc65\bin
    exit /b 1
)
ca65 -g --bin-include-dir src wandquest.asm -o wandquest.o
if errorlevel 1 (
    echo Error on assembling the project.
    exit /b 1
)
ld65 -C nes.cfg wandquest.o -o wandquest.nes -Ln wandquest.lbl
if errorlevel 1 (
    echo Error on linking the project.
    exit /b 1
)
echo Build done.
exit /b 0
