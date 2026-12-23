@echo off
chcp 65001 >nul
setlocal EnableExtensions
title BIEN DICH FILE CAI DAT EXE - ELECTRIC TOOLS PRO (INNO SETUP)

set "CUR=%~dp0"
set "ISS=%CUR%ELECTRIC_TOOLS_Setup.iss"
set "ISCC="

for %%P in (
    "%ProgramFiles(x86)%\Inno Setup 6\ISCC.exe"
    "%ProgramFiles%\Inno Setup 6\ISCC.exe"
    "%LOCALAPPDATA%\Programs\Inno Setup 6\ISCC.exe"
    "%ProgramFiles(x86)%\Inno Setup 5\ISCC.exe"
    "%ProgramFiles%\Inno Setup 5\ISCC.exe"
) do (
    if not defined ISCC if exist "%%~P" set "ISCC=%%~P"
)

echo ============================================================================
echo        BIEN DICH BO CAI DAT ELECTRIC_TOOLS_PRO_Setup.exe (INNO SETUP)
echo ============================================================================
echo.

if not exist "C:\ELECTRIC_TOOLS\electric_tools.lsp" (
    echo [LOI] Khong tim thay thu muc nguon C:\ELECTRIC_TOOLS\electric_tools.lsp!
    echo       Hay dam bao bo Lisp da nam o C:\ELECTRIC_TOOLS (hoac sua dong SourceDir trong file .iss).
    echo.
    pause
    exit /b 1
)

if not defined ISCC (
    echo [LOI] May chua cai Inno Setup (khong tim thay ISCC.exe).
    echo       Hay tai va cai Inno Setup 6 mien phi tai: https://jrsoftware.org/isdl.php
    echo       Sau do chay lai file BUILD_EXE.bat nay!
    echo.
    pause
    exit /b 1
)

echo Tim thay Inno Setup Compiler: %ISCC%
echo Dang bien dich: %ISS%
echo.

"%ISCC%" "%ISS%"
if errorlevel 1 (
    echo.
    echo [LOI] Bien dich that bai! Xem chi tiet loi o phia tren.
    pause
    exit /b 1
)

echo.
echo ============================================================================
echo   [THANH CONG] Da tao xong file cai dat .EXE tai:
echo   %CUR%Output\ELECTRIC_TOOLS_PRO_Setup_v1.2.0.exe
echo ============================================================================
if exist "%CUR%Output" explorer "%CUR%Output"
pause
endlocal
