@echo off
title Sistema Gerencial de Control y Seguimiento de Proyectos - ACP
echo =====================================================================
echo  Iniciando Aplicacion Shiny: Control y Seguimiento de Proyectos ACP
echo  Lineamientos de diseno: macOS / iOS Human Interface Guidelines
echo =====================================================================
echo.
set "RSCRIPT_EXE="
for /d %%D in ("%LOCALAPPDATA%\Programs\R\R-*") do (
    if exist "%%D\bin\x64\Rscript.exe" set "RSCRIPT_EXE=%%D\bin\x64\Rscript.exe"
    if not defined RSCRIPT_EXE if exist "%%D\bin\Rscript.exe" set "RSCRIPT_EXE=%%D\bin\Rscript.exe"
)
if not defined RSCRIPT_EXE (
    for /d %%D in ("C:\Program Files\R\R-*") do (
        if exist "%%D\bin\x64\Rscript.exe" set "RSCRIPT_EXE=%%D\bin\x64\Rscript.exe"
        if not defined RSCRIPT_EXE if exist "%%D\bin\Rscript.exe" set "RSCRIPT_EXE=%%D\bin\Rscript.exe"
    )
)
if not defined RSCRIPT_EXE set "RSCRIPT_EXE=Rscript.exe"

cd /d "%~dp0"
"%RSCRIPT_EXE%" -e "shiny::runApp('.', launch.browser = TRUE)"
pause
