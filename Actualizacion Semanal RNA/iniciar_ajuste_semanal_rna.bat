@echo off
title Control Semanal de Cosecha - Modelo RNA (ACP)
color 0A
echo ==============================================================================
echo   AGRICOLA CERRO PRIETO (ACP) - CONTROL SEMANAL DE COSECHA (MODELO RNA)
echo ==============================================================================
echo.
echo Iniciando aplicacion R Shiny en puerto 4242...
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

"%RSCRIPT_EXE%" "%~dp0run_app.R"

pause
