@echo off
title Analisis de Productividad - Shiny
echo ========================================================
echo   Iniciando Aplicacion: Analisis de Productividad
echo   Diseño Emil Kowalski - Reactivo en Tiempo Real
echo ========================================================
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
