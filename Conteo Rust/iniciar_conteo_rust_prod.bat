@echo off
set CONTEO_ENV=produccion
if exist "D:\ACP\.cargo-target-conteo-rust\release\conteo-rust.exe" (
  copy /Y "D:\ACP\.cargo-target-conteo-rust\release\conteo-rust.exe" "D:\ACP\Conteo Rust\dist-windows\ACP_Conteo_Rust.exe" >nul 2>&1
)
start "" "D:\ACP\Conteo Rust\dist-windows\ACP_Conteo_Rust.exe"
