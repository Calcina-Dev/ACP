@echo off
if exist "D:\ACP\.cargo-target-ajuste-semanal-rust\release\ajuste-semanal-rust.exe" (
  copy /Y "D:\ACP\.cargo-target-ajuste-semanal-rust\release\ajuste-semanal-rust.exe" "D:\ACP\Ajuste Semanal Rust\dist-windows\ACP_Ajuste_Semanal_Rust.exe" >nul 2>&1
)
start "" "D:\ACP\Ajuste Semanal Rust\dist-windows\ACP_Ajuste_Semanal_Rust.exe"
