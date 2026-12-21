@echo off
if exist "D:\ACP\.cargo-target-dashboard-rust\release\dashboard-rust.exe" (
  copy /Y "D:\ACP\.cargo-target-dashboard-rust\release\dashboard-rust.exe" "d:\ACP\Dashboard Rust\dist-windows\ACP_Dashboard_Rust.exe" >nul 2>&1
)
start "" "d:\ACP\Dashboard Rust\dist-windows\ACP_Dashboard_Rust.exe"
