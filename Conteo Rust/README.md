# ACP Conteo & Auditoría (Rust + Tauri v2)

Plataforma operativa de escritorio en **Rust + Tauri v2** para el control de **Conteo de Fruta (Flores y Fases)**, auditoría de programación semanal, mapa satelital KMZ y consolidación a Excel.

## Lanzadores Windows

- **Entorno TEST**: ejecutar [iniciar_conteo_rust_test.bat](file:///D:/ACP/Conteo%20Rust/iniciar_conteo_rust_test.bat) (`CONTEO_ENV=test`)
- **Entorno PRODUCCIÓN**: ejecutar [iniciar_conteo_rust_prod.bat](file:///D:/ACP/Conteo%20Rust/iniciar_conteo_rust_prod.bat) (`CONTEO_ENV=produccion`)

## Persistencia y Datos

- La aplicación mantiene su propia base local comprimida en `data/*.json.gz` sin modificar ni depender de los `.rds` de Shiny.
- Al consolidar un reporte semanal, actualiza `data/conteo_bd_{test|produccion}.json.gz` y, opcionalmente, vuelca los registros nuevos/actualizados a la hoja `BD` de `Conteo_de_Fruta_test.xlsx` o `Conteo_de_Fruta_2026.xlsx` en la unidad `G:`.
- Para reimportar los `.rds` históricos de `D:\ACP\conteo` hacia `data/*.json.gz`, ejecutar [exportar_bundle_conteo.R](file:///D:/ACP/Conteo%20Rust/scripts/exportar_bundle_conteo.R).

## Compilación Release

```powershell
Set-Location "D:\ACP\Conteo Rust\src-tauri"
cargo build --release
Copy-Item "D:\ACP\.cargo-target-conteo-rust\release\conteo-rust.exe" "D:\ACP\Conteo Rust\dist-windows\ACP_Conteo_Rust.exe" -Force
```
