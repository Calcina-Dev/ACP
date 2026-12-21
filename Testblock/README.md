# Testblock - Auditoría y Corrección de Ciclos de Maduración (R)

Proyecto en R (sin Shiny) para leer, auditar, parsear y corregir el archivo de ciclos de maduración de arándano:

`G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Test block/Maduración/Ciclos de maduración, ACP Arándano 2026.xlsx`

## Escala oficial de estadios fenológicos (`0` a `8`)

Alineada secuencialmente con el flujo de **conteo**:

| `ID Estado Ciclo` | `Descripción Estado Ciclo` |
|---:|---|
| 0 | Boton Floral |
| 1 | Flor |
| 2 | Baya Pequeña |
| 3 | Baya Verde |
| 4 | Baya Fase 01 |
| 5 | Baya Fase 02 |
| 6 | Baya Crema |
| 7 | Baya Madura |
| 8 | Baya Cosechable |

## Columnas derivadas de `Lote`

Para códigos con patrón `B##V##L...` (por ejemplo `B03V01L01`):
- `bloque`: los dos dígitos después de `B` (`"03"`)
- `valvula`: `V` con los dígitos que le siguen (`"V01"`)
- `lote`: `L` y el resto (`"L01"`)
- `lote_formato_valido`: `TRUE` si cumple el patrón, `FALSE` en caso contrario (ej. registros de `Incubadora` / `Inc.*`).

## Reglas de auditoría y corrección

1. **Ajuste previo de escala**: primero se ajustan los IDs de la fuente (`1..9`) a la escala oficial `0..8` (`id_escala = id_orig - 1`).
2. **Auditoría y corrección**:
   - **Coincide (`COINCIDE`)**: ID ajustado y Descripción coinciden con la escala `0..8`.
   - **Solo tiene Descripción (`SIN_ID`)**: se agrega `ID Estado Ciclo` (`0..8`).
   - **Solo tiene ID válido en `0..8` (`SIN_DESCRIPCION`)**: se agrega `Descripción Estado Ciclo`.
   - **Tiene ID y Descripción pero no coinciden (`ERROR_DIGITACION`)**: **no se corrige**; se marca como error de digitación (`es_error_digitacion = TRUE`) y se exporta completo en la hoja `Errores_Digitacion`.
   - **Sin ID ni Descripción / ID fuera de rango sin Descripción**: se marca como no corregible (`es_valido = FALSE`).

## Estructura del proyecto

- `Testblock.Rproj`: Archivo de proyecto RStudio.
- `main.R`: Punto de entrada principal.
- `R/config.R`: Rutas, catálogo oficial `0..8` y normalizador de texto.
- `R/01_carga_y_parseo.R`: Lectura del Excel y extracción de `bloque`, `valvula`, `lote`.
- `R/02_auditoria_y_correccion.R`: Detección de faltantes / no coincidencias y corrección trazable.
- `R/03_exportar_resultados.R`: Generación de `output/auditoria_ciclos_maduracion.xlsx`, `output/ciclos_maduracion_corregido.rds` y `output/ciclos_maduracion_corregido.csv`.
- `R/04_deteccion_outliers.R`: Detección de outliers sobre la data corregida válida por `(bloque, valvula, Variedad, Color)` (con segmentación de ciclos > 30 días), exportando `output/outliers_ciclos_maduracion.xlsx` y `output/ciclos_maduracion_validos_outliers.{rds,csv}`.
- `R/05_graficos_promociones.R`: Generación del PDF `output/comportamiento_promociones.pdf` con 6 gráficos por hoja (3×2 horizontal) mostrando la curva diaria de maduración (mediana, Q1–Q3, rango normal) y los outliers resaltados en rojo.

## Ejecución

Abrir `Testblock.Rproj` en RStudio y ejecutar `source("main.R")`, o desde terminal:

```powershell
& "C:\Users\cmendozac\AppData\Local\Programs\R\R-4.6.1\bin\Rscript.exe" main.R
```
