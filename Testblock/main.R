# ==============================================================================
# main.R - Proyecto Testblock (R puro, sin Shiny)
# Ejecuta lectura, parseo de bloque/valvula/lote, auditoría y corrección 0..8
# ==============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(stringr)
  library(readr)
  library(writexl)
  library(ggplot2)
  library(scales)
})

source("R/config.R", encoding = "UTF-8")
source("R/01_carga_y_parseo.R", encoding = "UTF-8")
source("R/02_auditoria_y_correccion.R", encoding = "UTF-8")
source("R/03_exportar_resultados.R", encoding = "UTF-8")
source("R/04_deteccion_outliers.R", encoding = "UTF-8")
source("R/05_graficos_promociones.R", encoding = "UTF-8")

# 1. Cargar datos y generar columnas bloque, valvula, lote
datos_crudos <- cargar_y_parsear_datos()

# 2. Ajustar IDs a escala 0..8, corregir Color 3/4, auditar y completar faltantes
resultado <- auditar_y_corregir_estados(datos_crudos)

# 3. Imprimir resúmenes de auditoría en consola
cat("\n================ RESUMEN DE AUDITORÍA ================\n")
print(resultado$resumen_auditoria, n = 50)

cat("\n================ RESUMEN FINAL ESTADIOS VÁLIDOS (0..8) ================\n")
print(resultado$resumen_final_estadios, n = 20)

cat("\n================ CORRECCIÓN DE COLORES ================\n")
print(
  resultado$datos %>%
    dplyr::filter(color_corregido) %>%
    dplyr::count(color_orig, Color, name = "filas")
)

# 4. Exportar resultados de auditoría y base corregida
exportar_resultados(resultado)

# 5. Retrocesos por órgano + detección de outliers en la nube (bloque, valvula, Variedad, Color)
res_outliers <- detectar_outliers(resultado$datos)

cat("\n================ RESUMEN DE RETROCESOS Y OUTLIERS ================\n")
print(res_outliers$resumen_anomalias, n = 20)

cat("\n================ RETROCESOS DE ÓRGANO POR FUENTE ================\n")
print(res_outliers$resumen_retrocesos_fuente, n = 20)

cat("\n================ TOP 15 GRUPOS CON MÁS ANOMALÍAS ================\n")
print(res_outliers$resumen_por_grupo %>% dplyr::slice_head(n = 15), width = 160)

# 6. Exportar reporte de outliers
exportar_outliers(res_outliers)

# 7. Exportar Excel final limpio con el mismo formato original (solo datos correctos)
exportar_excel_final_limpio(res_outliers)

# 8. Generar PDF con gráficos de auditoría (nube + retrocesos + outliers) y PDF solo datos limpios (6 por hoja)
generar_pdf_promociones(
  res_outliers,
  nombre_pdf = "comportamiento_promociones.pdf",
  graficos_por_hoja = 6L,
  min_fechas = 2L,
  solo_limpios = FALSE
)

generar_pdf_promociones(
  res_outliers,
  nombre_pdf = "comportamiento_promociones_LIMPIO.pdf",
  graficos_por_hoja = 6L,
  min_fechas = 2L,
  solo_limpios = TRUE
)
