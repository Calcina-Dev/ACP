# ==============================================================================
# DESPLEGAR PROYECTO CONTEO & AUDITORÍA EN SHINYAPPS.IO (BUNDLE LIMPIO)
# Excluye scratch/, excels de prueba, backups y scripts legacy
# ==============================================================================
library(rsconnect)

app_dir <- "d:/ACP/conteo"

archivos_deploy <- c(
  "app.R",
  "programaciones_engine.R",
  "programaciones_consolidadas.rds",
  "conteo_bd_test.rds",
  "registro_errores_test.rds",
  "conteo_bd_produccion.rds",
  "registro_errores_produccion.rds",
  "www/app.js",
  "www/styles.css",
  "www/html2canvas.min.js",
  "www/logo_cerro_prieto.png",
  "www/maplibre-gl.js",
  "www/maplibre-gl.css",
  "www/mapa_conteo_kmz.js",
  "www/kmz_wgs84.geojson",
  "www/kmz_modulos.geojson",
  "www/kmz_modulos_labels.geojson"
)

faltantes <- archivos_deploy[!file.exists(file.path(app_dir, archivos_deploy))]
if (length(faltantes) > 0) {
  stop("Faltan archivos requeridos para el deploy: ", paste(faltantes, collapse = ", "))
}

cat("Desplegando Conteo & Auditoría en shinyapps.io (", length(archivos_deploy), " archivos)...\n", sep = "")
rsconnect::deployApp(
  appDir      = app_dir,
  appFiles    = archivos_deploy,
  appName     = "conteo-auditoria-acp",
  forceUpdate = TRUE
)
