# ==============================================================================
# DESPLEGAR DASHBOARD GENERAL EN SHINYAPPS.IO (BUNDLE LIMPIO)
# En la nube descarga MASTER_datos_arandano_2026.RData por Google Drive ID
# ==============================================================================
library(rsconnect)

app_dir <- "d:/ACP/Dashboard General"

archivos_deploy <- c(
  "app.R",
  "R/utils_normalizacion.R",
  "R/kmz_engine.R",
  "R/data_loader.R",
  "data/kmz_compilado.rds",
  "www/styles.css",
  "www/logo_cerro_prieto.png",
  "www/maplibre-gl.js",
  "www/maplibre-gl.css",
  "www/acp_maplibre.js",
  "www/kmz_wgs84.geojson",
  "www/kmz_modulos.geojson",
  "www/kmz_modulos_labels.geojson",
  "www/kmz_geometria.json",
  "www/html2canvas.min.js",
  "www/exportar_resumenes.js"
)

faltantes <- archivos_deploy[!file.exists(file.path(app_dir, archivos_deploy))]
if (length(faltantes) > 0) {
  stop("Faltan archivos requeridos para el deploy: ", paste(faltantes, collapse = ", "))
}

cat("Desplegando Dashboard General en shinyapps.io (", length(archivos_deploy), " archivos)...\n", sep = "")
rsconnect::deployApp(
  appDir      = app_dir,
  appFiles    = archivos_deploy,
  appName     = "dashboard-gerencial-acp",
  forceUpdate = TRUE
)
