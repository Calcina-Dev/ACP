# ==============================================================================
# Launcher for Conteo de Fruta (Shiny App)
# Agrícola Cerro Prieto • Lineamientos Emil Kowalski
# ==============================================================================

library(shiny)

cat("\n========================================================\n")
cat("  PROYECTO: CONTEO DE FRUTA (Shiny)\n")
cat("  Lineamientos Emil Kowalski • Carga Lateral & Loaders\n")
cat("========================================================\n\n")

runApp(
  appDir = "d:/ACP/conteo",
  port = 7868,
  host = "127.0.0.1",
  launch.browser = TRUE
)
