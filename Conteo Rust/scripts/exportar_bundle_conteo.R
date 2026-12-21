# ==============================================================================
# EXPORTAR BUNDLE INICIAL CONTEO (.rds -> .json.gz para Conteo Rust)
# Uso: Rscript "D:\ACP\Conteo Rust\scripts\exportar_bundle_conteo.R"
# ==============================================================================

suppressPackageStartupMessages({
  library(jsonlite)
})

SRC_DIR <- "D:/ACP/conteo"
OUT_DIR <- "D:/ACP/Conteo Rust/data"
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

write_json_gz <- function(obj, out_path) {
  con <- gzfile(out_path, open = "wb")
  on.exit(close(con), add = TRUE)
  txt <- jsonlite::toJSON(obj, auto_unbox = TRUE, na = "null", digits = 6)
  writeBin(charToRaw(enc2utf8(as.character(txt))), con)
  sz <- file.info(out_path)$size
  cat(sprintf("[OK] %s (%.2f MB)\n", basename(out_path), sz / (1024 * 1024)))
}

normalizar_df_bd <- function(df) {
  if (is.null(df) || !is.data.frame(df)) return(data.frame())
  # Convertir POSIXct / Date a ISO YYYY-MM-DD
  for (col in names(df)) {
    v <- df[[col]]
    if (inherits(v, "POSIXt")) {
      df[[col]] <- ifelse(is.na(v), NA_character_, format(v, "%Y-%m-%d"))
    } else if (inherits(v, "Date")) {
      df[[col]] <- ifelse(is.na(v), NA_character_, format(v, "%Y-%m-%d"))
    } else if (is.numeric(v)) {
      v[!is.finite(v)] <- NA_real_
      df[[col]] <- v
    }
  }
  df
}

# 1. Conteo BD Test
p_test <- file.path(SRC_DIR, "conteo_bd_test.rds")
if (file.exists(p_test)) {
  df_test <- normalizar_df_bd(readRDS(p_test))
  cat(sprintf("conteo_bd_test: %d filas x %d cols\n", nrow(df_test), ncol(df_test)))
  write_json_gz(df_test, file.path(OUT_DIR, "conteo_bd_test.json.gz"))
}

# 2. Conteo BD Produccion
p_prod <- file.path(SRC_DIR, "conteo_bd_produccion.rds")
if (file.exists(p_prod)) {
  df_prod <- normalizar_df_bd(readRDS(p_prod))
  cat(sprintf("conteo_bd_produccion: %d filas x %d cols\n", nrow(df_prod), ncol(df_prod)))
  write_json_gz(df_prod, file.path(OUT_DIR, "conteo_bd_produccion.json.gz"))
}

# 3. Programaciones Consolidadas
p_prog <- file.path(SRC_DIR, "programaciones_consolidadas.rds")
if (file.exists(p_prog)) {
  prog <- readRDS(p_prog)
  prog$data <- normalizar_df_bd(prog$data)
  prog$metadatos <- normalizar_df_bd(prog$metadatos)
  cat(sprintf("programaciones_consolidadas: %d filas\n", nrow(prog$data)))
  write_json_gz(prog, file.path(OUT_DIR, "programaciones_consolidadas.json.gz"))
}

# 4. Registro de Errores (Test y Produccion)
for (env_nm in c("test", "produccion")) {
  p_err <- file.path(SRC_DIR, sprintf("registro_errores_%s.rds", env_nm))
  if (file.exists(p_err)) {
    df_err <- normalizar_df_bd(readRDS(p_err))
    cat(sprintf("registro_errores_%s: %d filas\n", env_nm, nrow(df_err)))
    write_json_gz(df_err, file.path(OUT_DIR, sprintf("registro_errores_%s.json.gz", env_nm)))
  }
}

# 5. Catalogo Valvulas Normalizadas (para Mapa KMZ)
p_valv <- file.path(SRC_DIR, "valvulas_normalizadas.rds")
if (file.exists(p_valv)) {
  df_valv <- normalizar_df_bd(readRDS(p_valv))
  cat(sprintf("valvulas_normalizadas: %d filas\n", nrow(df_valv)))
  write_json_gz(df_valv, file.path(OUT_DIR, "valvulas_normalizadas.json.gz"))
}

cat("=== EXPORTACION COMPLETA ===\n")
