source("d:/ACP/conteo/programaciones_engine.R")

obtener_master_dni_test <- function() {
  archivos_candidatos <- c(
    RUTA_ONEDRIVE_LOCAL,
    file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 46.xlsx"),
    file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 45.xlsx"),
    file.path(DIR_HISTORICO_PROG, "PROGRAMACIONES SEM 44.xlsx")
  )
  dni_lista <- list()
  for (f in archivos_candidatos) {
    if (file.exists(f)) {
      tryCatch({
        shs <- readxl::excel_sheets(f)
        if ("DNI" %in% shs) {
          df_raw <- suppressMessages(readxl::read_excel(f, sheet = "DNI"))
          if (ncol(df_raw) >= 2) {
            nms_lower <- tolower(names(df_raw))
            col_d <- which(grepl("^dni", nms_lower))[1]
            if (is.na(col_d)) col_d <- 1
            col_n <- which(grepl("evalua|nombre|personal|trabajador", nms_lower))[1]
            if (is.na(col_n)) col_n <- 2
            col_eq <- which(grepl("^equipo", nms_lower))[1]
            col_cg <- which(grepl("cargo", nms_lower))[1]
            col_md <- which(grepl("m[oó]dulo", nms_lower))[1]
            
            d_vals <- trimws(as.character(as.integer(suppressWarnings(as.numeric(df_raw[[col_d]])))))
            d_orig <- trimws(as.character(df_raw[[col_d]]))
            d_clean <- dplyr::if_else(!is.na(d_vals) & nzchar(d_vals), d_vals, d_orig)
            
            n_vals <- trimws(as.character(df_raw[[col_n]]))
            
            eq_vals <- if (!is.na(col_eq)) trimws(as.character(df_raw[[col_eq]])) else "No"
            tiene_eq <- grepl("^s[ií]", tolower(eq_vals))
            
            cargo_vals <- if (!is.na(col_cg)) trimws(as.character(df_raw[[col_cg]])) else "Evaluador"
            mod_vals   <- if (!is.na(col_md)) trimws(as.character(df_raw[[col_md]])) else ""
            
            df_clean <- tibble(
              DNI = d_clean,
              Nombre_Completo = n_vals,
              Cargo = cargo_vals,
              Modulo_Asignado = mod_vals,
              Equipo = dplyr::if_else(tiene_eq, "Si", "No"),
              Tiene_Equipo = tiene_eq
            ) %>%
              filter(!is.na(DNI) & nzchar(DNI) & !is.na(Nombre_Completo) & nzchar(Nombre_Completo))
            
            dni_lista[[length(dni_lista) + 1]] <- df_clean
          }
        }
      }, error = function(e) NULL)
    }
  }
  if (length(dni_lista) > 0) {
    bind_rows(dni_lista) %>% distinct(DNI, .keep_all = TRUE)
  } else {
    tibble(DNI = character(0), Nombre_Completo = character(0), Cargo = character(0), Modulo_Asignado = character(0), Equipo = character(0), Tiene_Equipo = logical(0))
  }
}

m_dni <- obtener_master_dni_test()
cat("Master DNI total rows:", nrow(m_dni), "\n")
print(head(m_dni, 10))
print(table(m_dni$Tiene_Equipo))
