library(dplyr)
library(readxl)

source("d:/ACP/conteo/programaciones_engine.R")

identificar_duplicados_evaluacion <- function(df, tipo_eval = NULL) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  
  col_lab   <- names(df)[grepl("^tipo.*eval|^evalua", names(df), ignore.case = TRUE) & !grepl("fecha", names(df), ignore.case = TRUE)][1]
  if (!is.null(tipo_eval) && !is.na(col_lab)) {
    df <- df[grepl(tipo_eval, df[[col_lab]], ignore.case = TRUE), , drop = FALSE]
  }
  if (nrow(df) == 0) return(tibble())
  
  col_feval <- if ("Fecha" %in% names(df)) "Fecha" else names(df)[grepl("fecha.*eval|evalua.*fecha|^fecha", names(df), ignore.case = TRUE)][1]
  col_mod   <- names(df)[grepl("^modul", names(df), ignore.case = TRUE)][1]
  col_tur   <- names(df)[grepl("^turno", names(df), ignore.case = TRUE)][1]
  col_val   <- names(df)[grepl("^valv", names(df), ignore.case = TRUE)][1]
  col_pto   <- names(df)[grepl("^punto", names(df), ignore.case = TRUE)][1]
  
  f_str <- as.character(as.Date(extraer_solo_fecha(df[[col_feval]])))
  
  df_temp <- df %>%
    mutate(
      .f_clean = f_str,
      .mod_clean = as.character(.data[[col_mod]]),
      .tur_clean = as.character(.data[[col_tur]]),
      .val_clean = as.character(.data[[col_val]]),
      .pto_clean = as.character(.data[[col_pto]]),
      .lab_clean = as.character(.data[[col_lab]])
    )
  
  dups <- df_temp %>%
    group_by(.f_clean, .mod_clean, .tur_clean, .val_clean, .pto_clean, .lab_clean) %>%
    filter(n() > 1) %>%
    mutate(
      `Repeticiones` = n(),
      `Tipo de Inconsistencia` = paste0("Evaluado ", n(), " veces en la misma fecha")
    ) %>%
    ungroup() %>%
    select(-starts_with(".f_clean"), -starts_with(".mod_clean"), -starts_with(".tur_clean"),
           -starts_with(".val_clean"), -starts_with(".pto_clean"), -starts_with(".lab_clean")) %>%
    arrange(desc(`Repeticiones`), `Fecha`, Modulo, Turno, Valvula, Punto)
  
  dups
}

identificar_errores_digitacion <- function(df, tipo_eval = NULL) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  
  col_lab <- names(df)[grepl("^tipo.*eval|^evalua", names(df), ignore.case = TRUE) & !grepl("fecha", names(df), ignore.case = TRUE)][1]
  if (!is.null(tipo_eval) && !is.na(col_lab)) {
    df <- df[grepl(tipo_eval, df[[col_lab]], ignore.case = TRUE), , drop = FALSE]
  }
  if (nrow(df) == 0) return(tibble())
  
  es_flores <- if (!is.na(col_lab)) any(grepl("flores", df[[col_lab]], ignore.case = TRUE)) else FALSE
  
  col_tot_org <- names(df)[grepl("^total.*organ", names(df), ignore.case = TRUE)][1]
  col_muestra <- names(df)[grepl("^muestra", names(df), ignore.case = TRUE)][1]
  col_dni     <- names(df)[grepl("^dni", names(df), ignore.case = TRUE)][1]
  col_pl_tot  <- names(df)[grepl("^total.*planta", names(df), ignore.case = TRUE)][1]
  
  dni_raw <- if (!is.na(col_dni)) as.character(df[[col_dni]]) else rep("", nrow(df))
  dni_invalido <- is.na(dni_raw) | nchar(gsub("\\D+", "", dni_raw)) != 8
  
  tot_org <- if (!is.na(col_tot_org)) suppressWarnings(as.numeric(df[[col_tot_org]])) else rep(0, nrow(df))
  tot_org[is.na(tot_org)] <- 0
  
  muestra_num <- if (!is.na(col_muestra)) suppressWarnings(as.numeric(df[[col_muestra]])) else rep(0, nrow(df))
  muestra_invalida <- is.na(muestra_num) | muestra_num <= 0
  
  outlier_organos <- if (es_flores) (tot_org > 800) else (tot_org > 2500)
  
  plantas_tot <- if (!is.na(col_pl_tot)) suppressWarnings(as.numeric(df[[col_pl_tot]])) else rep(NA_real_, nrow(df))
  plantas_cero <- if (!es_flores && any(!is.na(plantas_tot))) (!is.na(plantas_tot) & plantas_tot == 0) else rep(FALSE, nrow(df))
  
  organos_cero <- (tot_org == 0)
  
  df_flags <- df %>%
    mutate(
      .dni_inv = dni_invalido,
      .mues_inv = muestra_invalida,
      .outlier = outlier_organos,
      .plant_cero = plantas_cero,
      .org_cero = organos_cero,
      .tot_val = tot_org
    ) %>%
    filter(.dni_inv | .mues_inv | .outlier | .plant_cero | .org_cero) %>%
    mutate(
      `Tipo de Error` = case_when(
        .dni_inv ~ "DNI con longitud inválida (≠ 8 dígitos)",
        .mues_inv ~ "Muestra inválida (<= 0 o vacía)",
        .outlier ~ paste0("Valor atípico extremo (TOTAL ÓRGANOS = ", .tot_val, ")"),
        .plant_cero ~ "Total de plantas en 0 (Inconsistencia de planta)",
        .org_cero ~ "Sin órganos registrados (TOTAL ÓRGANOS = 0)",
        TRUE ~ "Inconsistencia de digitación"
      ),
      `Severidad` = case_when(
        .outlier | .plant_cero ~ "Alta",
        .dni_inv ~ "Media",
        TRUE ~ "Baja"
      )
    ) %>%
    select(-starts_with("."))
  
  df_flags
}

df_up <- read_excel("d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx", skip = 1)
df_up_mapped <- mapear_reporte_a_bd_acp(df_up)

cat("=== CONTEO DE FLORES ===\n")
dups_flo <- identificar_duplicados_evaluacion(df_up_mapped, "Flores")
cat("Duplicados Flores:", nrow(dups_flo), "\n")
err_flo <- identificar_errores_digitacion(df_up_mapped, "Flores")
cat("Errores Digitación Flores:", nrow(err_flo), "\n")
if (nrow(err_flo) > 0) print(table(err_flo$`Tipo de Error`))

cat("\n=== CONTEO DE FASES ===\n")
dups_fas <- identificar_duplicados_evaluacion(df_up_mapped, "Fases")
cat("Duplicados Fases:", nrow(dups_fas), "\n")
err_fas <- identificar_errores_digitacion(df_up_mapped, "Fases")
cat("Errores Digitación Fases:", nrow(err_fas), "\n")
if (nrow(err_fas) > 0) print(table(err_fas$`Tipo de Error`))
