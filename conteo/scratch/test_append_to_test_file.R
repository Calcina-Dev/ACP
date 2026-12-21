library(readxl)
library(dplyr)
library(lubridate)
library(openxlsx)

source("d:/ACP/conteo/programaciones_engine.R")

test_file   <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_test.xlsx"
upload_path <- "d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx"

# Re-run mapping
mapear_reporte_a_bd_acp <- function(df_input) {
  if (is.null(df_input) || nrow(df_input) == 0) return(tibble())
  names(df_input) <- trimws(names(df_input))
  
  col_feval <- names(df_input)[grepl("^fecha.*eval", names(df_input), ignore.case = TRUE)][1]
  col_freg  <- names(df_input)[grepl("^fecha.*reg", names(df_input), ignore.case = TRUE)][1]
  col_fsub  <- names(df_input)[grepl("^fecha.*sub", names(df_input), ignore.case = TRUE)][1]
  col_dni   <- names(df_input)[grepl("^dni", names(df_input), ignore.case = TRUE)][1]
  col_nom   <- names(df_input)[grepl("^nom", names(df_input), ignore.case = TRUE)][1]
  col_mod   <- names(df_input)[grepl("^modul", names(df_input), ignore.case = TRUE)][1]
  col_tur   <- names(df_input)[grepl("^turno", names(df_input), ignore.case = TRUE)][1]
  col_val   <- names(df_input)[grepl("^valv", names(df_input), ignore.case = TRUE)][1]
  col_var   <- names(df_input)[grepl("^varie", names(df_input), ignore.case = TRUE)][1]
  col_pto   <- names(df_input)[grepl("^punto", names(df_input), ignore.case = TRUE)][1]
  col_eval  <- names(df_input)[grepl("^evalua|^labor|tipo.*eval", names(df_input), ignore.case = TRUE) & !grepl("fecha", names(df_input), ignore.case = TRUE)][1]
  
  col_bot   <- names(df_input)[grepl("boton", names(df_input), ignore.case = TRUE)][1]
  col_flo   <- names(df_input)[grepl("^flor(es)?$", names(df_input), ignore.case = TRUE)][1]
  col_bpeq  <- names(df_input)[grepl("peque", names(df_input), ignore.case = TRUE)][1]
  col_bgra  <- names(df_input)[grepl("grande|verde", names(df_input), ignore.case = TRUE)][1]
  col_fase1 <- names(df_input)[grepl("fase.*1|fase1", names(df_input), ignore.case = TRUE)][1]
  col_fase2 <- names(df_input)[grepl("fase.*2|fase2", names(df_input), ignore.case = TRUE)][1]
  col_bcrem <- names(df_input)[grepl("crema", names(df_input), ignore.case = TRUE)][1]
  col_bmad  <- names(df_input)[grepl("madur", names(df_input), ignore.case = TRUE)][1]
  col_bcos  <- names(df_input)[grepl("cosech", names(df_input), ignore.case = TRUE)][1]
  col_yem   <- names(df_input)[grepl("yema", names(df_input), ignore.case = TRUE)][1]
  
  col_prod  <- names(df_input)[grepl("plantas?.*prod", names(df_input), ignore.case = TRUE) & !grepl("no.*prod", names(df_input), ignore.case = TRUE)][1]
  col_noprod<- names(df_input)[grepl("plantas?.*no.*prod", names(df_input), ignore.case = TRUE)][1]
  col_mues  <- names(df_input)[grepl("muestra", names(df_input), ignore.case = TRUE)][1]
  col_obs   <- names(df_input)[grepl("observa", names(df_input), ignore.case = TRUE)][1]
  
  feval_raw <- if (!is.na(col_feval)) df_input[[col_feval]] else character(nrow(df_input))
  feval_d   <- extraer_solo_fecha(feval_raw)
  anio_num  <- suppressWarnings(as.numeric(format(feval_d, "%Y")))
  anio_num[is.na(anio_num)] <- 2026
  
  sem_num   <- suppressWarnings(as.integer(lubridate::isoweek(feval_d)))
  semana_txt <- paste0("Sem ", sem_num)
  
  dias_map  <- c("domingo", "lunes", "martes", "miércoles", "jueves", "viernes", "sábado")
  dia_idx   <- suppressWarnings(lubridate::wday(feval_d, week_start = 7))
  dia_txt   <- ifelse(is.na(dia_idx), "", dias_map[dia_idx])
  
  f_eval_str <- if (!is.na(col_feval)) as.character(df_input[[col_feval]]) else as.character(format(feval_d, "%d/%m/%Y"))
  f_reg_str  <- if (!is.na(col_freg)) as.character(df_input[[col_freg]]) else f_eval_str
  f_sub_str  <- if (!is.na(col_fsub)) as.character(df_input[[col_fsub]]) else f_eval_str
  
  dni_num   <- if (!is.na(col_dni)) suppressWarnings(as.numeric(gsub("\\D+", "", as.character(df_input[[col_dni]])))) else rep(NA_real_, nrow(df_input))
  nom_str   <- if (!is.na(col_nom)) trimws(as.character(df_input[[col_nom]])) else rep("", nrow(df_input))
  
  mod_raw   <- if (!is.na(col_mod)) df_input[[col_mod]] else rep("", nrow(df_input))
  tur_raw   <- if (!is.na(col_tur)) df_input[[col_tur]] else rep(1, nrow(df_input))
  mod_num   <- suppressWarnings(as.numeric(normalizar_modulo_acp(mod_raw, tur_raw, es_camp_2026 = TRUE)))
  tur_num   <- if (!is.na(col_tur)) suppressWarnings(as.numeric(df_input[[col_tur]])) else rep(NA_real_, nrow(df_input))
  val_num   <- if (!is.na(col_val)) suppressWarnings(as.numeric(df_input[[col_val]])) else rep(NA_real_, nrow(df_input))
  var_str   <- if (!is.na(col_var)) toupper(trimws(as.character(df_input[[col_var]]))) else rep("", nrow(df_input))
  pto_num   <- if (!is.na(col_pto)) suppressWarnings(as.numeric(df_input[[col_pto]])) else rep(1, nrow(df_input))
  
  eval_raw  <- if (!is.na(col_eval)) tolower(trimws(as.character(df_input[[col_eval]]))) else rep("", nrow(df_input))
  eval_str  <- dplyr::case_when(
    grepl("fases", eval_raw)  ~ "Conteo de Fases",
    grepl("flores", eval_raw) ~ "Conteo de Flores",
    TRUE ~ trimws(as.character(df_input[[col_eval]]))
  )
  
  num_val <- function(col_n) {
    if (!is.na(col_n) && col_n %in% names(df_input)) {
      v <- suppressWarnings(as.numeric(df_input[[col_n]]))
      v[is.na(v)] <- 0
      v
    } else {
      rep(0, nrow(df_input))
    }
  }
  
  v_bot   <- num_val(col_bot)
  v_flo   <- num_val(col_flo)
  v_bpeq  <- num_val(col_bpeq)
  v_bgra  <- num_val(col_bgra)
  v_fase1 <- num_val(col_fase1)
  v_fase2 <- num_val(col_fase2)
  v_bcrem <- num_val(col_bcrem)
  v_bmad  <- num_val(col_bmad)
  v_bcos  <- num_val(col_bcos)
  v_yem   <- num_val(col_yem)
  v_prod  <- num_val(col_prod)
  v_noprod<- num_val(col_noprod)
  v_mues  <- num_val(col_mues)
  
  v_obs   <- if (!is.na(col_obs)) as.character(df_input[[col_obs]]) else rep(NA_character_, nrow(df_input))
  
  tot_organos <- v_bot + v_flo + v_bpeq + v_bgra + v_fase1 + v_fase2 + v_bcrem + v_bmad + v_bcos + v_yem
  tot_plantas <- v_prod + v_noprod
  
  mflores_str <- dplyr::if_else(grepl("flores", eval_str, ignore.case = TRUE), as.character(v_mues), "0")
  mfases_str  <- dplyr::if_else(grepl("fases", eval_str, ignore.case = TRUE), as.character(v_mues), "0")
  
  concat_str  <- paste0(mod_num, tur_num, val_num, var_str)
  estado_str  <- "Cerrado"
  
  df_bd_mapped <- tibble(
    `Año`                   = anio_num,
    `Semana`                = semana_txt,
    `Dia`                   = dia_txt,
    `Fecha`                 = as.POSIXct(feval_d),
    `Evaluación Fecha`      = f_reg_str,
    `Fecha Subida`          = f_sub_str,
    `DNI`                   = dni_num,
    `Nombres`               = nom_str,
    `Modulo`                = mod_num,
    `Turno`                 = tur_num,
    `Valvula`               = val_num,
    `VARIEDAD`              = var_str,
    `Punto`                 = pto_num,
    `Tipo de Evaluación`    = eval_str,
    `Botones Florales`      = v_bot,
    `Flores`                = v_flo,
    `Bayas Pequeñas`        = v_bpeq,
    `Bayas Grandes Verdes`  = v_bgra,
    `Fase 1`                = v_fase1,
    `Fase 2`                = v_fase2,
    `Bayas Cremas`          = v_bcrem,
    `Bayas Maduras`         = v_bmad,
    `Bayas Cosechables`     = v_bcos,
    `Yemas Hinchadas`       = v_yem,
    `Plantas Productivas`   = v_prod,
    `Plantas No Productivas`= v_noprod,
    `Muestra`               = v_mues,
    `Observación`           = v_obs,
    `TOTAL ORGANOS`         = tot_organos,
    `Total plantas`         = tot_plantas,
    `MFLORES`               = mflores_str,
    `MFASES`                = mfases_str,
    `CONCATENAR`            = concat_str,
    `ESTADO`                = estado_str
  )
  
  df_bd_mapped %>% filter(`Tipo de Evaluación` %in% c("Conteo de Flores", "Conteo de Fases"))
}

df_sub_raw <- read_excel(upload_path, skip = 1)
df_mapped <- mapear_reporte_a_bd_acp(df_sub_raw)

df_hist <- readRDS(RUTA_CONTEO_CACHE_RDS)
f_str <- as.character(as.Date(df_mapped$Fecha))
keys_new <- paste(f_str, df_mapped$Modulo, df_mapped$Turno, df_mapped$Valvula, df_mapped$Punto, toupper(trimws(df_mapped$`Tipo de Evaluación`)), sep = "___")

f_hist_str <- as.character(as.Date(extraer_solo_fecha(df_hist$`Fecha de Evaluación`)))
keys_hist <- paste(f_hist_str, df_hist$Modulo, df_hist$Turno, df_hist$Valvula, df_hist$Punto, toupper(trimws(df_hist$Evaluación)), sep = "___")
keys_hist_set <- unique(keys_hist)

df_nuevas <- df_mapped[!(keys_new %in% keys_hist_set), ]
cat("Nuevas filas a escribir:", nrow(df_nuevas), "\n")

# Probar openxlsx append
cat("Cargando workbook test...\n")
wb <- loadWorkbook(test_file)
ws_idx <- which(wb$sheet_names == "BD")
max_r <- max(wb$worksheets[[ws_idx]]$sheet_data$rows)
cat("Fila actual máxima en BD:", max_r, "\n")

cat("Escribiendo", nrow(df_nuevas), "filas a partir de la fila", max_r + 1, "...\n")
writeData(wb, sheet = "BD", x = df_nuevas, startRow = max_r + 1, colNames = FALSE)

cat("Guardando workbook...\n")
t0 <- Sys.time()
saveWorkbook(wb, test_file, overwrite = TRUE)
cat("Guardado completado en:", round(difftime(Sys.time(), t0, units = "secs"), 2), "segundos\n")

# Verificar que las filas se añadieron correctamente
wb_check <- loadWorkbook(test_file)
max_r_new <- max(wb_check$worksheets[[ws_idx]]$sheet_data$rows)
cat("Nueva fila máxima en BD tras anexar:", max_r_new, "\n")
cat("Diferencia:", max_r_new - max_r, "filas agregadas.\n")
