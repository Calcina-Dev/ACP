source("d:/ACP/conteo/programaciones_engine.R")
excel_onedrive <- "d:/ACP/conteo/PROGRAMACIONES_SEMANA_ACTUAL.xlsx"
df_dni_universe <- readxl::read_excel(excel_onedrive, sheet = "DNI") %>%
  mutate(
    DNI_str = trimws(as.character(as.integer(DNI))),
    Tiene_Equipo = grepl("^s[ií]", trimws(tolower(as.character(EQUIPO)))),
    Equipo_Txt = if_else(Tiene_Equipo, "Sí (5:30 PM)", "No (6:30 PM)")
  )

conteo_sample <- "d:/ACP/conteo/reporte_Conteo_de_Fruta.xlsx"
raw_c <- suppressMessages(readxl::read_excel(conteo_sample, skip = 1))
df_c <- estandarizar_dataset_conteo(raw_c)

# Load schedules
prog_obj <- readRDS("d:/ACP/conteo/programaciones_consolidadas.rds")
df_prog_all <- if (is.data.frame(prog_obj)) prog_obj else prog_obj$data
df_p <- df_prog_all %>% filter(Semana_Num == 47, Labor %in% c("Conteo de Flores", "Conteo de Fases")) %>%
  mutate(
    Modulo = as.character(Modulo),
    Turno_num = suppressWarnings(as.numeric(Turno)),
    Valvula_num = suppressWarnings(as.numeric(Valvula)),
    Variedad = trimws(as.character(Variedad)),
    DNI_str = trimws(as.character(DNI_o_Codigo))
  )

# Match conteo
col_eval <- "Fecha de Evaluación"
col_sub  <- "Fecha de Subida"
col_dni  <- "DNI"
col_nom  <- "Nombres"
col_mod  <- "Modulo"
col_tur  <- "Turno"
col_val  <- "Valvula"
col_lab  <- "Evaluación"

extraer_solo_fecha <- function(x) {
  if (inherits(x, "Date")) return(x)
  txt <- trimws(as.character(x))
  d1 <- suppressWarnings(as.Date(substr(txt, 1, 10), format = "%d/%m/%Y"))
  d2 <- suppressWarnings(as.Date(substr(txt, 1, 10), format = "%Y-%m-%d"))
  dplyr::coalesce(d1, d2)
}
parsear_fecha_hora_subida <- function(x) {
  txt <- trimws(as.character(x))
  dt1 <- suppressWarnings(lubridate::dmy_hms(txt, tz = "America/Lima"))
  dt2 <- suppressWarnings(lubridate::ymd_hms(txt, tz = "America/Lima"))
  dt3 <- suppressWarnings(lubridate::dmy_hm(txt, tz = "America/Lima"))
  dplyr::coalesce(dt1, dt2, dt3)
}

df_c_prep <- df_c %>%
  mutate(
    Modulo_chr = as.character(.data[[col_mod]]),
    Turno_num = suppressWarnings(as.numeric(.data[[col_tur]])),
    Valvula_num = suppressWarnings(as.numeric(.data[[col_val]])),
    Variedad_chr = if ("Variedad" %in% names(df_c)) trimws(as.character(Variedad)) else "",
    Labor_chr = as.character(.data[[col_lab]]),
    DNI_chr = trimws(as.character(.data[[col_dni]])),
    Nombre_chr = trimws(as.character(.data[[col_nom]])),
    Fecha_Eval_txt = as.character(.data[[col_eval]]),
    Fecha_Sub_txt  = as.character(.data[[col_sub]]),
    f_eval_d = extraer_solo_fecha(.data[[col_eval]]),
    f_sub_dt = parsear_fecha_hora_subida(.data[[col_sub]])
  )

df_cruce <- df_c_prep %>%
  inner_join(
    df_p %>% select(
      Modulo, Turno_num, Valvula_num, Variedad, Labor, 
      Dia_Programado, Fecha_Programada, 
      Trabajador_Programado = Trabajador, 
      DNI_Programado = DNI_str,
      Lider_Modulo
    ),
    by = c("Modulo_chr" = "Modulo", "Turno_num" = "Turno_num", "Valvula_num" = "Valvula_num", "Variedad_chr" = "Variedad", "Labor_chr" = "Labor")
  ) %>%
  # Join with df_dni_universe by DNI_chr (or fallback to DNI_Programado)
  left_join(
    df_dni_universe %>% select(DNI_str, Tiene_Equipo, Equipo_Txt, Cargo = CARGO),
    by = c("DNI_chr" = "DNI_str")
  ) %>%
  mutate(
    Tiene_Equipo = coalesce(Tiene_Equipo, FALSE),
    Equipo_Txt = coalesce(Equipo_Txt, "No (6:30 PM)"),
    hora_limite = if_else(Tiene_Equipo, "17:30:00", "18:30:00"),
    hora_label  = if_else(Tiene_Equipo, "5:30 PM", "6:30 PM"),
    deadline_prog = as.POSIXct(paste(as.character(Fecha_Programada), hora_limite), tz = "America/Lima"),
    es_fuera_fecha = !is.na(f_sub_dt) & !is.na(deadline_prog) & (f_sub_dt > deadline_prog),
    horas_retraso = round(as.numeric(difftime(f_sub_dt, deadline_prog, units = "hours")), 1),
    motivo = case_when(
      f_eval_d > Fecha_Programada ~ paste0("Evaluado fuera de día programado (Prog: ", Dia_Programado, ", Eval: ", weekdays(f_eval_d), ")"),
      as.Date(f_sub_dt) > Fecha_Programada ~ paste0("Subido día posterior al programado (+", horas_retraso, " hrs)"),
      f_sub_dt > deadline_prog ~ paste0("Subido después de las ", hora_label, " [Equipo: ", if_else(Tiene_Equipo, "Sí", "No"), "] (+", horas_retraso, " hrs)"),
      TRUE ~ "A tiempo"
    )
  )

cat("Total cruzados:", nrow(df_cruce), "\n")
cat("Total fuera de fecha:", sum(df_cruce$es_fuera_fecha), "\n")
cat("\nFuera de fecha por Equipo:\n")
print(table(df_cruce$Tiene_Equipo, df_cruce$es_fuera_fecha, dnn = c("Tiene_Equipo", "Es_Fuera_Fecha")))

cat("\nMotivos de fuera de fecha:\n")
print(table(df_cruce$motivo[df_cruce$es_fuera_fecha]))
