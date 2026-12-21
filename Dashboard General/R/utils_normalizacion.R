# ==============================================================================
# UTILIDADES DE NORMALIZACIÓN Y CLASIFICACIÓN COMERCIAL (ACP)
# Homologación estricta a módulos desagregados (9.1, 9.2, 11.1, 11.2, 13.1, 13.2, 14.1, 14.2)
# y agrupaciones de Breeder / Programa Comercial heredadas de Actualización Semanal.
# ==============================================================================

limpiar_variedad_acp <- function(x) {
  v <- toupper(trimws(as.character(x)))
  v <- gsub("\\s+", " ", v)
  v <- dplyr::case_when(
    is.na(v) | v == "" ~ "SIN VARIEDAD",
    grepl("^SEKOYA\\s*POP", v) ~ "SEKOYA POP",
    grepl("^SEKOYA\\s*BEAUTY", v) ~ "SEKOYA BEAUTY",
    grepl("^ATLAS", v) ~ "ATLAS BLUE",
    grepl("^ROC[IÍ]O", v) ~ "ROCIO",
    grepl("^M[AÁ]GICA", v) ~ "MAGICA",
    grepl("^TEST", v) ~ "TEST BLOCK",
    TRUE ~ v
  )
  v
}

norm_codigo_valvula_acp <- function(x) {
  x_clean <- toupper(trimws(as.character(x)))
  x_clean <- sub("^S0*[0-9]+[-_]", "", x_clean)
  x_clean <- sub("([-_])L0*([0-9]+)$", "\\1V\\2", x_clean)
  x_clean <- sub("^M0*([0-9]+(?:\\.[0-9]+)?)[-_]T0*([0-9]+)[-_]V0*([0-9]+)$", "M\\1-T\\2-V\\3", x_clean)
  x_clean <- sub("^0*([0-9]+(?:\\.[0-9]+)?)[-_]0*([0-9]+)[-_]V?0*([0-9]+)$", "M\\1-T\\2-V\\3", x_clean)
  x_clean
}

# Homologación oficial de códigos al Mapa (KMZ + SAP + Ruta + Ajustes + Conteo)
# Respeta Test Block y Viveros (no toca registros de TEST BLOCK / VIVERO / INCUBADORA)
homologar_codigo_mapa_acp <- function(codigo_norm) {
  c_chr <- as.character(codigo_norm)
  dplyr::case_when(
    # Corrección de turno en KMZ para igualar al mapa oficial y SAP
    c_chr == "M12-T8-V25"     ~ "M12-T5-V25",
    # Homologaciones oficiales SAP -> Mapa (df_sap_homologados)
    c_chr %in% c("M11.2-T21-V100", "M11.2-T23-V100", "M11-T21-V100", "M11-T23-V100") ~ "M11.2-T24-V100",
    c_chr %in% c("M11.2-T21-V101", "M11.2-T23-V101", "M11-T21-V101", "M11-T23-V101") ~ "M11.2-T24-V101",
    c_chr %in% c("M11.2-T21-V104", "M11-T21-V104")                                   ~ "M11.2-T24-V104",
    c_chr %in% c("M11.2-T23-V90", "M11-T23-V90")                                     ~ "M11.2-T24-V90",
    c_chr %in% c("M11.2-T23-V91", "M11-T23-V91")                                     ~ "M11.2-T24-V91",
    c_chr %in% c("M12-T17-V67", "M12-T18-V67")                                       ~ "M12-T19-V67",
    c_chr %in% c("M12-T17-V68", "M12-T18-V68")                                       ~ "M12-T19-V68",
    c_chr %in% c("M12-T17-V71", "M12-T18-V71")                                       ~ "M12-T20-V71",
    # Polígonos combinados en KMZ (+) -> mapear código secundario al polígono conjunto
    c_chr == "M11.2-T24-V102" ~ "M11.2-T24-V92",
    c_chr == "M11.2-T24-V101" ~ "M11.2-T24-V91",
    c_chr == "M11.2-T13-V93"  ~ "M11.2-T13-V82",
    c_chr == "M6-T6-V51"      ~ "M6-T6-V50",
    TRUE ~ c_chr
  )
}

extraer_turno_desde_codigo <- function(codigo_norm, turno_fallback = NA_character_) {
  m <- regmatches(codigo_norm, regexec("^M[0-9.]+-T([0-9]+)-V[0-9]+$", codigo_norm))
  out <- vapply(m, function(x) if (length(x) >= 2) x[2] else NA_character_, character(1))
  dplyr::coalesce(out, as.character(turno_fallback))
}

# Normalización a módulos desagregados para TODOS los datos (9.1, 9.2, 11.1, 11.2, 13.1, 13.2, 14.1, 14.2)
normalizar_modulo_desagregado <- function(modulo, turno = NA) {
  mod_chr <- trimws(as.character(modulo))
  mod_chr <- sub("^M", "", toupper(mod_chr))
  mod_chr <- sub("\\.0$", "", mod_chr)
  turno_num <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character(turno))))

  dplyr::case_when(
    is.na(mod_chr) | mod_chr == "" ~ NA_character_,
    mod_chr == "9"  & !is.na(turno_num) & turno_num >= 1 & turno_num <= 11 ~ "9.2",
    mod_chr == "9"  & !is.na(turno_num) & turno_num >= 12                  ~ "9.1",
    mod_chr == "11" & !is.na(turno_num) & turno_num >= 1 & turno_num <= 12 ~ "11.1",
    mod_chr == "11" & !is.na(turno_num) & turno_num >= 13                  ~ "11.2",
    mod_chr == "13" & !is.na(turno_num) & turno_num >= 1 & turno_num <= 9  ~ "13.1",
    mod_chr == "13" & !is.na(turno_num) & turno_num >= 10                  ~ "13.2",
    mod_chr == "14" & !is.na(turno_num) & turno_num >= 1 & turno_num <= 8  ~ "14.1",
    mod_chr == "14" & !is.na(turno_num) & turno_num >= 9                   ~ "14.2",
    TRUE ~ mod_chr
  )
}

# Orden lógico de módulos (1, 2, ..., 9.1, 9.2, 10, 11.1, 11.2, ...)
ordenar_modulos_acp <- function(mods) {
  u <- unique(na.omit(as.character(mods)))
  nums <- suppressWarnings(as.numeric(u))
  u[order(is.na(nums), nums, u)]
}

# Clasificación de Programa Comercial (misma lógica oficial de Actualización Semanal)
clasificar_programa_comercial <- function(var, tipo = "", mod = NULL) {
  v <- limpiar_variedad_acp(var)
  t <- tolower(trimws(as.character(tipo)))
  if (length(t) == 1 && length(v) > 1) t <- rep(t, length(v))

  if (!is.null(mod)) {
    m_clean <- gsub("[^0-9.]", "", as.character(mod))
    m_num   <- suppressWarnings(as.numeric(sub("[.].*", "", m_clean)))
    sin_tipo <- is.na(t) | t == ""
    t[sin_tipo & !is.na(m_num)] <- ifelse(m_num[sin_tipo & !is.na(m_num)] %in% c(5, 6, 7), "convencional", "organico")
  }

  dplyr::case_when(
    v %in% c("MADEIRA", "MALIBU", "MANILA") ~ "Kg Planasa",
    v %in% c("ATLAS BLUE", "TEST BLOCK") | grepl("test|tb", t) ~ "Kg vivero varios (Test Block)",
    v == "MAGICA" & grepl("conv", t) ~ "Kg Convencional OZ Blue",
    v == "MAGICA" ~ "Kg Orgánico OZ Blue",
    v == "SEKOYA POP" & grepl("conv", t) ~ "Kg Convencional North Bay",
    v %in% c("SEKOYA POP", "SEKOYA BEAUTY") ~ "Kg Orgánico North Bay",
    v %in% c("BILOXI", "VENTURA") ~ "Kg Orgánico ACP",
    v == "IMPERIAL" & grepl("conv", t) ~ "Kg Convencional Hortifrut",
    v %in% c("ROCIO", "IMPERIAL", "MILAGROS", "VARIEDADES") ~ "Kg Orgánico Hortifrut",
    v == "SIN VARIEDAD" ~ "Sin Clasificar",
    grepl("org", t) ~ paste0("Kg Orgánico ", v),
    TRUE ~ paste0("Kg Convencional ", v)
  )
}

# Clasificación a Breeder / Obtentor principal
clasificar_breeder_acp <- function(var, tipo = "", mod = NULL) {
  prog <- toupper(clasificar_programa_comercial(var, tipo, mod))
  dplyr::case_when(
    grepl("NORTH BAY|SEKOYA", prog) ~ "North Bay (Sekoya)",
    grepl("HORTIFRUT", prog) ~ "Hortifrut",
    grepl("OZ BLUE|OZBLU", prog) ~ "OZ Blue",
    grepl("PLANASA", prog) ~ "Planasa",
    grepl("ACP", prog) ~ "ACP (Propio)",
    grepl("TEST|VIVERO|TB", prog) ~ "Test Block / Vivero",
    TRUE ~ "Otros / Sin Clasificar"
  )
}

# Zona meteorológica por módulo (Filtrado 7 vs Filtrado 9)
asignar_zona_clima_acp <- function(modulo) {
  m_num <- suppressWarnings(as.numeric(sub("[.].*", "", gsub("[^0-9.]", "", as.character(modulo)))))
  ifelse(!is.na(m_num) & m_num %in% c(9, 10, 11, 12, 13, 14), "Filtrado 9", "Filtrado 7")
}

# Orden cronológico de semanas ISO dentro de una campaña (S20..S53 -> S1..S19)
orden_semana_campana <- function(sem) {
  sem_num <- suppressWarnings(as.numeric(sem))
  ifelse(!is.na(sem_num) & sem_num < 20, sem_num + 53, sem_num)
}

fmt_num <- function(x, dec = 0) {
  ifelse(is.na(x) | !is.finite(x), "—", formatC(x, format = "f", digits = dec, big.mark = ","))
}
