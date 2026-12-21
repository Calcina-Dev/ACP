# ==============================================================================
# 05_graficos_promociones.R
# Genera un PDF con el comportamiento fenológico de todas las promociones
# (bloque, valvula, Variedad, Color, ciclo_color) usando 6 gráficos por hoja
# (disposición 3 columnas x 2 filas en formato horizontal).
#
# Cada gráfico muestra:
#   - Puntos grises: nube de órganos normales (sin retroceso ni outlier)
#   - Banda celeste + línea azul: Q1–Q3 y mediana diaria sobre la nube limpia
#   - Cuadrados morados: retrocesos de secuencia a nivel órgano (RETROCESO_ORGANO)
#   - Triángulos rojos: outliers de estadio en la fecha (ESTADIO_ATIPICO_EN_FECHA)
# ==============================================================================

generar_pdf_promociones <- function(res_outliers,
                                    dir_output = DIR_OUTPUT,
                                    nombre_pdf = "comportamiento_promociones.pdf",
                                    graficos_por_hoja = 6L,
                                    min_fechas = 2L,
                                    solo_limpios = FALSE) {
  if (!dir.exists(dir_output)) {
    dir.create(dir_output, recursive = TRUE)
  }

  df_val <- res_outliers$datos_validos

  # Si solo_limpios = TRUE, filtrar únicamente filas NORMAL y recalcular conteos limpios
  if (solo_limpios) {
    df_base_graf <- df_val %>% dplyr::filter(tipo_anomalia == "NORMAL")
    promos_base <- df_base_graf %>%
      dplyr::group_by(bloque, valvula, Variedad, Color, ciclo_color) %>%
      dplyr::summarise(
        n_fechas = dplyr::n_distinct(Fecha),
        n_organos = dplyr::n_distinct(paste(lote, muestra_limpia, organo_clave, sep = "_")),
        filas_totales = dplyr::n(),
        retrocesos_organo = 0L,
        outliers_estadio = 0L,
        .groups = "drop"
      ) %>%
      dplyr::filter(n_fechas >= min_fechas) %>%
      dplyr::arrange(bloque, valvula, Variedad, Color, ciclo_color) %>%
      dplyr::mutate(promo_id = dplyr::row_number())
  } else {
    df_base_graf <- df_val
    promos_base <- res_outliers$resumen_por_grupo %>%
      dplyr::filter(n_fechas >= min_fechas) %>%
      dplyr::arrange(bloque, valvula, Variedad, Color, ciclo_color) %>%
      dplyr::mutate(promo_id = dplyr::row_number())
  }

  if (nrow(promos_base) == 0) {
    warning("No hay promociones con al menos ", min_fechas, " fechas para graficar.")
    return(invisible(NULL))
  }

  df_promos <- df_base_graf %>%
    dplyr::inner_join(
      promos_base %>% dplyr::select(bloque, valvula, Variedad, Color, ciclo_color, promo_id),
      by = c("bloque", "valvula", "Variedad", "Color", "ciclo_color")
    )

  # Resumen diario sobre la nube limpia (NORMAL)
  resumen_diario <- df_promos %>%
    dplyr::filter(!es_anomalia) %>%
    dplyr::group_by(promo_id, Fecha) %>%
    dplyr::summarise(
      n_norm = dplyr::n(),
      q1_norm = as.numeric(stats::quantile(`ID Estado Ciclo`, probs = 0.25, na.rm = TRUE)),
      med_norm = stats::median(`ID Estado Ciclo`, na.rm = TRUE),
      q3_norm = as.numeric(stats::quantile(`ID Estado Ciclo`, probs = 0.75, na.rm = TRUE)),
      .groups = "drop"
    ) %>%
    dplyr::arrange(promo_id, Fecha)

  promos <- promos_base %>%
    dplyr::mutate(
      promo_label = if (solo_limpios) {
        sprintf(
          "B%s-%s | %s | %s (C%d)\nn=%s | %d org | %d fechas",
          bloque, valvula, Variedad, Color, ciclo_color,
          format(filas_totales, big.mark = ","),
          n_organos,
          n_fechas
        )
      } else {
        sprintf(
          "B%s-%s | %s | %s (C%d)\nn=%s | %d org | ret_org=%d | out=%d",
          bloque, valvula, Variedad, Color, ciclo_color,
          format(filas_totales, big.mark = ","),
          n_organos,
          retrocesos_organo,
          outliers_estadio
        )
      }
    )

  mapa_labels <- promos %>% dplyr::select(promo_id, promo_label)

  resumen_diario <- resumen_diario %>%
    dplyr::left_join(mapa_labels, by = "promo_id")

  # Nube de puntos normales (jitter determinístico)
  set.seed(42)
  puntos_normales <- df_promos %>%
    dplyr::filter(!es_anomalia) %>%
    dplyr::left_join(mapa_labels, by = "promo_id") %>%
    dplyr::transmute(
      promo_id,
      promo_label,
      Fecha,
      id_jitter = pmin(8, pmax(0, `ID Estado Ciclo` + stats::runif(dplyr::n(), -0.15, 0.15)))
    )

  # Todos los retrocesos de secuencia a nivel órgano (unificados: pico puntual + caída)
  puntos_retroceso_org <- df_promos %>%
    dplyr::filter(es_anomalia_organo) %>%
    dplyr::left_join(mapa_labels, by = "promo_id") %>%
    dplyr::select(promo_id, promo_label, Fecha, id_ret = `ID Estado Ciclo`)

  # Outliers de estadio en la nube limpia
  puntos_outliers <- df_promos %>%
    dplyr::filter(outlier_estadio_dia) %>%
    dplyr::left_join(mapa_labels, by = "promo_id") %>%
    dplyr::select(promo_id, promo_label, Fecha, id_outlier = `ID Estado Ciclo`)

  etiquetas_y <- c(
    "0" = "0 Botón",
    "1" = "1 Flor",
    "2" = "2 B.Peq",
    "3" = "3 B.Ver",
    "4" = "4 Fase1",
    "5" = "5 Fase2",
    "6" = "6 Crema",
    "7" = "7 Madura",
    "8" = "8 Cosech"
  )

  n_promos <- nrow(promos)
  n_paginas <- ceiling(n_promos / graficos_por_hoja)
  ruta_pdf <- file.path(dir_output, nombre_pdf)

  ruta_pdf_final <- tryCatch({
    grDevices::pdf(file = ruta_pdf, width = 14, height = 9.5, onefile = TRUE)
    ruta_pdf
  }, error = function(e) {
    stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
    ruta_alt <- file.path(dir_output, paste0("comportamiento_promociones_", stamp, ".pdf"))
    warning(
      "No se pudo sobrescribir ", nombre_pdf,
      " (posiblemente abierto). Se guardó como: ", basename(ruta_alt)
    )
    grDevices::pdf(file = ruta_alt, width = 14, height = 9.5, onefile = TRUE)
    ruta_alt
  })

  on.exit(grDevices::dev.off(), add = TRUE)

  message(sprintf(
    "Generando PDF (nube + retrocesos órgano + outliers): %d promociones en %d páginas (%d gráficos/hoja)...",
    n_promos, n_paginas, graficos_por_hoja
  ))

  for (pag in seq_len(n_paginas)) {
    idx_ini <- (pag - 1L) * graficos_por_hoja + 1L
    idx_fin <- min(pag * graficos_por_hoja, n_promos)
    promos_pag <- promos[idx_ini:idx_fin, , drop = FALSE]
    niveles_pag <- promos_pag$promo_label

    dat_pag <- resumen_diario %>%
      dplyr::filter(promo_id %in% promos_pag$promo_id) %>%
      dplyr::mutate(promo_label = factor(promo_label, levels = niveles_pag))

    pts_pag <- puntos_normales %>%
      dplyr::filter(promo_id %in% promos_pag$promo_id) %>%
      dplyr::mutate(promo_label = factor(promo_label, levels = niveles_pag))

    ret_org_pag <- puntos_retroceso_org %>%
      dplyr::filter(promo_id %in% promos_pag$promo_id) %>%
      dplyr::mutate(promo_label = factor(promo_label, levels = niveles_pag))

    out_pag <- puntos_outliers %>%
      dplyr::filter(promo_id %in% promos_pag$promo_id) %>%
      dplyr::mutate(promo_label = factor(promo_label, levels = niveles_pag))

    p <- ggplot2::ggplot(dat_pag, ggplot2::aes(x = Fecha)) +
      # 1. Banda IQR (Q1–Q3) sobre nube limpia
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = q1_norm, ymax = q3_norm),
        fill = "#2E90FA", alpha = 0.16
      ) +
      # 2. Nube de puntos normales
      ggplot2::geom_point(
        data = pts_pag,
        ggplot2::aes(x = Fecha, y = id_jitter),
        color = "#344054", size = 0.65, alpha = 0.22,
        inherit.aes = FALSE
      ) +
      # 3. Curva de mediana diaria
      ggplot2::geom_line(
        ggplot2::aes(y = med_norm),
        color = "#155EEF", linewidth = 0.9
      ) +
      ggplot2::geom_point(
        ggplot2::aes(y = med_norm),
        color = "#155EEF", size = 1.3
      ) +
      ggplot2::facet_wrap(~ promo_label, ncol = 3, nrow = 2, scales = "free_x") +
      ggplot2::scale_y_continuous(
        breaks = 0:8,
        labels = etiquetas_y,
        limits = c(0, 8),
        expand = ggplot2::expansion(mult = c(0.04, 0.04))
      ) +
      ggplot2::scale_x_date(
        date_labels = "%d-%b",
        breaks = scales::pretty_breaks(n = 5)
      ) +
      ggplot2::labs(
        title = if (solo_limpios) {
          "Comportamiento de Promociones (Solo Datos Limpios) — Arándano 2026"
        } else {
          "Comportamiento de Promociones (Nube, Retrocesos de Órgano y Outliers) — Arándano 2026"
        },
        subtitle = if (solo_limpios) {
          "Puntos grises: nube de órganos limpios | Línea azul y banda celeste: mediana diaria y rango intercuartil (Q1–Q3)"
        } else {
          "Puntos grises: nube normal | Línea azul y banda celeste: mediana y Q1–Q3 | Cuadrado morado: retroceso órgano | Triángulo rojo: outlier"
        },
        x = "Fecha de evaluación",
        y = "Estadio fenológico (0..8)",
        caption = if (solo_limpios) {
          sprintf("Página %d de %d  |  Promociones %d–%d de %d  |  Base limpia (sin retrocesos de órgano ni outliers)", pag, n_paginas, idx_ini, idx_fin, n_promos)
        } else {
          sprintf("Página %d de %d  |  Promociones %d–%d de %d  |  ret_org = retroceso de secuencia del órgano", pag, n_paginas, idx_ini, idx_fin, n_promos)
        }
      ) +
      ggplot2::theme_minimal(base_size = 9.5) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 12.5, color = "#101828"),
        plot.subtitle = ggplot2::element_text(size = 8.8, color = "#475467", margin = ggplot2::margin(b = 8)),
        plot.caption = ggplot2::element_text(size = 8.5, color = "#667085", hjust = 1),
        strip.background = ggplot2::element_rect(fill = "#F2F4F7", color = "#D0D5DD", linewidth = 0.4),
        strip.text = ggplot2::element_text(face = "bold", size = 7.8, color = "#1D2939", lineheight = 1.15),
        panel.border = ggplot2::element_rect(color = "#E4E7EC", fill = NA, linewidth = 0.4),
        panel.grid.minor = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_text(angle = 35, hjust = 1, size = 7.5),
        axis.text.y = ggplot2::element_text(size = 7.5)
      )

    # 4. Retrocesos de secuencia a nivel órgano (cuadrados morados)
    if (!solo_limpios && nrow(ret_org_pag) > 0) {
      p <- p + ggplot2::geom_point(
        data = ret_org_pag,
        ggplot2::aes(x = Fecha, y = id_ret),
        color = "#7A5AF8", shape = 15, size = 1.85, alpha = 0.9,
        inherit.aes = FALSE
      )
    }

    # 5. Outliers de estadio en la nube limpia (triángulos rojos)
    if (!solo_limpios && nrow(out_pag) > 0) {
      p <- p + ggplot2::geom_point(
        data = out_pag,
        ggplot2::aes(x = Fecha, y = id_outlier),
        color = "#D92D20", shape = 17, size = 1.9, alpha = 0.9,
        inherit.aes = FALSE
      )
    }

    print(p)
  }

  message("PDF generado en: ", normalizePath(ruta_pdf_final, winslash = "/"))
  invisible(ruta_pdf_final)
}
