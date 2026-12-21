# ==============================================================================
# ACP DASHBOARD GENERAL — PLATAFORMA EJECUTIVA PARA GERENCIA (SOLO LECTURA)
# Diseño: Emil Kowalski Craft · Motor KMZ Satelital (Leaflet preferCanvas)
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(tidyr)
  library(plotly)
  library(leaflet)
  library(sf)
  library(DT)
  library(jsonlite)
  library(openxlsx)
  library(scales)
  library(htmltools)
})

# Evitar enmascaramiento de httr::config sobre plotly::config
config <- plotly::config

source("R/utils_normalizacion.R", encoding = "UTF-8")
source("R/kmz_engine.R", encoding = "UTF-8")
source("R/data_loader.R", encoding = "UTF-8")

# Carga única optimizada (portable local Windows y shinyapps.io Linux)
ACP_DB <- cargar_datos_dashboard(
  base_dir = if (dir.exists("d:/ACP")) "d:/ACP" else ".",
  app_dir  = if (file.exists("R/data_loader.R")) "." else "d:/ACP/Dashboard General"
)

etiqueta_programa_comercial <- function(x) {
  x_chr <- as.character(x)
  ifelse(
    grepl("vivero|test block", x_chr, ignore.case = TRUE),
    "Test Block / Vivero",
    trimws(sub("^Kg\\s+", "", x_chr, ignore.case = TRUE))
  )
}
progs_comerciales_disp <- sort(unique(na.omit(ACP_DB$catalogo$Programa)))
CHOICES_COMERCIAL <- setNames(progs_comerciales_disp, etiqueta_programa_comercial(progs_comerciales_disp))
CHOICES_MODULO    <- ordenar_modulos_acp(ACP_DB$catalogo$Modulo)
CHOICES_TURNO     <- as.character(sort(unique(na.omit(suppressWarnings(as.integer(ACP_DB$catalogo$Turno))))))
CHOICES_VARIEDAD  <- sort(unique(na.omit(ACP_DB$catalogo$Variedad)))
CHOICES_SEMANAS   <- ACP_DB$semanas_2026
SEMANA_DEFAULT    <- ACP_DB$semana_actual

# Geometría planar de válvulas para disolver macro-polígonos dinámicos según "Agrupar por Dimensiones"
KMZ_SF_PLANAR <- tryCatch({
  gj_path <- if (file.exists("www/kmz_wgs84.geojson")) "www/kmz_wgs84.geojson" else "d:/ACP/Dashboard General/www/kmz_wgs84.geojson"
  if (file.exists(gj_path)) {
    sf::sf_use_s2(FALSE)
    g <- sf::st_read(gj_path, quiet = TRUE)
    sf::st_crs(g) <- NA
    g %>%
      dplyr::select(idx) %>%
      dplyr::inner_join(
        ACP_DB$kmz$meta %>%
          dplyr::filter(es_valvula) %>%
          dplyr::select(idx, codigo_norm, Programa, Breeder, Modulo, Turno, Variedad),
        by = "idx"
      )
  } else NULL
}, error = function(e) NULL)

KMZ_GROUP_GEOM_CACHE <- new.env(parent = emptyenv())

formatear_etiqueta_grupo_kmz <- function(df, cols_g) {
  partes <- lapply(cols_g, function(col) {
    v <- as.character(df[[col]])
    if (col == "Programa") etiqueta_programa_comercial(v)
    else if (col == "Modulo") paste0("M", v)
    else if (col == "Turno") paste0("T", v)
    else v
  })
  do.call(paste, c(partes, list(sep = " · ")))
}

construir_geometria_grupo_kmz <- function(cols_g) {
  if (is.null(KMZ_SF_PLANAR) || nrow(KMZ_SF_PLANAR) == 0 || length(cols_g) == 0) return(NULL)
  cols_ok <- intersect(cols_g, c("Programa", "Breeder", "Modulo", "Turno", "Variedad"))
  if (length(cols_ok) == 0) return(NULL)
  cache_key <- paste(cols_ok, collapse = "|")
  if (exists(cache_key, envir = KMZ_GROUP_GEOM_CACHE, inherits = FALSE)) {
    return(get(cache_key, envir = KMZ_GROUP_GEOM_CACHE, inherits = FALSE))
  }
  res <- tryCatch({
    g_in <- KMZ_SF_PLANAR
    g_in$.grp_key <- do.call(paste, c(lapply(cols_ok, function(c) as.character(g_in[[c]])), list(sep = "||")))
    g_in$.grp_lbl <- formatear_etiqueta_grupo_kmz(g_in, cols_ok)

    # Disolver válvulas del mismo grupo (cierra calles angostas para un perímetro limpio)
    u <- g_in %>%
      dplyr::group_by(.grp_key, .grp_lbl) %>%
      dplyr::summarise(geometry = sf::st_union(sf::st_buffer(geometry, 0.00024)), .groups = "drop") %>%
      dplyr::mutate(geometry = sf::st_buffer(geometry, -0.00017)) %>%
      dplyr::filter(!sf::st_is_empty(geometry))

    u_parts <- suppressWarnings(sf::st_cast(sf::st_cast(u, "MULTIPOLYGON"), "POLYGON"))
    u_parts$.area_part <- as.numeric(sf::st_area(u_parts))
    u_parts <- u_parts %>%
      dplyr::group_by(.grp_key) %>%
      dplyr::mutate(.max_part = max(.area_part, na.rm = TRUE)) %>%
      dplyr::ungroup()

    # Convertir cada polígono a feature GeoJSON ligera (lista R -> JSON)
    poly_features <- lapply(seq_len(nrow(u_parts)), function(i) {
      coords_m <- sf::st_coordinates(u_parts$geometry[i])
      if (nrow(coords_m) < 4) return(NULL)
      ring <- lapply(seq_len(nrow(coords_m)), function(r) c(round(coords_m[r, 1], 6), round(coords_m[r, 2], 6)))
      list(
        type = "Feature",
        properties = list(grp_key = u_parts$.grp_key[i], grp_lbl = u_parts$.grp_lbl[i]),
        geometry = list(type = "Polygon", coordinates = list(ring))
      )
    })
    poly_features <- Filter(Negate(is.null), poly_features)

    # Etiquetas en el centroide visual de cada bloque principal (>= 15% del bloque mayor del grupo)
    lbl_parts <- u_parts %>% dplyr::filter(.area_part >= 0.15 * .max_part)
    pts <- suppressWarnings(sf::st_coordinates(sf::st_point_on_surface(lbl_parts$geometry)))
    labels_tbl <- tibble::tibble(
      grp_key = lbl_parts$.grp_key,
      grp_lbl = lbl_parts$.grp_lbl,
      lng = round(pts[, 1], 6),
      lat = round(pts[, 2], 6)
    )
    list(poly_features = poly_features, labels_tbl = labels_tbl)
  }, error = function(e) NULL)
  assign(cache_key, res, envir = KMZ_GROUP_GEOM_CACHE)
  res
}

# Paleta oficial ACP por día de cosecha / proyección (Lunes a Sábado)
COLORES_DIA_ACP <- c(
  "Lunes"     = "#EF4444",
  "Martes"    = "#0EA5E9",
  "Miércoles" = "#F97316",
  "Jueves"    = "#EAB308",
  "Viernes"   = "#22C55E",
  "Sábado"    = "#A855F7"
)

normalizar_dia_sem <- function(x) {
  d <- tolower(trimws(as.character(x)))
  dplyr::case_when(
    grepl("^lun", d) ~ "Lunes",
    grepl("^mar", d) ~ "Martes",
    grepl("^mi[eé]", d) ~ "Miércoles",
    grepl("^jue", d) ~ "Jueves",
    grepl("^vie", d) ~ "Viernes",
    grepl("^s[aá]b", d) ~ "Sábado",
    TRUE ~ NA_character_
  )
}

# ------------------------------------------------------------------------------
# UI
# ------------------------------------------------------------------------------
ui <- fluidPage(
  title = "ACP Dashboard General — Gerencia",
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1, viewport-fit=cover"),
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css?v=5"),
    tags$link(rel = "stylesheet", type = "text/css", href = "maplibre-gl.css"),
    tags$script(src = "maplibre-gl.js"),
    tags$script(src = "acp_maplibre.js?v=8"),
    tags$script(HTML("
      (function() {
        var splashStart = Date.now();
        var splashDone = false;

        function finishSplash() {
          if (splashDone) return;
          splashDone = true;
          try {
            var overlay = document.getElementById('acp-splash');
            if (!overlay) return;
            var sLogo = document.getElementById('acp-splash-logo');
            var sMeta = document.getElementById('acp-splash-meta');
            var hLogo = document.getElementById('acp-header-logo');
            var elapsed = Date.now() - splashStart;
            var waitMs  = Math.max(0, 360 - elapsed);
            setTimeout(function() {
              if (sMeta) sMeta.classList.add('is-hidden');
              var reduced = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
              if (!reduced && sLogo && hLogo) {
                var sRect = sLogo.getBoundingClientRect();
                var hRect = hLogo.getBoundingClientRect();
                if (sRect.height > 0 && hRect.height > 0) {
                  var dx = (hRect.left + hRect.width / 2)  - (sRect.left + sRect.width / 2);
                  var dy = (hRect.top  + hRect.height / 2) - (sRect.top  + sRect.height / 2);
                  var sc = hRect.height / sRect.height;
                  sLogo.classList.add('is-morphing');
                  requestAnimationFrame(function() {
                    sLogo.style.transform = 'translate3d(' + dx.toFixed(1) + 'px,' + dy.toFixed(1) + 'px,0) scale(' + sc.toFixed(4) + ')';
                  });
                }
              }
              setTimeout(function() { overlay.classList.add('is-fading'); }, 170);
              setTimeout(function() {
                if (overlay && overlay.parentNode) overlay.parentNode.removeChild(overlay);
              }, 720);
            }, waitMs);
          } catch (e) {
            var ov = document.getElementById('acp-splash');
            if (ov && ov.parentNode) ov.parentNode.removeChild(ov);
          }
        }

        // Respaldo absoluto independiente (nunca puede quedar trabado)
        setTimeout(finishSplash, 4500);

        // Evento nativo de Shiny al terminar el primer render de outputs
        document.addEventListener('shiny:idle', function() { finishSplash(); }, { once: true });

        // Registro seguro del custom message de Shiny sin depender de jQuery
        var regTries = 0;
        var regTimer = setInterval(function() {
          regTries++;
          if (window.Shiny && typeof window.Shiny.addCustomMessageHandler === 'function') {
            clearInterval(regTimer);
            try {
              window.Shiny.addCustomMessageHandler('acp_splash_ready', function() { finishSplash(); });
            } catch (e) {}
          } else if (regTries > 40) {
            clearInterval(regTimer);
          }
        }, 100);
        // Botón hamburguesa flotante al hacer scroll hacia abajo (iPad / móvil / desktop)
        window.addEventListener('scroll', function() {
          var fb = document.getElementById('acp-floating-hb');
          if (fb) fb.classList.toggle('is-visible', window.scrollY > 80);
        }, { passive: true });
      })();
    "))
  ),

  # Splash Screen Ejecutivo (se achica y aterriza sobre el logo del header al cargar los datos)
  div(
    id = "acp-splash",
    class = "acp-splash-overlay",
    tags$img(id = "acp-splash-logo", src = "logo_cerro_prieto.png", class = "acp-splash-logo", alt = "Agrícola Cerro Prieto"),
    div(
      id = "acp-splash-meta",
      class = "acp-splash-meta",
      div(class = "acp-splash-title", "ACP Dashboard Gerencial"),
      div(class = "acp-splash-bar"),
      div(class = "acp-splash-sub", "Cargando datos maestros y mapa satelital...")
    )
  ),

  # Sidebar Deslizable (Emil Kowalski Craft) + Backdrop
  div(id = "acp-sb-backdrop", class = "acp-sidebar-backdrop", onclick = "acpToggleSidebar(false)"),
  tags$aside(
    id = "acp-sb-drawer",
    class = "acp-sidebar-drawer",
    div(
      class = "acp-sb-header",
      div(
        style = "display:flex;align-items:center;gap:10px;",
        tags$img(src = "logo_cerro_prieto.png", style = "height:32px;width:auto;border-radius:5px;"),
        div(
          div(style = "font-size:13.5px;font-weight:700;color:#0F172A;line-height:1.2;", "ACP Analytics"),
          div(style = "font-size:11px;color:#64748B;", "Navegación Gerencial")
        )
      ),
      tags$button(type = "button", class = "btn-ghost-acp", style = "padding:4px 8px;font-size:12px;",
                  onclick = "acpToggleSidebar(false)", "✕")
    ),
    div(class = "acp-sb-section-label", "Módulos Principales"),
    tags$button(
      type = "button", class = "acp-sb-item is-active", `data-sec` = "dashboard",
      onclick = "acpSelectSection('dashboard')",
      div(
        div("Dashboard"),
        div(class = "acp-sb-sub", "Mapa KMZ, Fenología, Escenarios, Destrabe")
      ),
      span(style = "font-size:11px;color:#64748B;", "4 vistas")
    ),
    tags$button(
      type = "button", class = "acp-sb-item", `data-sec` = "evaluaciones",
      onclick = "acpSelectSection('evaluaciones')",
      div(
        div("Evaluaciones"),
        div(class = "acp-sb-sub", "Conteo: Jornales, Plantas, Cumplimiento")
      ),
      span(style = "font-size:11px;padding:2px 7px;border-radius:99px;background:#EFF6FF;color:#1D4ED8;font-weight:600;", "Conteo")
    ),
    div(
      style = "margin-top:auto;padding-top:12px;border-top:1px solid #E2E8F0;font-size:11px;color:#94A3B8;",
      "Campaña 2026 · Solo Lectura · Motor WebGL KMZ"
    )
  ),

  # Botón hamburguesa flotante (aparece al hacer scroll hacia abajo)
  tags$button(
    type = "button", id = "acp-floating-hb", class = "acp-floating-hb",
    title = "Abrir menú de navegación",
    onclick = "acpToggleSidebar()",
    span(class = "acp-hb-line"),
    span(class = "acp-hb-line"),
    span(class = "acp-hb-line")
  ),

  # Encabezado Ejecutivo Fijo
  tags$header(
    class = "acp-header",
    div(
      class = "acp-header-inner",
      div(
        class = "acp-brand",
        tags$button(
          type = "button", id = "acp-hb-btn", class = "acp-hamburger-btn",
          title = "Abrir menú de navegación",
          onclick = "acpToggleSidebar()",
          span(class = "acp-hb-line"),
          span(class = "acp-hb-line"),
          span(class = "acp-hb-line")
        ),
        tags$img(id = "acp-header-logo", src = "logo_cerro_prieto.png", class = "company-header-logo", alt = "Agrícola Cerro Prieto"),
        div(class = "acp-brand-divider"),
        div(
          tags$h1("Dashboard General de Operaciones & Proyecciones"),
          tags$p("Agrícola Cerro Prieto · Campaña 2026 · Módulos desagregados (9.1–14.2) · Solo Lectura")
        )
      ),
      div(
        class = "acp-header-meta",
        div(
          class = "status-pill tabular",
          span(class = "status-dot"),
          span(paste0("KMZ: ", dplyr::n_distinct(ACP_DB$kmz$meta$codigo_norm[ACP_DB$kmz$meta$es_valvula]), " válv. · ", ACP_DB$kmz$benchmark$rds_load_ms, " ms"))
        ),
        downloadButton("dl_excel_gerencial", "Exportar Excel Ejecutivo", class = "btn-primary-acp")
      )
    )
  ),

  div(
    class = "acp-main",

    # Barra Global de Filtros en Cascada (Semana al costado de Breeder + Agrupación)
    div(
      class = "filter-dock",
      div(
        class = "filter-dock-top",
        div(
          class = "filter-dock-title",
          span("Filtros Globales en Cascada"),
          uiOutput("badge_alcance_filtro", inline = TRUE)
        ),
        div(
          style = "display:flex;gap:8px;align-items:center;flex-wrap:wrap;",
          actionButton(
            "btn_abrir_modal_agrupar",
            label = uiOutput("ui_btn_agrupar_label", inline = TRUE),
            class = "btn-ghost-acp",
            style = "display:inline-flex;align-items:center;gap:6px;font-weight:600;"
          ),
          actionButton("btn_limpiar_filtros", "Limpiar filtros", class = "btn-ghost-acp")
        )
      ),
      div(
        class = "filter-grid",
        selectizeInput("f_semana", "Semana ISO (2026)",
                       choices = setNames(
                         CHOICES_SEMANAS,
                         ifelse(CHOICES_SEMANAS == SEMANA_DEFAULT, paste0("Semana ", CHOICES_SEMANAS, " (Actual)"), paste0("Semana ", CHOICES_SEMANAS))
                       ),
                       selected = SEMANA_DEFAULT),
        selectizeInput("f_breeder", "Programa Comercial", choices = CHOICES_COMERCIAL, multiple = TRUE,
                       options = list(placeholder = "Todos los comerciales")),
        selectizeInput("f_modulo", "Módulo (Desagregado)", choices = CHOICES_MODULO, multiple = TRUE,
                       options = list(placeholder = "Todos (1..14.2)")),
        selectizeInput("f_turno", "Turno",
                       choices = setNames(CHOICES_TURNO, paste0("T", CHOICES_TURNO)),
                       multiple = TRUE,
                       options = list(placeholder = "Todos los turnos")),
        selectizeInput("f_valvula", "Válvula", choices = NULL, multiple = TRUE,
                       options = list(placeholder = "Todas las válvulas")),
        selectizeInput("f_variedad", "Variedad", choices = CHOICES_VARIEDAD, multiple = TRUE,
                       options = list(placeholder = "Todas las variedades"))
      )
    ),

    # ==========================================================================
    # SECCIÓN 1: DASHBOARD GENERAL (4 PESTAÑAS EJECUTIVAS)
    # ==========================================================================
    conditionalPanel(
      condition = "!input.nav_seccion || input.nav_seccion == 'dashboard'",
      tabsetPanel(
        id = "main_tabs",
        type = "tabs",

      # ========================================================================
      # PANEL 1: RESUMEN & MAPA KMZ (JERARQUÍA LIMPIA, CERO REPETICIONES)
      # ========================================================================
      tabPanel(
        title = "Resumen & Mapa KMZ",
        value = "resumen",

        # Nivel 1: Tira Única de 4 KPIs Ejecutivos (Flujo: Proyección -> Ajuste -> Real -> Fenología/Clima)
        uiOutput("kpi_strip_resumen"),

        # Nivel 2: Cuerpo Balanceado — Mapa Satelital KMZ (8 cols) + Contexto y Tendencia (4 cols)
        fluidRow(
          column(
            width = 8,
            div(
              class = "surface-card",
              style = "margin-bottom:0;",
              div(
                class = "card-head",
                div(
                  tags$h2(class = "card-title", "Mapa Satelital KMZ — Ruta de Cosecha & Evaluaciones"),
                  tags$p(class = "card-subtitle", "Alterna entre Ruta Real y Ruta Proyectada (Lun–Sáb) · Haz clic en una válvula para inspeccionar")
                ),
                div(
                  style = "display:flex;gap:8px;align-items:center;flex-wrap:wrap;",
                  div(
                    class = "seg-switch",
                    radioButtons(
                      "switch_ruta_mapa", NULL, inline = TRUE,
                      choices = c("Ruta Real" = "real", "Ruta Proyectada" = "proyectada"),
                      selected = "real"
                    )
                  ),
                  div(
                    class = "seg-switch",
                    radioButtons(
                      "switch_pasada_mapa", NULL, inline = TRUE,
                      choices = c("1ª Pasada" = "1", "2ª Pasada" = "2"),
                      selected = "1"
                    )
                  ),
                  selectInput(
                    "mapa_capa", NULL, width = "225px",
                    choices = c(
                      "Ruta por Día (Lun–Sáb)"          = "ruta_dia",
                      "Cosecha Real SAP × Ruta (Kg/ha)" = "real_kgha",
                      "Rendimiento Acumulado (Kg/ha)"   = "acum_kgha",
                      "Avance Físico Ruta (%)"          = "avance_ruta",
                      "Alertas de Destrabe (Score 0–100)" = "destrabe_score",
                      "Proyección Semanal (Kg/ha)"      = "proy_kgha",
                      "Conteo Floral (Botón+Flor/pl)"   = "conteo_floral",
                      "Conteo Fruto Total (Frutos/pl)"  = "conteo_fruto",
                      "Frecuencia de Cosecha (Días)"    = "frec_dias",
                      "Días de Maduración"              = "maduracion_dias",
                      "Temperatura Media (°C F7/F9)"    = "temp_media",
                      "Anomalía Térmica (Δ°C F7/F9)"    = "temp_anomalia"
                    ),
                    selected = "ruta_dia"
                  )
                )
              ),

              # Badges de colores oficiales por día (Lunes a Sábado)
              uiOutput("barra_dias_mapa"),

              # Mapa Satelital KMZ WebGL (Pantalla completa, giro por grados y sombreado de módulos)
              div(
                id = "acp-maplibre-wrap",
                style = "position:relative;width:100%;height:485px;border-radius:10px;overflow:hidden;border:1px solid #E2E8F0;background:#F1F5F9;",
                div(id = "acp-maplibre-el", style = "width:100%;height:100%;"),
                div(id = "acp-ml-tooltip", class = "kmz-tooltip"),
                div(
                  class = "kmz-controls",
                  style = "align-items:center;",
                  tags$button(type = "button", id = "btn-ml-sat", class = "kmz-btn", onclick = "acpToggleSatelite()", "Satélite"),
                  tags$button(type = "button", id = "btn-ml-mods", class = "kmz-btn", onclick = "acpToggleModulos()", "Módulos"),
                  div(
                    style = "display:inline-flex;align-items:center;gap:3px;background:rgba(255,255,255,0.94);border:1px solid #E2E8F0;border-radius:8px;padding:2px 5px;box-shadow:0 1px 2px rgba(15,23,42,0.05);",
                    tags$button(type = "button", class = "kmz-btn", style = "border:none;box-shadow:none;padding:2px 6px;", onclick = "acpStepBearing(-5)", "−5°"),
                    tags$input(id = "ml-deg-input", type = "number", min = "0", max = "360", step = "1", value = "57",
                               onchange = "acpSetBearing(this.value)",
                               style = "width:46px;text-align:center;border:none;background:transparent;font-size:12px;font-weight:700;color:#0F172A;font-variant-numeric:tabular-nums;outline:none;"),
                    tags$span(style = "font-size:11px;color:#64748B;margin-left:-4px;margin-right:2px;", "°"),
                    tags$button(type = "button", class = "kmz-btn", style = "border:none;box-shadow:none;padding:2px 6px;", onclick = "acpStepBearing(5)", "+5°")
                  ),
                  tags$button(type = "button", class = "kmz-btn", onclick = "acpRecenterMap()", "Centrar"),
                  tags$button(type = "button", id = "btn-ml-fs", class = "kmz-btn", onclick = "acpToggleFullscreen()", "Pantalla completa")
                ),
                div(id = "acp-ml-legend", class = "kmz-legend", style = "left:auto;right:12px;bottom:12px;")
              ),

              div(
                class = "benchmark-strip",
                span(HTML(paste0(
                  "<strong>Motor KMZ Satelital (WebGL MapLibre · 62.2°):</strong> ",
                  ACP_DB$kmz$benchmark$valvulas_productivas, " válvulas homologadas (",
                  ACP_DB$kmz$benchmark$cruce_variedad_ok, "/", ACP_DB$kmz$benchmark$valvulas_productivas,
                  " variedades) · RDS <strong>", ACP_DB$kmz$benchmark$rds_load_ms, " ms</strong>"
                ))),
                span(id = "acp-ml-bench", HTML("Render WebGL: <strong>listo</strong>"))
              )
            )
          ),

          # Columna Derecha Balanceada: Escenarios / Válvula Clickeada + Curva de Campaña
          column(
            width = 4,
            div(
              class = "surface-card",
              style = "margin-bottom:14px;",
              div(
                class = "card-head",
                style = "margin-bottom:8px;",
                div(
                  tags$h2(class = "card-title", textOutput("titulo_panel_derecho", inline = TRUE)),
                  tags$p(class = "card-subtitle", textOutput("subtitulo_panel_derecho", inline = TRUE))
                ),
                uiOutput("btn_volver_global_ui")
              ),
              uiOutput("panel_inspeccion_valvula")
            ),
            div(
              class = "surface-card",
              style = "margin-bottom:0;",
              div(
                class = "card-head",
                style = "margin-bottom:6px;",
                div(
                  tags$h2(class = "card-title", "Tendencia Semanal (Últimas 10 Semanas)"),
                  tags$p(class = "card-subtitle", "Proyección Oficial vs Cosecha Real vs Último Ajuste (t)")
                )
              ),
              plotlyOutput("plot_mini_curva", height = "235px")
            )
          )
        )
      ),

      # ========================================================================
      # PANEL 2: RENDIMIENTO Y FENOLOGÍA (LAYOUT EJECUTIVO BALANCEADO SIN ESPACIOS VACÍOS)
      # ========================================================================
      tabPanel(
        title = "Rendimiento y Fenología",
        value = "fenologia",

        # Nivel 1: Tira de 4 KPIs Fenológicos, Clima, Rendimiento y Empalme (misma altura)
        div(
          class = "kpi-grid",
          style = "margin-bottom:14px;",
          uiOutput("kpi_fenologia_clima"),
          div(class = "kpi-card", uiOutput("card_factor_floral")),
          div(class = "kpi-card", uiOutput("card_factor_rendimiento")),
          div(class = "kpi-card", uiOutput("card_empalme_conteo"))
        ),

        # Nivel 2: Fila Balanceada — Evolución de Rendimiento (8 cols) + Distribución Diaria (4 cols)
        fluidRow(
          column(
            width = 8,
            div(
              class = "surface-card",
              div(
                class = "card-head",
                div(
                  tags$h2(class = "card-title", "Evolución de Rendimiento, Conteo Floral y Clima"),
                  uiOutput("badge_agrupacion_feno", inline = TRUE)
                ),
                div(
                  style = "display:flex;gap:8px;align-items:center;flex-wrap:wrap;",
                  div(
                    class = "seg-switch",
                    radioButtons(
                      "feno_unidad", NULL, inline = TRUE,
                      choices = c("Kg" = "kg", "Kg/ha" = "kgha"),
                      selected = "kgha"
                    )
                  ),
                  actionButton(
                    "btn_abrir_modal_capas_feno",
                    label = uiOutput("ui_btn_capas_feno_label", inline = TRUE),
                    class = "btn-ghost-acp",
                    style = "display:inline-flex;align-items:center;gap:6px;font-weight:600;"
                  )
                )
              ),
              plotlyOutput("plot_feno_historico", height = "410px")
            )
          ),
          column(
            width = 4,
            div(
              class = "surface-card",
              div(
                class = "card-head",
                div(
                  tags$h2(class = "card-title", "Distribución Diaria (Lun–Sáb)"),
                  tags$p(class = "card-subtitle", "Participación por día en la semana seleccionada")
                )
              ),
              plotlyOutput("plot_dona_dias", height = "410px")
            )
          )
        ),

        # Nivel 3: Mapas de Calor Operativo y Temperaturas (encabezados en 1 sola línea alineados)
        fluidRow(
          column(
            width = 6,
            div(
              class = "surface-card",
              div(
                class = "card-head", style = "flex-wrap:nowrap;gap:10px;",
                div(
                  style = "min-width:0;",
                  tags$h2(class = "card-title", "Mapa de Calor Operativo (Últ. 12 Sem.)"),
                  tags$p(class = "card-subtitle", "Módulos 1..14.2 · Claro = bajo, Intenso = alto")
                ),
                div(
                  style = "flex-shrink:0;",
                  selectInput(
                    "hm_eval_metrica", NULL, width = "215px",
                    choices = c(
                      "Rendimiento Real (Kg/ha)"     = "rendimiento",
                      "Frecuencia de Cosecha (Días)" = "frecuencia",
                      "Conteo Floral (org/pl)"       = "floral",
                      "Conteo Fruto (frutos/pl)"     = "fruto"
                    ),
                    selected = "rendimiento"
                  )
                )
              ),
              plotlyOutput("hm_evaluaciones_modulo", height = "370px")
            )
          ),
          column(
            width = 6,
            div(
              class = "surface-card",
              div(
                class = "card-head", style = "flex-wrap:nowrap;gap:10px;",
                div(
                  style = "min-width:0;",
                  tags$h2(class = "card-title", "Mapa de Calor de Temperaturas (Últ. 12 Sem.)"),
                  tags$p(class = "card-subtitle", "Escala en °C · Estaciones F7 y F9")
                ),
                div(
                  style = "display:flex;gap:6px;align-items:center;flex-shrink:0;white-space:nowrap;",
                  selectInput("clima_zona_hm", NULL, width = "112px",
                              choices = c("Filtrado 9", "Filtrado 7"), selected = "Filtrado 9"),
                  div(
                    class = "seg-switch",
                    radioButtons("clima_modo_hm", NULL, inline = TRUE,
                                 choices = c("°C Obs." = "valor", "Δ °C Hist." = "delta"), selected = "delta")
                  )
                )
              ),
              plotlyOutput("hm_clima_estacion", height = "370px")
            )
          )
        )
      ),

      # ========================================================================
      # PANEL 3: RESUMEN & COMPARATIVO DE ESCENARIOS VS REAL (AGRUPABLE)
      # ========================================================================
      tabPanel(
        title = "Resumen & Comparativo de Escenarios",
        value = "comparativo",

        fluidRow(
          column(
            width = 6,
            div(
              class = "surface-card",
              div(
                class = "card-head",
                div(
                  tags$h2(class = "card-title", "Comparativo: Cada Escenario de Ajuste vs Real vs Proyección"),
                  tags$p(class = "card-subtitle", "Todos los ajustes guardados en la semana seleccionada frente al Real y Proyección (t)")
                )
              ),
              plotlyOutput("plot_escenarios_vs_real", height = "330px")
            )
          ),
          column(
            width = 6,
            div(
              class = "surface-card",
              div(
                class = "card-head",
                div(
                  tags$h2(class = "card-title", textOutput("titulo_resumen_agrupado", inline = TRUE)),
                  tags$p(class = "card-subtitle", "Proyección Oficial vs Último Ajuste vs Cosecha Real en toneladas")
                )
              ),
              plotlyOutput("plot_resumen_agrupado", height = "330px")
            )
          )
        ),

        fluidRow(
          column(
            width = 5,
            div(
              class = "surface-card",
              div(
                class = "card-head",
                div(
                  tags$h2(class = "card-title", "Historial de Escenarios Guardados (Solo Lectura)"),
                  tags$p(class = "card-subtitle", "Desviación de cada ajuste frente a la Proyección y al Real")
                )
              ),
              DTOutput("tbl_escenarios_semana")
            )
          ),
          column(
            width = 7,
            div(
              class = "surface-card",
              div(
                class = "card-head",
                div(
                  tags$h2(class = "card-title", "Tabla Resumen Agrupada (Indicadores Integrados)"),
                  tags$p(class = "card-subtitle", "Proyección, Real, Último Ajuste, Brecha %, Conteo Floral/Fruto y Maduración")
                )
              ),
              DTOutput("tbl_resumen_agrupado")
            )
          )
        )
      ),

      # ========================================================================
      # PANEL 4: ALERTAS DE DESTRABE Y SESGO DE PROYECCIÓN
      # ========================================================================
      tabPanel(
        title = "Alertas de Destrabe",
        value = "destrabe",

        div(
          class = "surface-card",
          div(
            class = "card-head",
            div(
              tags$h2(class = "card-title", "Alertas de Destrabe y Sesgo de Proyección"),
              tags$p(class = "card-subtitle", "Detección temprana de aceleración de maduración (stock verde), salto de fruta avanzada y sesgo de turnos hermanos (S-1)")
            ),
            selectInput(
              "filtro_nivel_destrabe", NULL, width = "240px",
              choices = c(
                "Todos los niveles"             = "todas",
                "Roja — Destrabe Nuevo"         = "ROJA_NUEVO",
                "Roja — Cola (ya cosechado)"    = "ROJA_COLA",
                "Alerta Ámbar"                  = "AMBAR",
                "Azul — Sobreproyección (Freno)" = "AZUL_SOBREPROY",
                "Normal"                        = "NORMAL"
              ),
              selected = "todas"
            )
          ),
          uiOutput("kpi_destrabe_strip")
        ),

        fluidRow(
          column(
            width = 6,
            div(
              class = "surface-card",
              div(
                class = "card-head",
                div(
                  tags$h2(class = "card-title", "1. Matriz de Presión de Stock Verde vs Caída Proyectada"),
                  tags$p(class = "card-subtitle", "Abajo-derecha: alto stock verde represado + proyección cayendo frente a Real S-1")
                )
              ),
              plotlyOutput("plot_destrabe_matriz", height = "350px")
            )
          ),
          column(
            width = 6,
            div(
              class = "surface-card",
              div(
                class = "card-head",
                div(
                  tags$h2(class = "card-title", "2. Semáforo de Sesgo en Turnos Hermanos (Error % S-1)"),
                  tags$p(class = "card-subtitle", "Error % (Real vs Proy en S-1) por Módulo Desagregado · Umbral ±20%")
                )
              ),
              plotlyOutput("plot_destrabe_hermanos", height = "350px")
            )
          )
        ),

        # Fila 2 (completa la grilla 2x2 de 4 sectores): Gráficos 3 y 4 siempre visibles
        fluidRow(
          column(
            width = 6,
            div(
              class = "surface-card",
              div(
                class = "card-head",
                div(
                  tags$h2(class = "card-title", textOutput("titulo_destrabe_g3", inline = TRUE)),
                  tags$p(class = "card-subtitle", "Evolución semanal de Fruto Verde, Fruta Avanzada (F1+F2+Crema+Madura) y Kg cosechados")
                )
              ),
              uiOutput("ui_destrabe_g3")
            )
          ),
          column(
            width = 6,
            div(
              class = "surface-card",
              div(
                class = "card-head",
                div(
                  tags$h2(class = "card-title", textOutput("titulo_destrabe_g4", inline = TRUE)),
                  tags$p(class = "card-subtitle", "Duración en días (Verde / Fase 1) vs Temperatura promedio de ventana y comparativo Re-Forecast")
                ),
                div(
                  class = "seg-switch",
                  radioButtons(
                    "filtro_fase_maduracion_destrabe", NULL, inline = TRUE,
                    choices = c("Verde" = "VERDE", "Fase 1" = "FASE1", "Verde + F1" = "VERDE_F1", "Las 3" = "TODAS"),
                    selected = "VERDE_F1"
                  )
                )
              ),
              uiOutput("ui_destrabe_g4")
            )
          )
        ),

        # Resumen técnico por turno (visible al seleccionar 1 Módulo o 1+ Turnos)
        uiOutput("ui_resumen_comportamiento_turnos")
      )
      ) # cierre tabsetPanel Dashboard
    ), # cierre conditionalPanel Dashboard

    # ==========================================================================
    # SECCIÓN 2: EVALUACIONES (CONTEO DE FRUTA — JORNALES, PLANTAS, CUMPLIMIENTO Y MAPA KMZ)
    # ==========================================================================
    conditionalPanel(
      condition = "input.nav_seccion == 'evaluaciones'",
      tabsetPanel(
        id = "eval_tabs",
        type = "tabs",
        tabPanel(
          title = "Conteo de Fruta",
          value = "eval_conteo",

          # Fila 1: 6 KPIs Operativos de Conteo (Jornales, Jornales/día, Plantas, Plantas/Válv, Plantas/Jornal, Cumplimiento)
          uiOutput("kpi_eval_conteo_strip"),

          # Fila 2: Mapa KMZ de Conteo (8 cols) + Jornales por Día & Frecuencia Acumulada (4 cols)
          fluidRow(
            column(
              width = 8,
              div(
                class = "surface-card",
                style = "margin-bottom:0;",
                div(
                  class = "card-head",
                  div(
                    tags$h2(class = "card-title", "Mapa Satelital KMZ — Evaluación de Conteo de Fruta"),
                    tags$p(class = "card-subtitle", "Cumplimiento de programación y órganos evaluados por válvula (módulos desagregados 9.1–14.2)")
                  ),
                  div(
                    style = "display:flex;align-items:center;gap:10px;flex-wrap:wrap;",
                    div(
                      class = "seg-switch",
                      radioButtons(
                        "eval_tipo_conteo", NULL, inline = TRUE,
                        choices = c("Todos" = "todos", "Fases" = "Conteo de Fases", "Flores" = "Conteo de Flores"),
                        selected = "todos"
                      )
                    ),
                    selectInput(
                      "eval_mapa_metrica", NULL, width = "255px",
                      choices = c(
                        "Estado de Cumplimiento" = "cumplimiento",
                        "Programación por Día (Colores Excel)" = "prog_dia",
                        "Total Órganos / Planta" = "Total_Org_Pl",
                        "Total Floral (Botón + Flor)" = "Total_Floral_n",
                        "Botones Florales" = "Botones_n",
                        "Flores" = "Flores_n",
                        "Bayas Pequeñas" = "Pequenas_n",
                        "Bayas Grandes Verdes" = "Verdes_n",
                        "Fase 1" = "Fase1_n",
                        "Fase 2" = "Fase2_n",
                        "Bayas Cremas" = "Cremas_n",
                        "Bayas Maduras" = "Maduras_n",
                        "Bayas Cosechables" = "Cosech_n",
                        "Yemas Hinchadas" = "Yemas_n",
                        "N° Puntos Evaluados" = "n_puntos"
                      ),
                      selected = "cumplimiento"
                    )
                  )
                ),
                div(
                  id = "eval-maplibre-wrap",
                  style = "position:relative;width:100%;height:500px;border-radius:10px;overflow:hidden;border:1px solid #E2E8F0;background:#F1F5F9;",
                  div(id = "eval-maplibre-el", style = "width:100%;height:100%;"),
                  div(id = "eval-ml-tooltip", class = "kmz-tooltip"),
                  div(
                    class = "kmz-controls",
                    style = "align-items:center;",
                    tags$button(type = "button", id = "btn-eval-sat", class = "kmz-btn", onclick = "acpToggleEvalSatelite()", "Satélite"),
                    tags$button(type = "button", id = "btn-eval-mods", class = "kmz-btn", onclick = "acpToggleEvalModulos()", "Módulos"),
                    div(
                      style = "display:inline-flex;align-items:center;gap:3px;background:rgba(255,255,255,0.94);border:1px solid #E2E8F0;border-radius:8px;padding:2px 5px;box-shadow:0 1px 2px rgba(15,23,42,0.05);",
                      tags$button(type = "button", class = "kmz-btn", style = "border:none;box-shadow:none;padding:2px 6px;", onclick = "acpStepEvalBearing(-5)", "−5°"),
                      tags$input(id = "eval-ml-deg-input", type = "number", min = "0", max = "360", step = "1", value = "57",
                                 onchange = "acpSetEvalBearing(this.value)",
                                 style = "width:46px;text-align:center;border:none;background:transparent;font-size:12px;font-weight:700;color:#0F172A;font-variant-numeric:tabular-nums;outline:none;"),
                      tags$span(style = "font-size:11px;color:#64748B;margin-left:-4px;margin-right:2px;", "°"),
                      tags$button(type = "button", class = "kmz-btn", style = "border:none;box-shadow:none;padding:2px 6px;", onclick = "acpStepEvalBearing(5)", "+5°")
                    ),
                    tags$button(type = "button", class = "kmz-btn", onclick = "acpRecenterEvalMap()", "Centrar"),
                    tags$button(type = "button", id = "btn-eval-fs", class = "kmz-btn", onclick = "acpToggleEvalFullscreen()", "Pantalla completa")
                  ),
                  div(id = "eval-ml-legend", class = "kmz-legend", style = "left:auto;right:12px;bottom:12px;")
                )
              )
            ),
            column(
              width = 4,
              div(
                class = "surface-card",
                style = "margin-bottom:14px;",
                div(
                  class = "card-head", style = "margin-bottom:6px;",
                  div(
                    tags$h2(class = "card-title", "Jornales por Día & Frecuencia Acumulada"),
                    tags$p(class = "card-subtitle", "Evaluadores activos por día y % acumulado semanal de plantas")
                  )
                ),
                plotlyOutput("plot_eval_jornales_dia", height = "255px")
              ),
              div(
                class = "surface-card",
                style = "margin-bottom:0;",
                div(
                  class = "card-head", style = "margin-bottom:6px;",
                  div(
                    tags$h2(class = "card-title", "Desglose Diario de Evaluación"),
                    tags$p(class = "card-subtitle", "Jornales, plantas, válvulas y frecuencia acumulada (%)")
                  )
                ),
                DTOutput("tbl_eval_conteo_diario")
              )
            )
          )
        )
      )
    )
  )
)

# ------------------------------------------------------------------------------
# SERVER
# ------------------------------------------------------------------------------
server <- function(input, output, session) {

  # Notificar al Splash Screen apenas termine el primer flush de datos y UI
  session$onFlushed(function() {
    session$sendCustomMessage("acp_splash_ready", list())
  }, once = TRUE)

  valvula_click_rv <- reactiveVal(NULL)

  observeEvent(input$btn_clear_click, {
    valvula_click_rv(NULL)
  })

  # Helpers de cascada estricta: Programa Comercial -> Módulo -> Turno -> Válvula -> Variedad
  sel_chr <- function(x) if (is.null(x) || length(x) == 0) character(0) else as.character(x)

  filtrar_cat_comercial <- function(df, com = NULL) {
    if (length(com) > 0) df <- df %>% filter(Programa %in% com | Breeder %in% com)
    df
  }

  fmt_choices_turno <- function(df) {
    t_num <- sort(unique(na.omit(suppressWarnings(as.integer(df$Turno)))))
    t_chr <- as.character(t_num)
    if (length(t_chr) > 0) setNames(t_chr, paste0("T", t_chr)) else character(0)
  }

  # Carga inicial de válvulas (server = TRUE para rendimiento)
  observeEvent(TRUE, once = TRUE, {
    valvs_init <- sort(unique(na.omit(ACP_DB$catalogo$codigo_norm)))
    updateSelectizeInput(session, "f_valvula", choices = valvs_init, selected = character(0), server = TRUE)
  })

  observeEvent(input$btn_limpiar_filtros, {
    valvs_all <- sort(unique(na.omit(ACP_DB$catalogo$codigo_norm)))
    updateSelectizeInput(session, "f_breeder", choices = CHOICES_COMERCIAL, selected = character(0), server = FALSE)
    updateSelectizeInput(session, "f_modulo", choices = CHOICES_MODULO, selected = character(0), server = FALSE)
    updateSelectizeInput(session, "f_turno", choices = setNames(CHOICES_TURNO, paste0("T", CHOICES_TURNO)), selected = character(0), server = FALSE)
    updateSelectizeInput(session, "f_valvula", choices = valvs_all, selected = character(0), server = TRUE)
    updateSelectizeInput(session, "f_variedad", choices = CHOICES_VARIEDAD, selected = character(0), server = FALSE)
    valvula_click_rv(NULL)
  })

  # 1. Programa Comercial -> actualiza Módulo, Turno, Válvula y Variedad
  observeEvent(input$f_breeder, ignoreNULL = FALSE, ignoreInit = TRUE, {
    df_c <- filtrar_cat_comercial(ACP_DB$catalogo, input$f_breeder)

    mods_disp <- ordenar_modulos_acp(df_c$Modulo)
    sel_m <- intersect(sel_chr(isolate(input$f_modulo)), mods_disp)
    updateSelectizeInput(session, "f_modulo", choices = mods_disp, selected = sel_m, server = FALSE)

    df_m <- if (length(sel_m) > 0) df_c %>% filter(Modulo %in% sel_m) else df_c
    t_choices <- fmt_choices_turno(df_m)
    sel_t <- intersect(sel_chr(isolate(input$f_turno)), unname(t_choices))
    updateSelectizeInput(session, "f_turno", choices = t_choices, selected = sel_t, server = FALSE)

    df_t <- if (length(sel_t) > 0) df_m %>% filter(as.character(Turno) %in% sel_t) else df_m
    valvs_disp <- sort(unique(na.omit(df_t$codigo_norm)))
    sel_v <- intersect(sel_chr(isolate(input$f_valvula)), valvs_disp)
    updateSelectizeInput(session, "f_valvula", choices = valvs_disp, selected = sel_v, server = TRUE)

    df_v <- if (length(sel_v) > 0) df_t %>% filter(codigo_norm %in% sel_v) else df_t
    vars_disp <- sort(unique(na.omit(df_v$Variedad)))
    sel_var <- intersect(sel_chr(isolate(input$f_variedad)), vars_disp)
    updateSelectizeInput(session, "f_variedad", choices = vars_disp, selected = sel_var, server = FALSE)
  })

  # 2. Módulo -> actualiza Turno, Válvula y Variedad (sin tocar Comercial ni Módulo)
  observeEvent(input$f_modulo, ignoreNULL = FALSE, ignoreInit = TRUE, {
    df_m <- filtrar_cat_comercial(ACP_DB$catalogo, isolate(input$f_breeder))
    if (length(input$f_modulo) > 0) df_m <- df_m %>% filter(Modulo %in% input$f_modulo)

    t_choices <- fmt_choices_turno(df_m)
    sel_t <- intersect(sel_chr(isolate(input$f_turno)), unname(t_choices))
    updateSelectizeInput(session, "f_turno", choices = t_choices, selected = sel_t, server = FALSE)

    df_t <- if (length(sel_t) > 0) df_m %>% filter(as.character(Turno) %in% sel_t) else df_m
    valvs_disp <- sort(unique(na.omit(df_t$codigo_norm)))
    sel_v <- intersect(sel_chr(isolate(input$f_valvula)), valvs_disp)
    updateSelectizeInput(session, "f_valvula", choices = valvs_disp, selected = sel_v, server = TRUE)

    df_v <- if (length(sel_v) > 0) df_t %>% filter(codigo_norm %in% sel_v) else df_t
    vars_disp <- sort(unique(na.omit(df_v$Variedad)))
    sel_var <- intersect(sel_chr(isolate(input$f_variedad)), vars_disp)
    updateSelectizeInput(session, "f_variedad", choices = vars_disp, selected = sel_var, server = FALSE)
  })

  # 3. Turno -> actualiza Válvula y Variedad (sin tocar Comercial, Módulo ni Turno)
  observeEvent(input$f_turno, ignoreNULL = FALSE, ignoreInit = TRUE, {
    df_t <- filtrar_cat_comercial(ACP_DB$catalogo, isolate(input$f_breeder))
    mods_act <- sel_chr(isolate(input$f_modulo))
    if (length(mods_act) > 0)      df_t <- df_t %>% filter(Modulo %in% mods_act)
    if (length(input$f_turno) > 0) df_t <- df_t %>% filter(as.character(Turno) %in% as.character(input$f_turno))

    valvs_disp <- sort(unique(na.omit(df_t$codigo_norm)))
    sel_v <- intersect(sel_chr(isolate(input$f_valvula)), valvs_disp)
    updateSelectizeInput(session, "f_valvula", choices = valvs_disp, selected = sel_v, server = TRUE)

    df_v <- if (length(sel_v) > 0) df_t %>% filter(codigo_norm %in% sel_v) else df_t
    vars_disp <- sort(unique(na.omit(df_v$Variedad)))
    sel_var <- intersect(sel_chr(isolate(input$f_variedad)), vars_disp)
    updateSelectizeInput(session, "f_variedad", choices = vars_disp, selected = sel_var, server = FALSE)
  })

  # 4. Válvula -> actualiza Variedad (sin tocar filtros superiores)
  observeEvent(input$f_valvula, ignoreNULL = FALSE, ignoreInit = TRUE, {
    df_v <- filtrar_cat_comercial(ACP_DB$catalogo, isolate(input$f_breeder))
    mods_act <- sel_chr(isolate(input$f_modulo))
    turs_act <- sel_chr(isolate(input$f_turno))
    if (length(mods_act) > 0)        df_v <- df_v %>% filter(Modulo %in% mods_act)
    if (length(turs_act) > 0)        df_v <- df_v %>% filter(as.character(Turno) %in% turs_act)
    if (length(input$f_valvula) > 0) df_v <- df_v %>% filter(codigo_norm %in% input$f_valvula)

    vars_disp <- sort(unique(na.omit(df_v$Variedad)))
    sel_var <- intersect(sel_chr(isolate(input$f_variedad)), vars_disp)
    updateSelectizeInput(session, "f_variedad", choices = vars_disp, selected = sel_var, server = FALSE)
  })

  filtrar_df <- function(df, has_valvula = TRUE) {
    if (is.null(df) || nrow(df) == 0) return(df)
    if (length(input$f_breeder) > 0) {
      has_b <- "Breeder" %in% names(df)
      has_p <- "Programa" %in% names(df)
      if (has_b && has_p) {
        df <- df %>% filter(Programa %in% input$f_breeder | Breeder %in% input$f_breeder)
      } else if (has_p) {
        df <- df %>% filter(Programa %in% input$f_breeder)
      } else if (has_b) {
        df <- df %>% filter(Breeder %in% input$f_breeder)
      }
    }
    if (length(input$f_modulo) > 0 && "Modulo" %in% names(df))     df <- df %>% filter(Modulo %in% input$f_modulo)
    if (length(input$f_turno) > 0 && "Turno" %in% names(df))       df <- df %>% filter(as.character(Turno) %in% as.character(input$f_turno))
    if (length(input$f_variedad) > 0 && "Variedad" %in% names(df)) df <- df %>% filter(Variedad %in% input$f_variedad)
    if (has_valvula && length(input$f_valvula) > 0 && "codigo_norm" %in% names(df)) {
      df <- df %>% filter(codigo_norm %in% input$f_valvula)
    }
    df
  }

  sem_sel <- reactive({ suppressWarnings(as.integer(input$f_semana)) })

  # ----------------------------------------------------------------------------
  # MODAL "AGRUPAR POR DIMENSIONES" (MISMO PATRÓN EMIL KOWALSKI DE AJUSTE SEMANAL)
  # ----------------------------------------------------------------------------
  dims_catalogo_agrupar <- list(
    list(id = "Programa", label = "Programa Comercial", desc = "Detalle comercial Orgánico vs Convencional (OZ Blue, North Bay, Hortifrut, ACP, Planasa)"),
    list(id = "Breeder",  label = "Breeder / Obtentor", desc = "Agrupación por obtentor (North Bay, Hortifrut, OZ Blue, Planasa, ACP, Test Block)"),
    list(id = "Modulo",   label = "Módulo (Desagregado)", desc = "Módulos 1..14.2 incluyendo 9.1, 9.2, 11.1, 11.2, 13.1–14.2"),
    list(id = "Turno",    label = "Turno",              desc = "Turno de riego específico"),
    list(id = "Variedad", label = "Variedad",           desc = "Variedad de arándano"),
    list(id = "Valvula",  label = "Válvula",            desc = "Nivel máximo de desglose por válvula individual")
  )
  dims_ids_validos <- vapply(dims_catalogo_agrupar, function(x) x$id, character(1))
  dims_lbl_map     <- setNames(vapply(dims_catalogo_agrupar, function(x) x$label, character(1)), dims_ids_validos)

  rv_dims_agrupar <- reactiveVal(c("Programa"))
  rv_dims_draft   <- reactiveVal(c("Programa"))

  grp_cols <- reactive({
    d <- rv_dims_agrupar()
    if (is.null(d) || length(d) == 0) "Programa" else intersect(dims_ids_validos, d)
  })

  grp_label <- reactive({
    cols <- grp_cols()
    lbls <- ifelse(cols %in% names(dims_lbl_map), unname(dims_lbl_map[cols]), cols)
    paste(lbls, collapse = " + ")
  })

  output$ui_btn_agrupar_label <- renderUI({
    n_act <- length(grp_cols())
    tagList(
      span("Agrupar por Dimensiones"),
      span(style = "background:#EFF6FF;color:#1D4ED8;border:1px solid #BFDBFE;border-radius:999px;padding:1px 7px;font-size:11px;font-weight:700;",
           sprintf("%d/%d", n_act, length(dims_ids_validos)))
    )
  })

  observeEvent(input$btn_abrir_modal_agrupar, {
    rv_dims_draft(rv_dims_agrupar())
    showModal(modalDialog(
      title = div(
        div(style = "font-size:15px;font-weight:700;color:#0F172A;", "Agrupar por Dimensiones"),
        div(style = "font-size:11.5px;color:#64748B;margin-top:2px;", "Selecciona una o más dimensiones para consolidar los gráficos y tablas de resumen")
      ),
      size = "m",
      easyClose = TRUE,
      footer = tagList(
        modalButton("Cancelar"),
        actionButton("btn_confirmar_agrupar", "Aplicar",
                     style = "background:#0F172A;color:#FFFFFF;font-weight:600;border-radius:8px;border:none;padding:7px 20px;font-size:12.5px;cursor:pointer;")
      ),
      div(
        div(
          style = "display:flex;justify-content:space-between;align-items:center;margin-bottom:12px;flex-wrap:wrap;gap:6px;",
          tags$span(style = "font-size:12px;font-weight:600;color:#64748B;", "Atajos rápidos:"),
          div(
            style = "display:flex;gap:6px;flex-wrap:wrap;",
            actionButton("btn_grp_breeder", "Programa Comercial", class = "btn-ghost-acp"),
            actionButton("btn_grp_modulo",  "Módulo", class = "btn-ghost-acp"),
            actionButton("btn_grp_turno",   "Turno", class = "btn-ghost-acp"),
            actionButton("btn_grp_var",     "Variedad", class = "btn-ghost-acp"),
            actionButton("btn_grp_mod_var", "Módulo + Variedad", class = "btn-ghost-acp"),
            actionButton("btn_grp_all",     "Todas (6)", class = "btn-ghost-acp")
          )
        ),
        uiOutput("ui_modal_agrupar_switches")
      )
    ))
  })

  output$ui_modal_agrupar_switches <- renderUI({
    cur <- rv_dims_draft()
    div(
      class = "ek-dim-list",
      lapply(dims_catalogo_agrupar, function(d) {
        on <- d$id %in% cur
        div(
          class = paste("ek-dim-row", if (on) "is-on" else ""),
          onclick = sprintf("Shiny.setInputValue('toggle_dim_agrupar', '%s', {priority: 'event'})", d$id),
          div(
            div(class = "ek-dim-title", d$label),
            div(class = "ek-dim-desc", d$desc)
          ),
          div(
            class = "ek-switch-track",
            div(class = "ek-switch-thumb")
          )
        )
      })
    )
  })

  observeEvent(input$toggle_dim_agrupar, {
    dim_id <- input$toggle_dim_agrupar
    cur <- rv_dims_draft()
    if (dim_id %in% cur) {
      nxt <- setdiff(cur, dim_id)
      if (length(nxt) == 0) {
        showNotification("Debe mantener al menos 1 dimensión activa.", type = "warning", duration = 2.5)
        return()
      }
      rv_dims_draft(nxt)
    } else {
      rv_dims_draft(intersect(dims_ids_validos, c(cur, dim_id)))
    }
  })

  observeEvent(input$btn_grp_breeder, { rv_dims_draft(c("Programa")) })
  observeEvent(input$btn_grp_modulo,  { rv_dims_draft(c("Modulo")) })
  observeEvent(input$btn_grp_turno,   { rv_dims_draft(c("Modulo", "Turno")) })
  observeEvent(input$btn_grp_var,     { rv_dims_draft(c("Variedad")) })
  observeEvent(input$btn_grp_mod_var, { rv_dims_draft(c("Modulo", "Variedad")) })
  observeEvent(input$btn_grp_all,     { rv_dims_draft(dims_ids_validos) })

  observeEvent(input$btn_confirmar_agrupar, {
    sel <- rv_dims_draft()
    if (is.null(sel) || length(sel) == 0) {
      showNotification("Debe mantener al menos 1 dimensión activa en 'Agrupar por'.", type = "warning", duration = 3)
      return()
    }
    rv_dims_agrupar(intersect(dims_ids_validos, sel))
    removeModal()
  })

  kmz_filtrado <- reactive({ filtrar_df(ACP_DB$kmz$meta %>% filter(es_valvula), has_valvula = TRUE) })
  # Válvulas únicas (deduplica polígonos partidos por calles en M9.1 y M4 para no duplicar hectáreas ni conteo)
  kmz_valvulas_unicas <- reactive({ kmz_filtrado() %>% distinct(codigo_norm, .keep_all = TRUE) })
  cosecha_2026_f <- reactive({ filtrar_df(ACP_DB$cosecha %>% filter(Campana == 2026), has_valvula = TRUE) })
  ajustes_2026_f <- reactive({ filtrar_df(ACP_DB$ajustes_valvula %>% filter(Campana == 2026), has_valvula = TRUE) })
  ajustes_ed_2026_f <- reactive({
    df <- filtrar_df(ACP_DB$ajustes_ediciones %>% filter(Campana == 2026), has_valvula = FALSE)
    if (length(input$f_valvula) > 0) {
      mt_sel <- ACP_DB$catalogo %>% filter(codigo_norm %in% input$f_valvula) %>% distinct(Modulo, Turno)
      df <- df %>% semi_join(mt_sel, by = c("Modulo", "Turno"))
    }
    df
  })
  conteo_2026_f <- reactive({ filtrar_df(ACP_DB$conteo %>% filter(Campana == 2026), has_valvula = TRUE) })
  maduracion_f <- reactive({
    df_mv <- filtrar_df(ACP_DB$maduracion_mv_cal, has_valvula = FALSE)
    if (nrow(df_mv) > 0) df_mv else filtrar_df(ACP_DB$maduracion_dias, has_valvula = FALSE)
  })
  maduracion_turno_f <- reactive({ filtrar_df(ACP_DB$maduracion_turno_cal, has_valvula = FALSE) })
  conciliacion_f <- reactive({ filtrar_df(ACP_DB$conciliacion, has_valvula = TRUE) })
  frecuencia_f   <- reactive({ filtrar_df(ACP_DB$frecuencia, has_valvula = TRUE) })
  frec_obj_f     <- reactive({ filtrar_df(ACP_DB$frecuencia_obj, has_valvula = FALSE) })

  proy_2026_f <- reactive({
    df <- filtrar_df(ACP_DB$proyecciones %>% filter(Campana == 2026), has_valvula = FALSE)
    if (length(input$f_valvula) > 0) {
      mt_sel <- ACP_DB$catalogo %>% filter(codigo_norm %in% input$f_valvula) %>% distinct(Modulo, Turno)
      df <- df %>% semi_join(mt_sel, by = c("Modulo", "Turno"))
    }
    df
  })

  output$badge_alcance_filtro <- renderUI({
    k <- kmz_valvulas_unicas()
    span(class = "status-pill tabular", style = "padding:3px 9px;font-size:11px;",
         paste0(nrow(k), " válvulas · ", fmt_num(sum(k$Area_Ha, na.rm = TRUE), 1), " ha"))
  })

  # ----------------------------------------------------------------------------
  # MAPA SATELITAL KMZ (SWITCH RUTA REAL <-> RUTA PROYECTADA + EVALUACIONES)
  # ----------------------------------------------------------------------------
  datos_mapa_capa <- reactive({
    s <- sem_sel()
    capa <- input$mapa_capa
    modo_ruta <- input$switch_ruta_mapa
    meta_all <- ACP_DB$kmz$meta
    ids_activos <- kmz_filtrado()$codigo_norm

    val_df <- tibble(codigo_norm = character(), valor = numeric(), dia = character(), cells = character(), extra = character())
    label <- ""; unit <- ""; palette <- "emerald"; es_dia <- FALSE

    # Construye 10 franjas respetando cells_str si existe, o convirtiendo Ha específicas por día / Area_Ha
    parse_cells_10 <- function(cstr, dia_fb = NA_character_, ha_dias = NULL, area_ha = NA_real_) {
      if (length(cstr) == 0 && length(dia_fb) == 0) return(character(0))
      if (length(cstr) == 1 && !is.na(cstr) && nzchar(trimws(cstr))) {
        toks <- strsplit(cstr, ",", fixed = TRUE)[[1]]
        toks <- trimws(tolower(toks))
        if (length(toks) < 10) toks <- c(toks, rep("", 10 - length(toks)))
        toks <- toks[1:10]
        toks[toks %in% c("none", "0", "na")] <- ""
        if (any(nzchar(toks))) return(paste(toks, collapse = ","))
      }
      # Si ingresaron Ha específicas por día (sin cells_str), calcular proporción exacta sobre Area_Ha
      if (!is.null(ha_dias) && length(ha_dias) == 6 && any(is.finite(ha_dias) & ha_dias > 0)) {
        denom <- if (length(area_ha) == 1 && is.finite(area_ha) && area_ha > 0) area_ha else sum(ha_dias, na.rm = TRUE)
        if (is.finite(denom) && denom > 0) {
          dias_n <- c("lunes", "martes", "miércoles", "jueves", "viernes", "sábado")
          out_v <- character(0)
          for (k in seq_along(ha_dias)) {
            if (is.finite(ha_dias[k]) && ha_dias[k] > 0) {
              n_sl <- max(1L, as.integer(round((ha_dias[k] / denom) * 10)))
              out_v <- c(out_v, rep(dias_n[k], n_sl))
            }
          }
          if (length(out_v) > 10) out_v <- out_v[1:10]
          if (length(out_v) < 10) out_v <- c(out_v, rep("", 10 - length(out_v)))
          return(paste(out_v, collapse = ","))
        }
      }
      if (length(dia_fb) == 1 && !is.na(dia_fb) && nzchar(dia_fb)) {
        return(paste(rep(tolower(dia_fb), 10), collapse = ","))
      }
      ""
    }

    # Combina franjas reales con Ha específicas proyectadas por día (soporta parciales y 2+ días proyectados)
    combinar_cells_proy <- function(cells_real_str, dias_p_vec, ha_p_vec, area_ha) {
      if (length(cells_real_str) == 0 && length(dias_p_vec) == 0) return(character(0))
      base_v <- if (length(cells_real_str) == 1 && !is.na(cells_real_str) && nzchar(cells_real_str)) {
        t <- strsplit(cells_real_str, ",", fixed = TRUE)[[1]]
        if (length(t) < 10) t <- c(t, rep("", 10 - length(t)))
        t[1:10]
      } else {
        rep("", 10)
      }
      if (!is.null(dias_p_vec) && length(dias_p_vec) > 0) {
        vacios <- which(!nzchar(trimws(base_v)))
        if (length(vacios) > 0) {
          pos <- 1L
          tot_ha_p <- sum(ha_p_vec, na.rm = TRUE)
          for (k in seq_along(dias_p_vec)) {
            if (pos > length(vacios)) break
            dp <- tolower(dias_p_vec[k])
            hk <- if (length(ha_p_vec) >= k && is.finite(ha_p_vec[k])) ha_p_vec[k] else 0
            if (length(area_ha) == 1 && is.finite(area_ha) && area_ha > 0 && hk > 0) {
              n_sl <- max(1L, as.integer(round((hk / area_ha) * 10)))
            } else if (is.finite(tot_ha_p) && tot_ha_p > 0 && hk > 0) {
              n_sl <- max(1L, as.integer(round((hk / tot_ha_p) * length(vacios))))
            } else {
              n_sl <- length(vacios) - pos + 1L
            }
            take <- min(n_sl, length(vacios) - pos + 1L)
            base_v[vacios[pos:(pos + take - 1L)]] <- dp
            pos <- pos + take
          }
        }
      }
      paste(base_v, collapse = ",")
    }

    resumen_cells_txt <- function(cstr) {
      if (length(cstr) == 0) return(character(0))
      if (length(cstr) > 1) return(vapply(cstr, resumen_cells_txt, character(1)))
      if (is.na(cstr) || !nzchar(cstr)) return("")
      toks <- strsplit(cstr, ",", fixed = TRUE)[[1]]
      toks <- toks[nzchar(trimws(toks))]
      if (length(toks) == 0) return("")
      tb <- table(toks)
      paste(paste0(tools::toTitleCase(names(tb)), " ", as.integer(tb) * 10, "%"), collapse = " + ")
    }

    if (capa == "ruta_dia") {
      es_dia <- TRUE
      unit <- "kg"
      pas_sel <- suppressWarnings(as.integer(if (!is.null(input$switch_pasada_mapa)) input$switch_pasada_mapa else "1"))
      pas_lbl <- paste0(pas_sel, "ª Pasada")

      # Ruta Real filtrada por Pasada (1ª o 2ª) conservando cells_str (10 celdas de 10%)
      if (nrow(ACP_DB$ruta_pasadas) > 0) {
        rp_s <- ACP_DB$ruta_pasadas %>%
          filter(Semana == s, Num_Pasada == pas_sel, !is.na(codigo_norm))
        sap_s <- ACP_DB$conciliacion %>%
          filter(Semana == s, !is.na(codigo_norm)) %>%
          select(codigo_norm, Kg_SAP, Estado_Conciliacion)
        area_kmz <- meta_all %>% filter(es_valvula) %>% group_by(codigo_norm) %>%
          summarise(Area_K = mean(Area_Ha, na.rm = TRUE), .groups = "drop")
        real_dia <- if (nrow(rp_s) > 0) {
          rp_s %>%
            left_join(sap_s, by = "codigo_norm") %>%
            left_join(area_kmz, by = "codigo_norm") %>%
            rowwise() %>%
            mutate(
              dia_r   = normalizar_dia_sem(Dia_Ruta),
              kg_r    = ifelse(pas_sel == 2L, coalesce(Kg_Ruta, Kg_SAP, 0), coalesce(Kg_SAP, Kg_Ruta, 0)),
              ha_r    = Ha_Ruta,
              cells_r = parse_cells_10(cells_str, dia_r, c(Ha_Lun, Ha_Mar, Ha_Mie, Ha_Jue, Ha_Vie, Ha_Sab), Area_K),
              est_r   = coalesce(Estado_Conciliacion, "Ruta Campo")
            ) %>%
            ungroup() %>%
            filter(!is.na(dia_r) | nzchar(cells_r)) %>%
            select(codigo_norm, dia_r, kg_r, ha_r, Area_K, cells_r, est_r)
        } else {
          tibble(codigo_norm = character(), dia_r = character(), kg_r = numeric(),
                 ha_r = numeric(), Area_K = numeric(), cells_r = character(), est_r = character())
        }
      } else {
        real_dia <- ACP_DB$conciliacion %>%
          filter(Semana == s, !is.na(codigo_norm), !is.na(Dia_Real)) %>%
          rowwise() %>%
          mutate(dia_r = normalizar_dia_sem(Dia_Real), cells_r = parse_cells_10(NA_character_, dia_r)) %>%
          ungroup() %>%
          transmute(codigo_norm, dia_r, kg_r = Kg_SAP, ha_r = Ha_Ruta, Area_K = Area_Ref, cells_r, est_r = Estado_Conciliacion)
      }

      # Ruta Proyectada / Último Ajuste filtrado por Pasada (1ª o 2ª), preservando todos los días y Ha_Asignada
      aj_s <- ACP_DB$ajustes_valvula %>%
        filter(Campana == 2026, Semana == s, Num_Pasada == pas_sel, !is.na(codigo_norm))
      proy_dia <- tibble(codigo_norm = character(), dia_p = character(), kg_p = numeric(), ha_p = numeric(),
                         dias_p_list = list(), ha_p_list = list(), esc_p = character())
      if (nrow(aj_s) > 0) {
        ult_id <- aj_s %>% group_by(Escenario_ID) %>% summarise(f = max(Fecha_Ajuste_Esc, na.rm = TRUE), .groups = "drop") %>%
          arrange(desc(f)) %>% slice(1) %>% pull(Escenario_ID)
        proy_dia <- aj_s %>%
          filter(Escenario_ID == ult_id) %>%
          mutate(dia_clean = normalizar_dia_sem(Dia_Asignado)) %>%
          filter(!is.na(dia_clean)) %>%
          group_by(codigo_norm, dia_clean) %>%
          summarise(kg_d = sum(Kg_Asignado, na.rm = TRUE), ha_d = sum(Ha_Asignada, na.rm = TRUE),
                    esc_p = first(Escenario_Nombre), .groups = "drop") %>%
          group_by(codigo_norm) %>%
          summarise(
            dia_p = dia_clean[which.max(kg_d)],
            kg_p  = sum(kg_d, na.rm = TRUE),
            ha_p  = sum(ha_d, na.rm = TRUE),
            dias_p_list = list(dia_clean),
            ha_p_list   = list(ha_d),
            esc_p = first(esc_p),
            .groups = "drop"
          )
      }

      if (identical(modo_ruta, "real")) {
        label <- paste0("Ruta Real (", pas_lbl, ") · S", s)
        if (nrow(real_dia) > 0) {
          val_df <- real_dia %>%
            rowwise() %>%
            mutate(
              pct_txt = resumen_cells_txt(cells_r),
              ha_pct  = if (length(Area_K) == 1 && is.finite(Area_K) && Area_K > 0) paste0(" (", fmt_num(pmin(100, ha_r / Area_K * 100), 0), "%)") else "",
              extra = paste0(pas_lbl, " · ", ifelse(nzchar(pct_txt), pct_txt, dia_r),
                             " · ", fmt_num(kg_r, 0), " kg · ", fmt_num(ha_r, 2), " ha", ha_pct)
            ) %>%
            ungroup() %>%
            transmute(codigo_norm, valor = kg_r, dia = dia_r, cells = cells_r, extra)
        }
      } else {
        label <- paste0("Ruta Proyectada (", pas_lbl, ") · S", s)
        area_kmz2 <- meta_all %>% filter(es_valvula) %>% group_by(codigo_norm) %>%
          summarise(Area_M = mean(Area_Ha, na.rm = TRUE), .groups = "drop")
        joined_rp <- full_join(real_dia, proy_dia, by = "codigo_norm") %>%
          left_join(area_kmz2, by = "codigo_norm")
        if (nrow(joined_rp) > 0) {
          val_df <- joined_rp %>%
            rowwise() %>%
            mutate(
              dia = coalesce(dia_p, dia_r),
              valor = coalesce(kg_r, 0) + coalesce(kg_p, 0),
              area_use = coalesce(Area_M, Area_K),
              cells = combinar_cells_proy(cells_r, dias_p_list, ha_p_list, area_use),
              pct_txt = resumen_cells_txt(cells),
              extra = paste0(pas_lbl, " · ", pct_txt, " · Real: ", fmt_num(coalesce(kg_r, 0), 0),
                             " kg (", fmt_num(coalesce(ha_r, 0), 2), " ha) · Proy: ",
                             fmt_num(coalesce(kg_p, 0), 0), " kg (", fmt_num(coalesce(ha_p, 0), 2), " ha)")
            ) %>%
            ungroup() %>%
            select(codigo_norm, valor, dia, cells, extra)
        }
      }

    } else if (capa == "real_kgha") {
      label <- paste0("Rendimiento Real SAP × Ruta · S", s)
      unit <- "kg/ha"; palette <- "emerald"
      conc_s <- ACP_DB$conciliacion %>% filter(Semana == s, !is.na(codigo_norm))
      val_df <- conc_s %>%
        mutate(valor = Rend_SAP_Ruta, dia = NA_character_,
               extra = paste0("SAP: ", fmt_num(Kg_SAP, 0), " kg · Ruta: ", fmt_num(Ha_Ruta, 2), " ha (", fmt_num(Avance_Pct, 0), "%)")) %>%
        select(codigo_norm, valor, dia, extra)

    } else if (capa == "acum_kgha") {
      label <- paste0("Rendimiento Acumulado Campaña (hasta S", s, ")")
      unit <- "kg/ha"; palette <- "emerald"
      ord_s <- orden_semana_campana(s)
      kg_acum <- ACP_DB$cosecha %>%
        filter(Campana == 2026, !is.na(codigo_norm), orden_semana_campana(Semana) <= ord_s) %>%
        group_by(codigo_norm) %>%
        summarise(kg_tot = sum(Kg_Total, na.rm = TRUE), n_sems = n_distinct(Semana), .groups = "drop")
      val_df <- meta_all %>%
        filter(es_valvula) %>%
        distinct(codigo_norm, .keep_all = TRUE) %>%
        select(codigo_norm, Area_Ha) %>%
        inner_join(kg_acum, by = "codigo_norm") %>%
        mutate(
          valor = ifelse(!is.na(Area_Ha) & Area_Ha > 0, kg_tot / Area_Ha, NA_real_),
          dia   = NA_character_,
          extra = paste0("Acum: ", fmt_num(kg_tot / 1000, 1), " t (", fmt_num(kg_tot, 0), " kg) · ",
                         fmt_num(Area_Ha, 2), " ha · ", n_sems, " sem.")
        ) %>%
        select(codigo_norm, valor, dia, extra)

    } else if (capa == "avance_ruta") {
      label <- paste0("Avance Físico Ruta · S", s)
      unit <- "%"; palette <- "blue"
      val_df <- ACP_DB$conciliacion %>%
        filter(Semana == s, !is.na(codigo_norm), Ha_Ruta > 0) %>%
        mutate(valor = Avance_Pct, dia = NA_character_,
               extra = paste0("Ha Ruta: ", fmt_num(Ha_Ruta, 2), " ha · SAP: ", fmt_num(Kg_SAP, 0), " kg")) %>%
        select(codigo_norm, valor, dia, extra)

    } else if (capa == "destrabe_score") {
      label <- paste0("Alertas de Destrabe (Score 0–100) · S", s)
      unit <- "pts"; palette <- "thermal"
      dd <- destrabe_df()
      if (nrow(dd) > 0) {
        val_df <- meta_all %>%
          filter(es_valvula) %>%
          left_join(dd %>% group_by(Modulo, Turno) %>%
                      summarise(valor = max(Score, na.rm = TRUE),
                                niv = first(Nivel_Label),
                                v_pl = mean(Verde_Pl, na.rm = TRUE), .groups = "drop"),
                    by = c("Modulo", "Turno")) %>%
          mutate(dia = NA_character_,
                 extra = paste0(coalesce(niv, "Normal"), " · Stock Verde: ", fmt_num(v_pl, 0), "/pl")) %>%
          select(codigo_norm, valor, dia, extra)
      }

    } else if (capa == "proy_kgha") {
      label <- paste0("Proyección Semanal · S", s)
      unit <- "kg/ha"; palette <- "blue"
      proy_mt <- ACP_DB$proyecciones %>% filter(Campana == 2026, Semana == s) %>%
        group_by(Modulo, Turno) %>% summarise(kg_p = sum(Kg_Proy, na.rm = TRUE), .groups = "drop")
      area_mt <- meta_all %>% filter(es_valvula) %>%
        distinct(codigo_norm, .keep_all = TRUE) %>%
        group_by(Modulo, Turno) %>% summarise(ha_mt = sum(Area_Ha, na.rm = TRUE), .groups = "drop")
      val_df <- meta_all %>% filter(es_valvula) %>%
        left_join(proy_mt, by = c("Modulo", "Turno")) %>%
        left_join(area_mt, by = c("Modulo", "Turno")) %>%
        mutate(valor = ifelse(!is.na(ha_mt) & ha_mt > 0 & !is.na(kg_p), kg_p / ha_mt, NA_real_),
               dia = NA_character_, extra = paste0("Proy Turno: ", fmt_num(kg_p, 0), " kg")) %>%
        select(codigo_norm, valor, dia, extra)

    } else if (capa == "conteo_floral") {
      label <- "Conteo Floral (Botón + Flor)"
      unit <- "org/pl"; palette <- "amber"
      cnt <- ACP_DB$conteo %>% filter(Campana == 2026, Semana <= s, !is.na(codigo_norm))
      if (nrow(cnt) > 0) {
        us <- max(cnt$Semana, na.rm = TRUE)
        val_df <- cnt %>% filter(Semana == us) %>% group_by(codigo_norm) %>%
          summarise(valor = mean(Total_Floral_Pl, na.rm = TRUE),
                    b = mean(Boton_Pl, na.rm = TRUE), fl = mean(Flor_Pl, na.rm = TRUE), .groups = "drop") %>%
          mutate(dia = NA_character_, extra = paste0("S", us, " · Botón: ", fmt_num(b, 1), " · Flor: ", fmt_num(fl, 1))) %>%
          select(codigo_norm, valor, dia, extra)
      }

    } else if (capa == "conteo_fruto") {
      label <- "Conteo Fruto Total"
      unit <- "frut/pl"; palette <- "emerald"
      cnt <- ACP_DB$conteo %>% filter(Campana == 2026, Semana <= s, !is.na(codigo_norm))
      if (nrow(cnt) > 0) {
        us <- max(cnt$Semana, na.rm = TRUE)
        val_df <- cnt %>% filter(Semana == us) %>% group_by(codigo_norm) %>%
          summarise(valor = mean(Total_Fruto_Pl, na.rm = TRUE),
                    v = mean(Verde_Pl, na.rm = TRUE), m = mean(Madura_Pl, na.rm = TRUE), .groups = "drop") %>%
          mutate(dia = NA_character_, extra = paste0("S", us, " · Verde: ", fmt_num(v, 1), " · Madura: ", fmt_num(m, 1))) %>%
          select(codigo_norm, valor, dia, extra)
      }

    } else if (capa == "frec_dias") {
      label <- paste0("Frecuencia de Cosecha · S", s)
      unit <- "días"; palette <- "amber"
      fr_s <- ACP_DB$frecuencia %>% filter(Semana <= s, !is.na(codigo_norm))
      if (nrow(fr_s) > 0) {
        val_df <- fr_s %>%
          group_by(codigo_norm) %>%
          arrange(desc(Semana)) %>%
          slice(1) %>%
          ungroup() %>%
          transmute(
            codigo_norm,
            valor = Frec_Dias,
            dia = NA_character_,
            extra = paste0("Últ. vuelta S", Semana, " · Intervalo: ", fmt_num(Frec_Dias, 1), " días")
          )
      }

    } else if (capa == "maduracion_dias") {
      label <- "Días de Maduración"
      unit <- "días"; palette <- "violet"
      val_df <- meta_all %>% filter(es_valvula) %>%
        left_join(ACP_DB$maduracion_dias %>% group_by(Modulo, Variedad) %>%
                    summarise(valor = mean(Dias_Maduracion, na.rm = TRUE), .groups = "drop"),
                  by = c("Modulo", "Variedad")) %>%
        mutate(dia = NA_character_, extra = paste0("Módulo ", Modulo, " · ", Variedad)) %>%
        select(codigo_norm, valor, dia, extra)

    } else if (capa %in% c("temp_media", "temp_anomalia")) {
      es_anom <- capa == "temp_anomalia"
      label <- if (es_anom) paste0("Anomalía Térmica · S", s) else paste0("Temperatura Media · S", s)
      unit <- "°C"; palette <- "thermal"
      cl_z <- ACP_DB$clima %>% filter(Semana == s, Variable == "Temperatura promedio")
      if (nrow(cl_z) == 0) cl_z <- ACP_DB$clima %>% filter(Semana == max(Semana, na.rm = TRUE), Variable == "Temperatura promedio")
      cl_z <- cl_z %>% group_by(Zona) %>% summarise(v_obs = mean(Valor, na.rm = TRUE), v_del = mean(Delta_Hist, na.rm = TRUE), .groups = "drop")
      val_df <- meta_all %>% filter(es_valvula) %>%
        left_join(cl_z, by = c("Zona_Clima" = "Zona")) %>%
        mutate(valor = if (es_anom) v_del else v_obs, dia = NA_character_,
               extra = paste0("Estación ", Zona_Clima, " · Obs: ", fmt_num(v_obs, 1), "°C (Δ ", fmt_num(v_del, 1), "°C)")) %>%
        select(codigo_norm, valor, dia, extra)
    }

    if (!("cells" %in% names(val_df))) val_df$cells <- NA_character_

    val_df <- val_df %>%
      filter(!is.na(codigo_norm)) %>%
      group_by(codigo_norm) %>%
      summarise(valor = mean(valor, na.rm = TRUE), dia = first(na.omit(dia)),
                cells = first(na.omit(cells)), extra = first(extra), .groups = "drop") %>%
      mutate(valor = ifelse(is.nan(valor), NA_real_, valor))

    joined <- meta_all %>%
      left_join(val_df, by = "codigo_norm") %>%
      mutate(dim = es_valvula & !(codigo_norm %in% ids_activos))

    # Agrupación dinámica del mapa según "Agrupar por Dimensiones" (para todas las capas numéricas/divisibles; excluye Ruta por Día y Válvula)
    cols_g_map <- intersect(grp_cols(), c("Programa", "Breeder", "Modulo", "Turno", "Variedad"))
    # Si se agrupa solo por Turno sin Módulo, emparejar con Módulo en el mapa para no mezclar T1 de distintos módulos
    if ("Turno" %in% cols_g_map && !("Modulo" %in% cols_g_map)) {
      cols_g_map <- unique(c("Modulo", cols_g_map))
    }
    es_agrupado_mapa <- !isTRUE(es_dia) && !("Valvula" %in% grp_cols()) && length(cols_g_map) > 0
    group_overlay <- NULL

    if (es_agrupado_mapa) {
      joined$.grp_key <- ifelse(
        joined$es_valvula,
        do.call(paste, c(lapply(cols_g_map, function(c) as.character(joined[[c]])), list(sep = "||"))),
        NA_character_
      )
      joined$.grp_lbl <- ifelse(joined$es_valvula, formatear_etiqueta_grupo_kmz(joined, cols_g_map), NA_character_)

      # Calcular métrica agregada del grupo sobre válvulas activas únicas (sin duplicar sub-polígonos)
      act_unq <- joined %>%
        filter(es_valvula, !dim, !is.na(.grp_key)) %>%
        distinct(codigo_norm, .keep_all = TRUE)

      usa_peso_ha <- capa %in% c("real_kgha", "acum_kgha", "avance_ruta", "proy_kgha")
      usa_max_val <- capa == "destrabe_score"

      grp_stats <- act_unq %>%
        group_by(.grp_key, .grp_lbl) %>%
        summarise(
          n_valv_g = n(),
          ha_tot_g = sum(Area_Ha, na.rm = TRUE),
          val_grp  = if (usa_peso_ha) {
            ok <- is.finite(valor) & is.finite(Area_Ha) & Area_Ha > 0
            if (any(ok)) sum(valor[ok] * Area_Ha[ok]) / sum(Area_Ha[ok]) else mean(valor[is.finite(valor)], na.rm = TRUE)
          } else if (usa_max_val) {
            if (any(is.finite(valor))) max(valor[is.finite(valor)]) else NA_real_
          } else {
            if (any(is.finite(valor))) mean(valor[is.finite(valor)]) else NA_real_
          },
          .groups = "drop"
        ) %>%
        mutate(val_grp = ifelse(is.nan(val_grp), NA_real_, val_grp))

      joined <- joined %>%
        left_join(grp_stats %>% select(.grp_key, val_grp, n_valv_g, ha_tot_g), by = ".grp_key") %>%
        mutate(
          valor = ifelse(es_valvula & !dim & !is.na(val_grp), val_grp, ifelse(es_valvula & !dim, NA_real_, valor)),
          extra = ifelse(
            es_valvula & !dim & !is.na(.grp_lbl),
            paste0("<b>", .grp_lbl, "</b> · ", n_valv_g, " válv. · ", fmt_num(ha_tot_g, 1), " ha",
                   ifelse(!is.na(extra) & nzchar(extra), paste0("<br><span style='color:#94A3B8;'>Válvula ", codigo_norm, ": ", extra, "</span>"), "")),
            extra
          )
        )

      label <- paste0(label, " · Por ", grp_label())

      # Construir overlay de macro-polígonos y etiquetas centradas (cacheados por combinación de agrupación)
      geom_g <- construir_geometria_grupo_kmz(cols_g_map)
      if (!is.null(geom_g) && nrow(grp_stats) > 0) {
        active_keys <- unique(grp_stats$.grp_key)
        polys_act <- Filter(function(ft) ft$properties$grp_key %in% active_keys, geom_g$poly_features)
        dec_lbl <- if (unit %in% c("kg/ha")) 0L else 1L
        lbl_df <- geom_g$labels_tbl %>%
          inner_join(grp_stats, by = c("grp_key" = ".grp_key")) %>%
          arrange(desc(ha_tot_g)) %>%
          mutate(
            val_txt = ifelse(is.finite(val_grp), paste0(fmt_num(val_grp, dec_lbl), " ", unit), "Sin dato")
          )
        lbl_list <- lapply(seq_len(nrow(lbl_df)), function(i) {
          list(name = lbl_df$grp_lbl[i], val_txt = lbl_df$val_txt[i], lng = lbl_df$lng[i], lat = lbl_df$lat[i])
        })
        group_overlay <- list(
          polys  = list(type = "FeatureCollection", features = polys_act),
          labels = lbl_list
        )
      }
    }

    vals_valid <- joined$valor[!joined$dim & is.finite(joined$valor)]
    vmin <- if (length(vals_valid) > 0) min(vals_valid) else 0
    vmax <- if (length(vals_valid) > 0) max(vals_valid) else 100
    if (abs(vmax - vmin) < 1e-6) vmax <- vmin + 1

    list(df = joined, label = label, unit = unit, palette = palette, es_dia = es_dia,
         min = vmin, max = vmax, group_overlay = group_overlay)
  })

  output$barra_dias_mapa <- renderUI({
    d <- datos_mapa_capa()
    if (!isTRUE(d$es_dia)) return(NULL)
    df_d <- d$df %>% filter(es_valvula, !dim, !is.na(dia)) %>%
      group_by(dia) %>% summarise(kg = sum(valor, na.rm = TRUE), n = n(), .groups = "drop")

    div(
      style = "display:flex;gap:6px;flex-wrap:wrap;margin-bottom:10px;",
      lapply(names(COLORES_DIA_ACP), function(dn) {
        col_hex <- COLORES_DIA_ACP[[dn]]
        row_d <- df_d %>% filter(dia == dn)
        kg_d <- if (nrow(row_d) > 0) row_d$kg[1] else 0
        n_d  <- if (nrow(row_d) > 0) row_d$n[1] else 0
        span(
          class = "status-pill tabular",
          style = paste0("background:#FFFFFF;border-color:", col_hex, "55;font-size:11.5px;padding:4px 9px;"),
          span(style = paste0("width:9px;height:9px;border-radius:99px;background:", col_hex, ";display:inline-block;")),
          span(style = "font-weight:600;", dn),
          span(style = "color:#64748B;", paste0(fmt_num(kg_d / 1000, 1), " t (", n_d, ")"))
        )
      })
    )
  })

  # Despachar colores y tooltips instantáneos al mapa WebGL MapLibre GL JS (sin recargar tiles)
  observe({
    d <- datos_mapa_capa()
    df <- d$df

    if (isTRUE(d$es_dia)) {
      dia_cols <- unname(COLORES_DIA_ACP[df$dia])
      fill_col <- ifelse(!df$es_valvula | df$dim | is.na(dia_cols), "#CBD5E1", dia_cols)
      fill_op  <- ifelse(!df$es_valvula | df$dim | is.na(dia_cols), 0.16, 0.82)
      lbl_html <- paste0(
        "<div style='font-weight:700;'>", df$codigo_norm, " · ", df$Variedad, "</div>",
        "<div style='color:#94A3B8;font-size:11px;'>", df$Breeder, " · ", fmt_num(df$Area_Ha, 2), " ha</div>",
        "<div style='margin-top:3px;'>", ifelse(!is.na(df$extra), df$extra, "Sin actividad en esta semana"), "</div>"
      )
      leg_obj <- list(
        type  = "days",
        title = d$label,
        items = lapply(names(COLORES_DIA_ACP), function(nm) list(label = nm, color = COLORES_DIA_ACP[[nm]]))
      )
    } else {
      pal_cols <- switch(d$palette,
        "emerald" = c("#ECFDF5", "#34D399", "#065F46"),
        "blue"    = c("#EFF6FF", "#60A5FA", "#1E3A8A"),
        "amber"   = c("#FFFBEB", "#FBBF24", "#92400E"),
        "thermal" = c("#2563EB", "#FDE68A", "#DC2626"),
        "violet"  = c("#F5F3FF", "#A78BFA", "#4C1D95"),
        c("#ECFDF5", "#34D399", "#065F46")
      )
      pal_fn <- colorNumeric(palette = pal_cols, domain = c(d$min, d$max), na.color = "#CBD5E1")
      fill_col <- ifelse(!df$es_valvula | df$dim, "#E2E8F0", pal_fn(df$valor))
      fill_op  <- ifelse(!df$es_valvula | df$dim, 0.18, 0.82)
      lbl_html <- paste0(
        "<div style='font-weight:700;'>", df$codigo_norm, " · ", df$Variedad, "</div>",
        "<div style='margin-top:2px;'>", d$label, ": <b>",
        ifelse(is.finite(df$valor), paste0(fmt_num(df$valor, 1), " ", d$unit), "Sin dato"), "</b></div>",
        ifelse(!is.na(df$extra) & nzchar(df$extra), paste0("<div style='color:#CBD5E1;font-size:11px;margin-top:2px;'>", df$extra, "</div>"), "")
      )
      leg_obj <- list(
        type   = "scale",
        title  = d$label,
        colors = pal_cols,
        min    = paste0(fmt_num(d$min, 1), " ", d$unit),
        max    = paste0(fmt_num(d$max, 1), " ", d$unit)
      )
    }

    styles_map <- setNames(
      lapply(seq_len(nrow(df)), function(i) {
        c_vec <- if (isTRUE(d$es_dia) && !is.na(df$cells[i]) && nzchar(df$cells[i])) {
          strsplit(df$cells[i], ",", fixed = TRUE)[[1]]
        } else {
          NULL
        }
        list(
          fill  = unname(fill_col[i]),
          op    = unname(fill_op[i]),
          dim   = isTRUE(df$dim[i]),
          cells = c_vec,
          html  = unname(lbl_html[i])
        )
      }),
      as.character(df$idx)
    )

    hay_filtro_m1 <- any(df$es_valvula & df$dim, na.rm = TRUE)
    focus_m1 <- if (hay_filtro_m1) as.list(as.character(df$idx[df$es_valvula & !df$dim])) else list()

    session$sendCustomMessage("acp_maplibre_update", list(
      use_cells     = isTRUE(d$es_dia),
      styles        = styles_map,
      legend        = leg_obj,
      focus_idxs    = focus_m1,
      group_overlay = d$group_overlay
    ))
  })

  observeEvent(input$mapa_leaflet_kmz_shape_click, {
    clk <- input$mapa_leaflet_kmz_shape_click
    if (!is.null(clk$id)) {
      hit <- ACP_DB$kmz$meta %>% filter(codigo_norm == clk$id) %>% slice(1)
      if (nrow(hit) == 1 && isTRUE(hit$es_valvula)) {
        valvula_click_rv(list(id = hit$codigo_norm, mod = hit$Modulo, tur = hit$Turno,
                              val = hit$Valvula, var = hit$Variedad, brd = hit$Breeder, ha = hit$Area_Ha))
      }
    }
  })

  # ----------------------------------------------------------------------------
  # PANEL LATERAL DE INSPECCIÓN (SIN REPETICIÓN DE KPIs GLOBALES)
  # ----------------------------------------------------------------------------
  output$titulo_panel_derecho <- renderText({
    clk <- valvula_click_rv()
    if (!is.null(clk)) paste0("Válvula ", clk$id) else paste0("Escenarios de Ajuste · S", sem_sel())
  })

  output$subtitulo_panel_derecho <- renderText({
    clk <- valvula_click_rv()
    if (!is.null(clk)) {
      paste0(clk$var, " · ", clk$brd, " · ", fmt_num(clk$ha, 2), " ha")
    } else {
      "Historial de ajustes guardados (solo lectura) · Clic en una válvula para detalle"
    }
  })

  output$btn_volver_global_ui <- renderUI({
    if (!is.null(valvula_click_rv())) {
      actionButton("btn_clear_click", "← Ver escenarios", class = "btn-ghost-acp")
    }
  })

  output$panel_inspeccion_valvula <- renderUI({
    s <- sem_sel()
    clk <- valvula_click_rv()

    if (!is.null(clk)) {
      # Vista de Válvula Individual Clickeada (datos específicos de ESA válvula)
      proy_tur <- ACP_DB$proyecciones %>% filter(Campana == 2026, Semana == s, Modulo == clk$mod, Turno == clk$tur) %>%
        summarise(kg = sum(Kg_Proy, na.rm = TRUE)) %>% pull(kg)
      ha_tur <- ACP_DB$kmz$meta %>% filter(es_valvula, Modulo == clk$mod, Turno == clk$tur) %>%
        distinct(codigo_norm, .keep_all = TRUE) %>%
        summarise(ha = sum(Area_Ha, na.rm = TRUE)) %>% pull(ha)
      kg_proy <- if (!is.na(clk$ha) && !is.na(ha_tur) && ha_tur > 0) proy_tur * (clk$ha / ha_tur) else proy_tur

      conc_v <- ACP_DB$conciliacion %>% filter(Semana == s, codigo_norm == clk$id)
      kg_real <- sum(conc_v$Kg_SAP, na.rm = TRUE)
      avance_v <- if (nrow(conc_v) > 0) max(conc_v$Avance_Pct, na.rm = TRUE) else 0

      cnt_v <- ACP_DB$conteo %>% filter(Campana == 2026, Semana <= s, codigo_norm == clk$id)
      flor_v <- if (nrow(cnt_v) > 0) mean(cnt_v$Total_Floral_Pl[cnt_v$Semana == max(cnt_v$Semana)], na.rm = TRUE) else NA_real_

      aj_df <- ACP_DB$ajustes_valvula %>%
        filter(Campana == 2026, Semana == s, codigo_norm == clk$id) %>%
        group_by(Escenario_ID, Escenario_Nombre) %>%
        summarise(Fecha = max(Fecha_Ajuste_Esc, na.rm = TRUE), Kg_Pend = sum(Kg_Asignado, na.rm = TRUE), .groups = "drop") %>%
        arrange(desc(Fecha))

      ajustes_ui <- if (nrow(aj_df) == 0) {
        div(style = "padding:9px;border-radius:8px;background:#F8FAFC;border:1px solid #E2E8F0;font-size:11.5px;color:#64748B;",
            paste0("Sin ajuste asignado a ", clk$id, " en S", s, "."))
      } else {
        tagList(lapply(seq_len(nrow(aj_df)), function(i) {
          tot_est <- kg_real + aj_df$Kg_Pend[i]
          diff_pct <- if (!is.na(kg_proy) && kg_proy > 0) (tot_est - kg_proy) / kg_proy * 100 else NA_real_
          div(
            style = "padding:8px 10px;border-radius:8px;background:#F8FAFC;border:1px solid #E2E8F0;margin-bottom:6px;",
            div(style = "display:flex;justify-content:space-between;align-items:center;",
                tags$strong(style = "font-size:11.5px;", aj_df$Escenario_Nombre[i]),
                span(class = paste("tabular", ifelse(!is.na(diff_pct) && diff_pct >= 0, "kpi-pos", "kpi-warn")),
                     style = "font-size:11.5px;",
                     if (!is.na(diff_pct)) paste0(ifelse(diff_pct >= 0, "+", ""), fmt_num(diff_pct, 1), "%") else "—")),
            div(class = "tabular", style = "font-size:11px;color:#64748B;margin-top:2px;display:flex;justify-content:space-between;",
                span(paste0("Est: ", fmt_num(tot_est, 0), " kg (Pend: ", fmt_num(aj_df$Kg_Pend[i], 0), " kg)")),
                span(format(aj_df$Fecha[i], "%d/%m %H:%M")))
          )
        }))
      }

      tagList(
        div(
          style = "display:grid;grid-template-columns:repeat(3,1fr);gap:6px;margin-bottom:10px;",
          div(style = "padding:7px 8px;border-radius:8px;background:#EFF6FF;border:1px solid #BFDBFE;",
              div(style = "font-size:10px;color:#1E40AF;font-weight:600;", "PROY. VÁLV."),
              div(class = "tabular", style = "font-size:13.5px;font-weight:700;", paste0(fmt_num(kg_proy, 0), " kg"))),
          div(style = "padding:7px 8px;border-radius:8px;background:#ECFDF5;border:1px solid #A7F3D0;",
              div(style = "font-size:10px;color:#065F46;font-weight:600;", "REAL SAP"),
              div(class = "tabular", style = "font-size:13.5px;font-weight:700;", paste0(fmt_num(kg_real, 0), " kg"))),
          div(style = "padding:7px 8px;border-radius:8px;background:#F8FAFC;border:1px solid #E2E8F0;",
              div(style = "font-size:10px;color:#64748B;font-weight:600;", "FLOR / AVANCE"),
              div(class = "tabular", style = "font-size:13px;font-weight:700;",
                  paste0(if (!is.na(flor_v)) fmt_num(flor_v, 0) else "—", " · ", fmt_num(avance_v, 0), "%")))
        ),
        div(style = "max-height:165px;overflow-y:auto;padding-right:2px;", ajustes_ui)
      )
    } else {
      # Vista Global: usa escenarios_semana_df() oficial (Ediciones_Data + Real previo exacto)
      aj_df <- escenarios_semana_df()

      if (nrow(aj_df) == 0) {
        return(div(style = "padding:14px;border-radius:9px;background:#F8FAFC;border:1px solid #E2E8F0;font-size:12px;color:#64748B;",
                   paste0("Sin escenarios de ajuste guardados en Semana ", s, ". Haz clic en cualquier válvula del mapa para inspeccionarla.")))
      }

      div(
        style = "max-height:230px;overflow-y:auto;padding-right:2px;",
        lapply(seq_len(nrow(aj_df)), function(i) {
          tot_est <- aj_df$Total_Ajustado_Kg[i]
          diff_pct <- aj_df$Delta_vs_Proy_Pct[i]
          div(
            style = "padding:9px 11px;border-radius:9px;background:#F8FAFC;border:1px solid #E2E8F0;margin-bottom:7px;",
            div(
              style = "display:flex;justify-content:space-between;align-items:center;gap:8px;",
              tags$strong(style = "font-size:12px;", aj_df$Escenario_Nombre[i]),
              span(class = paste("tabular", ifelse(!is.na(diff_pct) && diff_pct >= 0, "kpi-pos", "kpi-warn")),
                   style = "font-size:12px;",
                   if (!is.na(diff_pct)) paste0(ifelse(diff_pct >= 0, "+", ""), fmt_num(diff_pct, 1), "% vs Proy") else "—")
            ),
            div(
              class = "tabular",
              style = "font-size:11px;color:#64748B;margin-top:3px;display:flex;justify-content:space-between;",
              span(paste0("Total Est: ", fmt_num(tot_est / 1000, 1), " t · Pend: ", fmt_num(aj_df$Kg_Pendiente[i] / 1000, 1), " t")),
              span(format(aj_df$Fecha[i], "%d/%m %H:%M"))
            )
          )
        })
      )
    }
  })

  # ----------------------------------------------------------------------------
  # NIVEL 1: TIRA ÚNICA DE 3 KPIs EJECUTIVOS (PROYECCIÓN -> AJUSTE -> REAL)
  # ----------------------------------------------------------------------------
  output$kpi_strip_resumen <- renderUI({
    s <- sem_sel()
    kg_proy <- sum(proy_2026_f()$Kg_Proy[proy_2026_f()$Semana == s], na.rm = TRUE)
    conc_s <- conciliacion_f() %>% filter(Semana == s)
    kg_real <- if (nrow(conc_s) > 0 && sum(conc_s$Kg_SAP, na.rm = TRUE) > 0) sum(conc_s$Kg_SAP, na.rm = TRUE) else sum(cosecha_2026_f()$Kg_Total[cosecha_2026_f()$Semana == s], na.rm = TRUE)
    ha_ruta <- sum(conc_s$Ha_Ruta, na.rm = TRUE)
    ha_tot  <- sum(kmz_valvulas_unicas()$Area_Ha, na.rm = TRUE)
    avance_pct <- if (ha_tot > 0) pmin(100, ha_ruta / ha_tot * 100) else 0
    rend_s <- if (ha_ruta > 0) kg_real / ha_ruta else NA_real_

    esc_s <- escenarios_semana_df()
    n_esc <- nrow(esc_s)
    if (n_esc > 0) {
      ult_esc   <- esc_s[1, ]
      kg_aj_tot <- ult_esc$Total_Ajustado_Kg
      delta_aj  <- ult_esc$Delta_vs_Proy_Pct
      ult_nom   <- ult_esc$Escenario_Nombre
    } else {
      kg_aj_tot <- NA_real_; delta_aj <- NA_real_; ult_nom <- NULL
    }

    div(
      class = "kpi-grid",
      style = "grid-template-columns:repeat(3,minmax(0,1fr));margin-bottom:16px;",
      div(
        class = "kpi-card",
        div(class = "kpi-label", span(paste0("Proyección Oficial S", s)), span("Meta")),
        div(class = "kpi-value", paste0(fmt_num(kg_proy / 1000, 1), " t")),
        div(class = "kpi-sub", paste0("Avance real: ", if (kg_proy > 0) paste0(fmt_num((kg_real / kg_proy) * 100, 0), "% cumplido") else "—"))
      ),
      div(
        class = paste("kpi-card", ifelse(identical(input$switch_ruta_mapa, "proyectada"), "kpi-card-active", "")),
        div(class = "kpi-label", span(paste0("Último Ajuste S", s)), span(paste0(n_esc, " esc."))),
        div(class = "kpi-value", if (!is.na(kg_aj_tot)) paste0(fmt_num(kg_aj_tot / 1000, 1), " t") else "—"),
        div(class = "kpi-sub",
            if (!is.na(delta_aj)) span(class = ifelse(delta_aj >= 0, "kpi-pos", "kpi-warn"),
                                       paste0(ifelse(delta_aj >= 0, "+", ""), fmt_num(delta_aj, 1), "% vs Proyección")) else "Sin ajuste en semana",
            if (!is.null(ult_nom)) span(paste0(" · ", ult_nom)))
      ),
      div(
        class = paste("kpi-card", ifelse(identical(input$switch_ruta_mapa, "real"), "kpi-card-active", "")),
        div(class = "kpi-label", span(paste0("Cosecha Real S", s)), span("SAP × Ruta")),
        div(class = "kpi-value", paste0(fmt_num(kg_real / 1000, 1), " t")),
        div(class = "kpi-sub", paste0(fmt_num(rend_s, 0), " kg/ha · ", fmt_num(ha_ruta, 1), " ha (", fmt_num(avance_pct, 0), "%)"))
      )
    )
  })

  # KPI Fenología & Clima movido a Panel 2 (Rendimiento y Fenología)
  output$kpi_fenologia_clima <- renderUI({
    s <- sem_sel()
    cnt_s <- conteo_2026_f() %>% filter(Semana <= s)
    flor_avg <- if (nrow(cnt_s) > 0) mean(cnt_s$Total_Floral_Pl[cnt_s$Semana == max(cnt_s$Semana)], na.rm = TRUE) else NA_real_
    mad_avg <- mean(maduracion_f()$Dias_Maduracion, na.rm = TRUE)
    cl_s <- ACP_DB$clima %>% filter(Semana == s, Variable == "Temperatura promedio")
    if (nrow(cl_s) == 0) cl_s <- ACP_DB$clima %>% filter(Semana == max(Semana, na.rm = TRUE), Variable == "Temperatura promedio")
    temp_avg <- mean(cl_s$Valor, na.rm = TRUE)
    anom_avg <- mean(cl_s$Delta_Hist, na.rm = TRUE)

    div(
      class = "kpi-card",
      div(class = "kpi-label", span("Fenología & Clima"), span("Evaluación")),
      div(class = "kpi-value", if (!is.na(flor_avg)) paste0(fmt_num(flor_avg, 1), " org/pl") else "—"),
      div(class = "kpi-sub", paste0("Mad: ", fmt_num(mad_avg, 1), "d · ", fmt_num(temp_avg, 1), "°C (Δ ",
                                    ifelse(anom_avg >= 0, "+", ""), fmt_num(anom_avg, 1), "°C)"))
    )
  })

  output$plot_mini_curva <- renderPlotly({
    r_sem <- cosecha_2026_f() %>% group_by(Semana) %>% summarise(Real_t = sum(Kg_Total, na.rm = TRUE) / 1000, .groups = "drop")
    p_sem <- proy_2026_f() %>% group_by(Semana) %>% summarise(Proy_t = sum(Kg_Proy, na.rm = TRUE) / 1000, .groups = "drop")

    # Calcular el último ajuste exacto por semana: Real SAP de días previos a Dia_Desde + Ediciones_Data
    orden_dias <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado")
    conc_d <- conciliacion_f() %>%
      group_by(Semana) %>%
      summarise(
        Kg_Lun = sum(Kg_Lun, na.rm = TRUE), Kg_Mar = sum(Kg_Mar, na.rm = TRUE),
        Kg_Mie = sum(Kg_Mie, na.rm = TRUE), Kg_Jue = sum(Kg_Jue, na.rm = TRUE),
        Kg_Vie = sum(Kg_Vie, na.rm = TRUE), Kg_Sab = sum(Kg_Sab, na.rm = TRUE),
        Kg_Tot = sum(Kg_SAP, na.rm = TRUE), .groups = "drop"
      )

    ed_all <- ajustes_ed_2026_f()
    if (nrow(ed_all) > 0) {
      ult_por_sem <- ed_all %>%
        mutate(dia_n = normalizar_dia_sem(Dia_Asignado),
               dia_idx = match(dia_n, orden_dias),
               dia_desde_idx = match(normalizar_dia_sem(Dia_Desde_Esc), orden_dias)) %>%
        group_by(Semana, Escenario_ID) %>%
        summarise(
          Fecha = max(Fecha_Ajuste_Esc, na.rm = TRUE),
          Primer_Dia_Idx = coalesce(first(na.omit(dia_desde_idx)), suppressWarnings(min(dia_idx, na.rm = TRUE))),
          Kg_Pend = sum(Kg_Editado, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        group_by(Semana) %>%
        arrange(desc(Fecha)) %>%
        slice(1) %>%
        ungroup() %>%
        left_join(conc_d, by = "Semana") %>%
        rowwise() %>%
        mutate(
          kg_vec = list(c(coalesce(Kg_Lun, 0), coalesce(Kg_Mar, 0), coalesce(Kg_Mie, 0),
                          coalesce(Kg_Jue, 0), coalesce(Kg_Vie, 0), coalesce(Kg_Sab, 0))),
          Kg_Real_Prev = if (is.finite(Primer_Dia_Idx) && Primer_Dia_Idx > 1) sum(kg_vec[seq_len(Primer_Dia_Idx - 1)]) else 0,
          Kg_Real_Prev = if (Kg_Real_Prev == 0 && is.finite(Primer_Dia_Idx) && Primer_Dia_Idx > 1) coalesce(Kg_Tot, 0) else Kg_Real_Prev,
          Aj_t = (Kg_Real_Prev + Kg_Pend) / 1000
        ) %>%
        ungroup() %>%
        select(Semana, Aj_t)
      aj_sem <- ult_por_sem
    } else {
      aj_sem <- tibble(Semana = integer(), Aj_t = numeric())
    }

    df_c <- full_join(r_sem, p_sem, by = "Semana") %>% left_join(aj_sem, by = "Semana") %>%
      mutate(ord = orden_semana_campana(Semana), Sem_Lbl = paste0("S", Semana)) %>%
      arrange(ord) %>% tail(10)

    if (nrow(df_c) == 0) return(plotly_empty())

    plot_ly(df_c, x = ~factor(Sem_Lbl, levels = Sem_Lbl)) %>%
      add_trace(y = ~Proy_t, name = "Proyección", type = "scatter", mode = "lines+markers",
                line = list(color = "#2563EB", width = 2, dash = "dot"), marker = list(size = 4)) %>%
      add_trace(y = ~Real_t, name = "Real", type = "scatter", mode = "lines+markers",
                line = list(color = "#0F172A", width = 2.4), marker = list(size = 5)) %>%
      add_trace(y = ~Aj_t, name = "Ajuste", type = "scatter", mode = "markers",
                marker = list(color = "#059669", size = 7, symbol = "diamond")) %>%
      layout(
        xaxis = list(title = "", gridcolor = "#F1F5F9"),
        yaxis = list(title = "t", gridcolor = "#F1F5F9"),
        legend = list(orientation = "h", y = 1.16, x = 0, font = list(size = 10.5)),
        hovermode = "x unified",
        margin = list(l = 40, r = 10, t = 22, b = 26),
        paper_bgcolor = "transparent", plot_bgcolor = "transparent"
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })

  # ----------------------------------------------------------------------------
  # PANEL 2: RENDIMIENTO Y FENOLOGÍA (GRÁFICO MULTICAPA + 3 TARJETAS + HEATMAPS)
  # ----------------------------------------------------------------------------
  output$badge_agrupacion_feno <- renderUI({
    span(class = "status-pill", style = "padding:2px 8px;font-size:11px;margin-top:4px;",
         paste0("Agrupado por: ", grp_label()))
  })

  # Empalme Conteo -> Cosecha usando primero días calibrados de Actualizacion Semanal
  # (dias_maduracion_turno.rds -> dias_maduracion_modulo_variedad.rds -> cálculo en vivo)
  empalme_conteo_cosecha <- reactive({
    mt <- maduracion_turno_f()
    if (nrow(mt) > 0) {
      dias_prom <- mean(mt$Dias_Maduracion, na.rm = TRUE)
      corr_prom <- mean(mt$Correlacion, na.rm = TRUE)
      f_cal     <- first(na.omit(mt$Fecha_Calibracion))
      return(list(
        ok      = TRUE,
        dias    = dias_prom,
        lag_sem = round(dias_prom / 7),
        sem_dec = dias_prom / 7,
        corr    = if (is.finite(corr_prom)) corr_prom else NA_real_,
        n_obs   = nrow(mt),
        origen  = paste0("Calibración Turno (", coalesce(f_cal, "Auto"), ")")
      ))
    }

    mv <- filtrar_df(ACP_DB$maduracion_mv_cal, has_valvula = FALSE)
    if (nrow(mv) > 0) {
      dias_prom <- mean(mv$Dias_Maduracion, na.rm = TRUE)
      return(list(
        ok      = TRUE,
        dias    = dias_prom,
        lag_sem = round(dias_prom / 7),
        sem_dec = dias_prom / 7,
        corr    = NA_real_,
        n_obs   = nrow(mv),
        origen  = "Calibración Módulo–Variedad"
      ))
    }

    # Respaldo en vivo por correlación si el filtro no tiene calibración guardada
    r_s <- cosecha_2026_f() %>%
      filter(Semana >= 20) %>%
      group_by(Semana) %>%
      summarise(kg = sum(Kg_Total, na.rm = TRUE), ha = sum(Area_Ha, na.rm = TRUE), .groups = "drop") %>%
      mutate(rend = ifelse(ha > 0, kg / ha, NA_real_)) %>%
      filter(is.finite(rend))

    c_s <- conteo_2026_f() %>%
      filter(Semana >= 20) %>%
      group_by(Semana) %>%
      summarise(flor = mean(Total_Floral_Pl, na.rm = TRUE), .groups = "drop") %>%
      filter(is.finite(flor))

    if (nrow(r_s) < 6 || nrow(c_s) < 6) {
      return(list(ok = FALSE, dias = NA_real_, lag_sem = NA_integer_, sem_dec = NA_real_, corr = NA_real_, n_obs = 0L, origen = ""))
    }

    mejor_lag <- NA_integer_; mejor_r <- -Inf; mejor_n <- 0L
    for (k in 4:12) {
      c_shift <- c_s %>% mutate(Semana_Emp = Semana + k)
      j <- inner_join(r_s, c_shift, by = c("Semana" = "Semana_Emp"))
      if (nrow(j) >= 5 && sd(j$rend) > 0 && sd(j$flor) > 0) {
        r_val <- suppressWarnings(cor(j$rend, j$flor, use = "complete.obs"))
        if (is.finite(r_val) && r_val > mejor_r) {
          mejor_r <- r_val; mejor_lag <- k; mejor_n <- nrow(j)
        }
      }
    }

    if (!is.finite(mejor_r)) {
      return(list(ok = FALSE, dias = NA_real_, lag_sem = NA_integer_, sem_dec = NA_real_, corr = NA_real_, n_obs = 0L, origen = ""))
    }
    list(ok = TRUE, dias = mejor_lag * 7, lag_sem = mejor_lag, sem_dec = mejor_lag, corr = mejor_r, n_obs = mejor_n, origen = "Correlación en vivo")
  })

  output$card_empalme_conteo <- renderUI({
    emp <- empalme_conteo_cosecha()

    if (!isTRUE(emp$ok)) {
      return(tagList(
        div(style = "font-size:12px;font-weight:700;", "Empalme Conteo → Cosecha"),
        div(style = "font-size:12px;color:#64748B;margin-top:4px;", "Sin calibración ni semanas suficientes para calcular desfase.")
      ))
    }

    corr_cls <- if (!is.na(emp$corr) && emp$corr >= 0.60) "kpi-pos" else if (!is.na(emp$corr) && emp$corr >= 0.30) "kpi-warn" else ""

    tagList(
      div(style = "display:flex;justify-content:space-between;align-items:center;",
          span(style = "font-size:12px;font-weight:700;", "Empalme Conteo → Cosecha"),
          if (!is.na(emp$corr)) {
            span(class = "status-pill tabular", style = "padding:2px 8px;font-size:11px;", paste0("r = ", fmt_num(emp$corr, 2)))
          } else {
            span(class = "status-pill tabular", style = "padding:2px 8px;font-size:11px;", "Calibrado")
          }),
      div(class = "tabular", style = "font-size:22px;font-weight:700;margin:6px 0 2px 0;",
          paste0("+", fmt_num(emp$sem_dec, 1), " semanas"),
          span(style = "font-size:12.5px;font-weight:500;color:#64748B;margin-left:6px;",
               paste0("(", fmt_num(emp$dias, 0), " días)"))),
      div(style = "font-size:11.5px;color:#64748B;",
          span(class = corr_cls, emp$origen),
          span(paste0(" · ", emp$n_obs, " turno(s)")))
    )
  })

  # ----------------------------------------------------------------------------
  # MODAL "CAPAS DEL GRÁFICO" (SWITCHES ESTILO AGRUPAR · ALINEAR CONTEO SIEMPRE ACTIVO)
  # ----------------------------------------------------------------------------
  capas_feno_catalogo <- list(
    list(id = "rend",  label = "Real + Ajustada",        desc = "Cosecha real SAP y proyección ajustada vigente por semana"),
    list(id = "proy",  label = "Proyección Oficial",     desc = "Curva de proyección oficial vigente (kg/ha o toneladas)"),
    list(id = "flor",  label = "Conteo Floral",          desc = "Botones y flores por planta (alineado automáticamente por maduración)"),
    list(id = "fruto", label = "Conteo Fruto",           desc = "Frutos en desarrollo por planta (alineado automáticamente)"),
    list(id = "freq",  label = "Frecuencia (días)",      desc = "Intervalo promedio en días entre pasadas de cosecha"),
    list(id = "temp",  label = "Temperatura Media (°C)", desc = "Temperatura promedio semanal del sector climático")
  )
  capas_feno_ids <- vapply(capas_feno_catalogo, function(x) x$id, character(1))

  rv_feno_capas       <- reactiveVal(c("rend", "proy", "flor"))
  rv_feno_capas_draft <- reactiveVal(c("rend", "proy", "flor"))

  output$ui_btn_capas_feno_label <- renderUI({
    n_act <- length(intersect(capas_feno_ids, rv_feno_capas()))
    tagList(
      span("Capas"),
      span(style = "background:#EFF6FF;color:#1D4ED8;border:1px solid #BFDBFE;border-radius:999px;padding:1px 7px;font-size:11px;font-weight:700;",
           sprintf("%d/%d", n_act, length(capas_feno_ids)))
    )
  })

  observeEvent(input$btn_abrir_modal_capas_feno, {
    rv_feno_capas_draft(rv_feno_capas())
    showModal(modalDialog(
      title = div(
        div(style = "font-size:15px;font-weight:700;color:#0F172A;", "Capas de Evolución de Rendimiento"),
        div(style = "font-size:11.5px;color:#64748B;margin-top:2px;", "Activa o desactiva las series del gráfico · El alineamiento de conteo por maduración se aplica siempre por defecto")
      ),
      size = "m",
      easyClose = TRUE,
      footer = tagList(
        modalButton("Cancelar"),
        actionButton("btn_confirmar_capas_feno", "Listo",
                     style = "background:#0F172A;color:#FFFFFF;font-weight:600;border-radius:8px;border:none;padding:7px 20px;font-size:12.5px;cursor:pointer;")
      ),
      div(
        div(
          style = "display:flex;justify-content:space-between;align-items:center;margin-bottom:12px;flex-wrap:wrap;gap:6px;",
          tags$span(style = "font-size:12px;font-weight:600;color:#64748B;", "Atajos rápidos:"),
          div(
            style = "display:flex;gap:6px;flex-wrap:wrap;",
            actionButton("btn_capas_feno_std", "Estándar (3)", class = "btn-ghost-acp"),
            actionButton("btn_capas_feno_all", "Todas (6)", class = "btn-ghost-acp")
          )
        ),
        uiOutput("ui_modal_capas_feno_switches")
      )
    ))
  })

  output$ui_modal_capas_feno_switches <- renderUI({
    cur <- rv_feno_capas_draft()
    div(
      class = "ek-dim-list",
      lapply(capas_feno_catalogo, function(d) {
        on <- d$id %in% cur
        div(
          class = paste("ek-dim-row", if (on) "is-on" else ""),
          onclick = sprintf("Shiny.setInputValue('toggle_capa_feno', '%s', {priority: 'event'})", d$id),
          div(
            div(class = "ek-dim-title", d$label),
            div(class = "ek-dim-desc", d$desc)
          ),
          div(
            class = "ek-switch-track",
            div(class = "ek-switch-thumb")
          )
        )
      })
    )
  })

  observeEvent(input$toggle_capa_feno, {
    cid <- input$toggle_capa_feno
    cur <- rv_feno_capas_draft()
    if (cid %in% cur) {
      nxt <- setdiff(cur, cid)
      if (length(nxt) == 0) {
        showNotification("Debe mantener al menos 1 capa activa en el gráfico.", type = "warning", duration = 2.5)
        return()
      }
      rv_feno_capas_draft(nxt)
    } else {
      rv_feno_capas_draft(intersect(capas_feno_ids, c(cur, cid)))
    }
  })

  observeEvent(input$btn_capas_feno_std, { rv_feno_capas_draft(c("rend", "proy", "flor")) })
  observeEvent(input$btn_capas_feno_all, { rv_feno_capas_draft(capas_feno_ids) })

  observeEvent(input$btn_confirmar_capas_feno, {
    rv_feno_capas(rv_feno_capas_draft())
    removeModal()
  })

  output$plot_feno_historico <- renderPlotly({
    capas <- rv_feno_capas()
    unid <- input$feno_unidad
    emp <- empalme_conteo_cosecha()
    # Alinear conteo por maduración siempre activo por defecto
    shift_k <- if (isTRUE(emp$ok)) emp$lag_sem else 0L

    ha_scope <- sum(kmz_valvulas_unicas()$Area_Ha, na.rm = TRUE)
    s_act <- sem_sel()

    c_raw <- cosecha_2026_f()
    ha_real_unq <- c_raw %>%
      filter(!is.na(codigo_norm), !is.na(Area_Ha), Area_Ha > 0) %>%
      group_by(Semana, codigo_norm) %>%
      summarise(ha_v = max(Area_Ha, na.rm = TRUE), .groups = "drop") %>%
      group_by(Semana) %>%
      summarise(ha_unq = sum(ha_v, na.rm = TRUE), .groups = "drop")

    # Ha recorrida en Ruta de Cosecha por semana (misma lógica de Actualización Semanal para semana abierta)
    ha_ruta_s <- conciliacion_f() %>%
      filter(Campana == 2026) %>%
      group_by(Semana) %>%
      summarise(ha_recorrida = sum(Ha_Ruta, na.rm = TRUE), .groups = "drop")

    r_s <- c_raw %>%
      group_by(Semana) %>%
      summarise(kg = sum(Kg_Total, na.rm = TRUE), .groups = "drop") %>%
      left_join(ha_real_unq, by = "Semana") %>%
      left_join(ha_ruta_s, by = "Semana") %>%
      mutate(
        ha_area = ifelse(!is.na(ha_unq) & ha_unq > 0, ha_unq,
                         if (is.finite(ha_scope) && ha_scope > 0) ha_scope else NA_real_),
        ha_denom_real = case_when(
          Semana == s_act & coalesce(ha_recorrida, 0) > 0 ~ ha_recorrida,
          !is.na(ha_area) & ha_area > 0                   ~ ha_area,
          TRUE                                            ~ NA_real_
        ),
        val_real = if (unid == "kgha") ifelse(!is.na(ha_denom_real) & ha_denom_real > 0, kg / ha_denom_real, NA_real_) else kg / 1000
      )

    aj_s <- ajustes_2026_f() %>%
      group_by(Semana, Escenario_ID) %>%
      summarise(f = max(Fecha_Ajuste_Esc, na.rm = TRUE), kg_p = sum(Kg_Asignado, na.rm = TRUE),
                ha_p = sum(Ha_Asignada, na.rm = TRUE), .groups = "drop") %>%
      group_by(Semana) %>% arrange(desc(f)) %>% slice(1) %>% ungroup()

    p_s <- proy_2026_f() %>%
      group_by(Semana) %>%
      summarise(kg_proy = sum(Kg_Proy, na.rm = TRUE), .groups = "drop")

    c_s <- conteo_2026_f() %>%
      group_by(Semana) %>%
      summarise(flor = mean(Total_Floral_Pl, na.rm = TRUE), fruto = mean(Total_Fruto_Pl, na.rm = TRUE), .groups = "drop") %>%
      mutate(Semana = Semana + shift_k)

    cl_s <- ACP_DB$clima %>% filter(Variable == "Temperatura promedio") %>%
      group_by(Semana) %>% summarise(temp = mean(Valor, na.rm = TRUE), .groups = "drop")

    fr_s <- frecuencia_f() %>%
      group_by(Semana) %>% summarise(frec = mean(Frec_Dias, na.rm = TRUE), .groups = "drop")

    df <- r_s %>%
      full_join(aj_s %>% select(Semana, kg_p, ha_p), by = "Semana") %>%
      full_join(p_s, by = "Semana") %>%
      full_join(c_s, by = "Semana") %>%
      left_join(fr_s, by = "Semana") %>%
      left_join(cl_s, by = "Semana") %>%
      filter(Semana >= 20, Semana <= (ACP_DB$semana_actual + 4)) %>%
      mutate(
        ord = orden_semana_campana(Semana),
        Sem_Lbl = paste0("S", Semana),
        es_aj_parcial = !is.na(kg_p) & kg_p > 0 & coalesce(kg, 0) > 0 &
                        is.finite(ha_scope) & ha_scope > 0 & coalesce(ha_p, 0) < (0.75 * ha_scope),
        kg_tot_aj = ifelse(es_aj_parcial, coalesce(kg, 0) + kg_p, kg_p),
        ha_tot_aj = if (is.finite(ha_scope) && ha_scope > 0) ha_scope else ifelse(!is.na(ha_p) & ha_p > 0, ha_p, ha_area),
        val_aj = ifelse(!is.na(kg_p) & kg_p > 0,
                        if (unid == "kgha") ifelse(!is.na(ha_tot_aj) & ha_tot_aj > 0, kg_tot_aj / ha_tot_aj, NA_real_) else kg_tot_aj / 1000,
                        NA_real_),
        val_proy = ifelse(!is.na(kg_proy) & kg_proy > 0,
                          if (unid == "kgha") {
                            if (is.finite(ha_scope) && ha_scope > 0) kg_proy / ha_scope else NA_real_
                          } else {
                            kg_proy / 1000
                          },
                          NA_real_)
      ) %>%
      arrange(ord)

    if (nrow(df) == 0) return(plotly_empty())

    flor_lbl  <- if (shift_k > 0) paste0("Conteo Floral (+", shift_k, " sem)") else "Conteo Floral (org/pl)"
    fruto_lbl <- if (shift_k > 0) paste0("Conteo Fruto (+", shift_k, " sem)") else "Conteo Fruto (frut/pl)"

    p <- plot_ly(df, x = ~factor(Sem_Lbl, levels = Sem_Lbl))
    if ("rend" %in% capas) {
      p <- p %>%
        add_trace(y = ~val_real, name = if (unid == "kgha") "Real (kg/ha)" else "Real (t)",
                  type = "scatter", mode = "lines+markers", line = list(color = "#007AFF", width = 2.6)) %>%
        add_trace(y = ~val_aj, name = if (unid == "kgha") "Ajustada (kg/ha)" else "Ajustada (t)",
                  type = "scatter", mode = "lines+markers", line = list(color = "#10B981", width = 2.2, dash = "dash"),
                  marker = list(symbol = "diamond", size = 7))
    }
    if ("proy" %in% capas) {
      p <- p %>%
        add_trace(y = ~val_proy, name = if (unid == "kgha") "Proyección (kg/ha)" else "Proyección (t)",
                  type = "scatter", mode = "lines+markers",
                  line = list(color = "#64748B", width = 2.2, dash = "dot"),
                  marker = list(symbol = "circle-open", size = 6, color = "#475569"))
    }
    if ("flor" %in% capas) {
      p <- p %>% add_trace(y = ~flor, name = flor_lbl, yaxis = "y2",
                           type = "scatter", mode = "lines+markers", line = list(color = "#6366F1", width = 2, dash = "dot"))
    }
    if ("freq" %in% capas) {
      p <- p %>% add_trace(y = ~frec, name = "Frecuencia (días)", yaxis = "y2",
                           type = "scatter", mode = "lines+markers", line = list(color = "#D97706", width = 2.2, dash = "dot"),
                           marker = list(size = 5, color = "#D97706"))
    }
    if ("fruto" %in% capas) {
      p <- p %>% add_trace(y = ~fruto, name = fruto_lbl, yaxis = "y2",
                           type = "scatter", mode = "lines+markers", line = list(color = "#059669", width = 2, dash = "dot"))
    }
    if ("temp" %in% capas) {
      p <- p %>% add_trace(y = ~temp, name = "Temp. Media (°C)", yaxis = "y2",
                           type = "scatter", mode = "lines", line = list(color = "#F59E0B", width = 2))
    }

    p %>%
      layout(
        xaxis = list(title = "", gridcolor = "#F1F5F9"),
        yaxis = list(title = if (unid == "kgha") "Rendimiento (kg/ha)" else "Volumen (t)", gridcolor = "#F1F5F9"),
        yaxis2 = list(title = "Fenología / Clima", overlaying = "y", side = "right", showgrid = FALSE),
        legend = list(orientation = "h", y = 1.12, x = 0),
        hovermode = "x unified",
        margin = list(l = 55, r = 55, t = 25, b = 35),
        paper_bgcolor = "transparent", plot_bgcolor = "transparent"
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })

  output$plot_dona_dias <- renderPlotly({
    s <- sem_sel()
    df_d <- conciliacion_f() %>%
      filter(Semana == s, !is.na(Dia_Real)) %>%
      mutate(dia = normalizar_dia_sem(Dia_Real)) %>%
      filter(!is.na(dia)) %>%
      group_by(dia) %>%
      summarise(kg = sum(Kg_SAP, na.rm = TRUE), .groups = "drop")

    if (nrow(df_d) == 0 || sum(df_d$kg) == 0) return(plotly_empty())

    cols <- unname(COLORES_DIA_ACP[df_d$dia])
    plot_ly(df_d, labels = ~dia, values = ~kg, type = "pie", hole = 0.58,
            marker = list(colors = cols, line = list(color = "#FFFFFF", width = 1.5)),
            textinfo = "label+percent", hovertemplate = "<b>%{label}</b><br>%{value:,.0f} kg (%{percent})<extra></extra>") %>%
      layout(showlegend = FALSE, margin = list(l = 8, r = 8, t = 8, b = 8),
             paper_bgcolor = "transparent", plot_bgcolor = "transparent") %>%
      plotly::config(displayModeBar = FALSE)
  })

  output$card_factor_floral <- renderUI({
    s <- sem_sel()
    cnt <- conteo_2026_f() %>% filter(Semana <= s)
    if (nrow(cnt) == 0) return(div(style = "font-size:12px;color:#64748B;", "Sin conteo floral disponible"))
    sems <- sort(unique(cnt$Semana), decreasing = TRUE)
    f_ult <- mean(cnt$Total_Floral_Pl[cnt$Semana == sems[1]], na.rm = TRUE)
    f_prev <- if (length(sems) >= 2) mean(cnt$Total_Floral_Pl[cnt$Semana == sems[2]], na.rm = TRUE) else NA_real_
    delta_f <- if (!is.na(f_prev) && f_prev > 0) (f_ult - f_prev) / f_prev * 100 else NA_real_
    mad_d <- mean(maduracion_f()$Dias_Maduracion, na.rm = TRUE)

    tagList(
      div(style = "display:flex;justify-content:space-between;align-items:center;",
          span(style = "font-size:12px;font-weight:700;", "Factor & Carga Floral"),
          span(class = "status-pill tabular", style = "padding:2px 8px;font-size:11px;", paste0("Conteo S", sems[1]))),
      div(class = "tabular", style = "font-size:22px;font-weight:700;margin:6px 0 2px 0;", paste0(fmt_num(f_ult, 1), " org/pl")),
      div(style = "font-size:11.5px;color:#64748B;",
          if (!is.na(delta_f)) span(class = ifelse(delta_f >= 0, "kpi-pos", "kpi-neg"),
                                    paste0(ifelse(delta_f >= 0, "+", ""), fmt_num(delta_f, 1), "% vs S", sems[2])) else "Primera lectura",
          span(paste0(" · Maduración: ", fmt_num(mad_d, 1), " d")))
    )
  })

  output$card_factor_rendimiento <- renderUI({
    s <- sem_sel()
    ha_sc <- sum(kmz_valvulas_unicas()$Area_Ha, na.rm = TRUE)

    calc_rend_sem <- function(sem_n, usar_ruta = FALSE) {
      if (usar_ruta) {
        c_r <- conciliacion_f() %>% filter(Campana == 2026, Semana == sem_n)
        if (sum(c_r$Ha_Ruta, na.rm = TRUE) > 0 && sum(c_r$Kg_SAP, na.rm = TRUE) > 0) {
          return(sum(c_r$Kg_SAP, na.rm = TRUE) / sum(c_r$Ha_Ruta, na.rm = TRUE))
        }
      }
      cs <- cosecha_2026_f() %>% filter(Semana == sem_n)
      kg_s <- sum(cs$Kg_Total, na.rm = TRUE)
      if (kg_s <= 0) return(NA_real_)
      ha_u <- cs %>% filter(!is.na(codigo_norm), !is.na(Area_Ha), Area_Ha > 0) %>%
        group_by(codigo_norm) %>% summarise(h = max(Area_Ha, na.rm = TRUE), .groups = "drop") %>%
        summarise(t = sum(h, na.rm = TRUE)) %>% pull(t)
      ha_den <- if (length(ha_u) == 1 && is.finite(ha_u) && ha_u > 0) ha_u else ha_sc
      if (is.finite(ha_den) && ha_den > 0) kg_s / ha_den else NA_real_
    }

    r_act <- calc_rend_sem(s, usar_ruta = TRUE)
    r_ant <- calc_rend_sem(s - 1L, usar_ruta = FALSE)
    delta_r <- if (!is.na(r_act) && !is.na(r_ant) && r_ant > 0) (r_act - r_ant) / r_ant * 100 else NA_real_

    fr_act <- frecuencia_f() %>% filter(Semana <= s)
    frec_val <- if (nrow(fr_act) > 0) mean(fr_act$Frec_Dias[fr_act$Semana == max(fr_act$Semana)], na.rm = TRUE) else NA_real_
    frec_obj <- mean(frec_obj_f()$Frec_Obj, na.rm = TRUE)

    tagList(
      div(style = "display:flex;justify-content:space-between;align-items:center;",
          span(style = "font-size:12px;font-weight:700;", "Rendimiento & Frecuencia"),
          span(class = "status-pill tabular", style = "padding:2px 8px;font-size:11px;",
               if (is.finite(frec_val)) paste0("Frec: ", fmt_num(frec_val, 1), " d") else paste0("S", s, " vs S", s - 1))),
      div(class = "tabular", style = "font-size:22px;font-weight:700;margin:6px 0 2px 0;",
          if (!is.na(r_act)) paste0(fmt_num(r_act, 0), " kg/ha") else "—"),
      div(style = "font-size:11.5px;color:#64748B;",
          if (!is.na(delta_r)) span(class = ifelse(delta_r >= 0, "kpi-pos", "kpi-warn"),
                                    paste0(ifelse(delta_r >= 0, "+", ""), fmt_num(delta_r, 1), "% vs S", s - 1)) else "Sin ref. S-1",
          if (is.finite(frec_obj)) span(paste0(" · Obj. Frec: ", fmt_num(frec_obj, 1), " d")) else span(paste0(" · S", s - 1, ": ", fmt_num(r_ant, 0), " kg/ha")))
    )
  })

  output$hm_evaluaciones_modulo <- renderPlotly({
    met <- input$hm_eval_metrica
    if (met == "frecuencia") {
      df <- frecuencia_f() %>% filter(!is.na(Modulo), Semana >= 20) %>% group_by(Modulo, Semana) %>%
        summarise(val = mean(Frec_Dias, na.rm = TRUE), .groups = "drop")
      unit_lbl <- "días"
      cscale <- list(c(0, "#C2E7C7"), c(0.3, "#D5E593"), c(0.55, "#E3D17A"), c(0.8, "#DA9B5F"), c(1, "#BF6A3B"))
      txt_fmt <- "%{z:.1f}"
    } else if (met %in% c("floral", "fruto")) {
      df <- conteo_2026_f() %>% filter(!is.na(Modulo), Semana >= 20) %>% group_by(Modulo, Semana) %>%
        summarise(val = if (met == "floral") mean(Total_Floral_Pl, na.rm = TRUE) else mean(Total_Fruto_Pl, na.rm = TRUE), .groups = "drop")
      unit_lbl <- if (met == "floral") "org/pl" else "frut/pl"
      cscale <- if (met == "floral") {
        list(c(0, "#FFFBEB"), c(0.4, "#FDE68A"), c(0.75, "#F59E0B"), c(1, "#92400E"))
      } else {
        list(c(0, "#ECFDF5"), c(0.4, "#A7F3D0"), c(0.75, "#10B981"), c(1, "#065F46"))
      }
      txt_fmt <- "%{z:.0f}"
    } else {
      c_hm <- cosecha_2026_f() %>% filter(!is.na(Modulo), Semana >= 20)
      ha_hm_unq <- c_hm %>%
        filter(!is.na(codigo_norm), !is.na(Area_Ha), Area_Ha > 0) %>%
        group_by(Modulo, Semana, codigo_norm) %>%
        summarise(ha_v = max(Area_Ha, na.rm = TRUE), .groups = "drop") %>%
        group_by(Modulo, Semana) %>%
        summarise(ha_unq = sum(ha_v, na.rm = TRUE), .groups = "drop")
      ha_hm_kmz <- kmz_valvulas_unicas() %>%
        group_by(Modulo) %>%
        summarise(ha_kmz = sum(Area_Ha, na.rm = TRUE), .groups = "drop")
      df <- c_hm %>%
        group_by(Modulo, Semana) %>%
        summarise(kg = sum(Kg_Total, na.rm = TRUE), .groups = "drop") %>%
        left_join(ha_hm_unq, by = c("Modulo", "Semana")) %>%
        left_join(ha_hm_kmz, by = "Modulo") %>%
        mutate(
          ha = ifelse(!is.na(ha_unq) & ha_unq > 0, ha_unq, ha_kmz),
          val = ifelse(!is.na(ha) & ha > 0, kg / ha, NA_real_)
        )
      unit_lbl <- "Kg/ha"
      cscale <- list(c(0, "#F8FAFC"), c(0.35, "#BFDBFE"), c(0.7, "#3B82F6"), c(1, "#1E3A8A"))
      txt_fmt <- "%{z:.0f}"
    }
    df <- df %>% filter(is.finite(val)) %>% mutate(ord = orden_semana_campana(Semana)) %>% arrange(ord)
    if (nrow(df) == 0) return(plotly_empty())

    # Enfocar las últimas 12 semanas para máxima legibilidad gerencial
    ult_sems <- tail(unique(df$Semana), 12)
    df <- df %>% filter(Semana %in% ult_sems) %>% mutate(Sem_Lbl = paste0("S", Semana))

    plot_ly(df, x = ~factor(Sem_Lbl, levels = unique(Sem_Lbl)),
            y = ~factor(Modulo, levels = rev(ordenar_modulos_acp(Modulo))),
            z = ~val, type = "heatmap", colorscale = cscale,
            texttemplate = txt_fmt, textfont = list(size = 10),
            colorbar = list(title = list(text = unit_lbl, font = list(size = 11)), thickness = 12),
            hovertemplate = paste0("<b>Módulo %{y} · %{x}</b><br>%{z:,.1f} ", unit_lbl, "<extra></extra>")) %>%
      layout(xaxis = list(title = "", side = "bottom"), yaxis = list(title = "Módulo"),
             margin = list(l = 52, r = 15, t = 10, b = 32),
             paper_bgcolor = "transparent", plot_bgcolor = "transparent") %>%
      plotly::config(displayModeBar = FALSE)
  })

  output$hm_clima_estacion <- renderPlotly({
    # Solo variables de Temperatura (°C) para mantener una escala térmica limpia y legible
    df <- ACP_DB$clima %>%
      filter(Zona == input$clima_zona_hm, Semana >= 20, grepl("Temp", Variable, ignore.case = TRUE)) %>%
      mutate(ord = orden_semana_campana(Semana)) %>%
      arrange(ord)
    if (nrow(df) == 0) return(plotly_empty())

    ult_sems <- tail(unique(df$Semana), 12)
    df <- df %>% filter(Semana %in% ult_sems) %>%
      mutate(
        Sem_Lbl = paste0("S", Semana),
        Var_Corta = case_when(
          grepl("M[aá]x", Variable, ignore.case = TRUE) ~ "T. Máxima (°C)",
          grepl("M[ií]n", Variable, ignore.case = TRUE) ~ "T. Mínima (°C)",
          TRUE ~ "T. Promedio (°C)"
        )
      )

    es_delta <- identical(input$clima_modo_hm, "delta")
    df$z_val <- if (es_delta) df$Delta_Hist else df$Valor

    cscale <- if (es_delta) {
      list(c(0, "#2563EB"), c(0.5, "#F8FAFC"), c(1, "#DC2626"))
    } else {
      list(c(0, "#EFF6FF"), c(0.45, "#FDE68A"), c(0.8, "#F97316"), c(1, "#B91C1C"))
    }

    plot_ly(df, x = ~factor(Sem_Lbl, levels = unique(Sem_Lbl)),
            y = ~factor(Var_Corta, levels = c("T. Mínima (°C)", "T. Promedio (°C)", "T. Máxima (°C)")),
            z = ~z_val, type = "heatmap", colorscale = cscale,
            zmid = if (es_delta) 0 else NULL,
            texttemplate = if (es_delta) "%{z:+.1f}°" else "%{z:.1f}°",
            textfont = list(size = 11),
            colorbar = list(title = list(text = if (es_delta) "Δ °C" else "°C", font = list(size = 11)), thickness = 12),
            hovertemplate = paste0("<b>", input$clima_zona_hm, " · %{x}</b><br>%{y}: <b>",
                                   if (es_delta) "%{z:+.1f} °C vs hist." else "%{z:.1f} °C", "</b><extra></extra>")) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = ""),
             margin = list(l = 110, r = 15, t = 10, b = 32),
             paper_bgcolor = "transparent", plot_bgcolor = "transparent") %>%
      plotly::config(displayModeBar = FALSE)
  })

  # ----------------------------------------------------------------------------
  # PANEL 3: RESUMEN & COMPARATIVO DE ESCENARIOS VS REAL (AGRUPABLE)
  # ----------------------------------------------------------------------------
  escenarios_semana_df <- reactive({
    s <- sem_sel()
    kg_proy <- sum(proy_2026_f()$Kg_Proy[proy_2026_f()$Semana == s], na.rm = TRUE)
    conc_s <- conciliacion_f() %>% filter(Campana == 2026, Semana == s)
    kg_real_tot <- if (nrow(conc_s) > 0 && sum(conc_s$Kg_SAP, na.rm = TRUE) > 0) sum(conc_s$Kg_SAP, na.rm = TRUE) else sum(cosecha_2026_f()$Kg_Total[cosecha_2026_f()$Semana == s], na.rm = TRUE)

    empty_esc <- tibble(
      Escenario_ID = character(), Escenario_Nombre = character(),
      Fecha = as.POSIXct(character()), Valvulas = integer(),
      Primer_Dia_Idx = integer(), Kg_Pendiente = numeric(),
      Kg_Real_Prev = numeric(), Kg_Real = numeric(),
      Total_Ajustado_Kg = numeric(), Proyeccion_Kg = numeric(),
      Delta_vs_Proy_Pct = numeric(), Delta_vs_Real_Pct = numeric()
    )

    # Kilos reales diarios SAP para calcular el Real Previo exacto antes del primer día ajustado de cada escenario
    kg_dias <- c(
      Lunes     = sum(conc_s$Kg_Lun, na.rm = TRUE),
      Martes    = sum(conc_s$Kg_Mar, na.rm = TRUE),
      Miércoles = sum(conc_s$Kg_Mie, na.rm = TRUE),
      Jueves    = sum(conc_s$Kg_Jue, na.rm = TRUE),
      Viernes   = sum(conc_s$Kg_Vie, na.rm = TRUE),
      Sábado    = sum(conc_s$Kg_Sab, na.rm = TRUE)
    )
    orden_dias <- names(kg_dias)

    # Usar Ediciones_Data oficial de cada escenario (sin residuos de días previos en Valvulas_Data)
    ed_s <- ajustes_ed_2026_f() %>% filter(Semana == s)
    if (nrow(ed_s) == 0) {
      # Fallback a ajustes_valvula si no hay Ediciones_Data en la semana
      aj_s <- ajustes_2026_f() %>% filter(Semana == s)
      if (nrow(aj_s) == 0) return(empty_esc)
      ed_s <- aj_s %>%
        transmute(Escenario_ID, Escenario_Nombre, Dia_Desde_Esc = NA_character_, Fecha_Ajuste_Esc,
                  Dia_Asignado, Kg_Editado = Kg_Asignado)
    }

    esc_df <- ed_s %>%
      mutate(dia_n = normalizar_dia_sem(Dia_Asignado),
             dia_idx = match(dia_n, orden_dias),
             dia_desde_n = normalizar_dia_sem(Dia_Desde_Esc),
             dia_desde_idx = match(dia_desde_n, orden_dias)) %>%
      group_by(Escenario_ID, Escenario_Nombre) %>%
      summarise(
        Fecha = max(Fecha_Ajuste_Esc, na.rm = TRUE),
        Valvulas = n(),
        Primer_Dia_Idx = coalesce(first(na.omit(dia_desde_idx)), suppressWarnings(min(dia_idx, na.rm = TRUE))),
        Kg_Pendiente = sum(Kg_Editado, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        Kg_Real_Prev = vapply(Primer_Dia_Idx, function(idx) {
          if (!is.finite(idx) || idx <= 1) return(0)
          sum(kg_dias[seq_len(idx - 1)], na.rm = TRUE)
        }, numeric(1)),
        Kg_Real_Prev = ifelse(Kg_Real_Prev == 0 & !is.na(Primer_Dia_Idx) & Primer_Dia_Idx > 1, kg_real_tot, Kg_Real_Prev),
        Kg_Real = kg_real_tot,
        Total_Ajustado_Kg = Kg_Real_Prev + Kg_Pendiente,
        Proyeccion_Kg = kg_proy,
        Delta_vs_Proy_Pct = if (is.finite(kg_proy) && kg_proy > 0) (Total_Ajustado_Kg - kg_proy) / kg_proy * 100 else NA_real_,
        Delta_vs_Real_Pct = if (is.finite(kg_real_tot) && kg_real_tot > 0) (Total_Ajustado_Kg - kg_real_tot) / kg_real_tot * 100 else NA_real_
      ) %>%
      arrange(desc(Fecha))

    # Evitar duplicar "Ajuste Activo" cuando su total es idéntico al último escenario guardado
    if (nrow(esc_df) > 1 && any(grepl("^Ajuste Activo", esc_df$Escenario_Nombre))) {
      no_act <- esc_df %>% filter(!grepl("^Ajuste Activo", Escenario_Nombre))
      act <- esc_df %>% filter(grepl("^Ajuste Activo", Escenario_Nombre))
      if (nrow(no_act) > 0 && abs(act$Kg_Pendiente[1] - no_act$Kg_Pendiente[1]) < 50) {
        esc_df <- no_act
      }
    }
    esc_df
  })

  resumen_agrupado_df <- reactive({
    cols_g <- grp_cols()
    s <- sem_sel()

    # Proyecciones vienen a nivel Módulo-Turno-Variedad (si se pide Válvula, se agrupa sin Válvula para Proy o se omite Valvula)
    cols_p <- intersect(cols_g, names(proy_2026_f()))
    cols_r <- intersect(cols_g, names(cosecha_2026_f()))
    cols_a <- intersect(cols_g, names(ajustes_2026_f()))
    cols_c <- intersect(cols_g, names(conteo_2026_f()))

    # Claves comunes efectivas (si Valvula está activa, cosecha/ajustes/conteo agrupan por Valvula y proy se omite o prorratea)
    cols_join <- if ("Valvula" %in% cols_g) cols_r else cols_p
    if (length(cols_join) == 0) cols_join <- "Programa"

    r <- cosecha_2026_f() %>% filter(Semana == s) %>%
      group_by(across(all_of(cols_join))) %>%
      summarise(Real_t = sum(Kg_Total, na.rm = TRUE) / 1000, Area_ha = sum(Area_Ha, na.rm = TRUE), .groups = "drop")

    if (!("Valvula" %in% cols_join) && length(cols_p) > 0) {
      p <- proy_2026_f() %>% filter(Semana == s) %>%
        group_by(across(all_of(cols_join))) %>%
        summarise(Proy_t = sum(Kg_Proy, na.rm = TRUE) / 1000, .groups = "drop")
    } else {
      p <- r %>% select(all_of(cols_join)) %>% mutate(Proy_t = NA_real_)
    }

    # Último escenario de ajuste (misma lógica exacta de Actualización Semanal: Real Previo < Dia_Desde + Ediciones >= Dia_Desde)
    orden_dias_r <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado")
    cols_kg_dias <- c("Kg_Lun", "Kg_Mar", "Kg_Mie", "Kg_Jue", "Kg_Vie", "Kg_Sab")
    conc_s <- conciliacion_f() %>% filter(Campana == 2026, Semana == s)

    ed_s_r <- ajustes_ed_2026_f() %>% filter(Semana == s)
    aj_s_r <- ajustes_2026_f() %>% filter(Semana == s)

    tiene_esc_sem <- FALSE
    primer_dia_idx_ult <- NA_integer_
    a <- r %>% select(all_of(cols_join)) %>% mutate(Pend_t = 0)

    if (nrow(ed_s_r) > 0 && all(cols_join %in% names(ed_s_r))) {
      ult_info <- ed_s_r %>%
        mutate(d_idx = match(normalizar_dia_sem(Dia_Asignado), orden_dias_r),
               dd_idx = match(normalizar_dia_sem(Dia_Desde_Esc), orden_dias_r)) %>%
        group_by(Escenario_ID) %>%
        summarise(f = max(Fecha_Ajuste_Esc, na.rm = TRUE),
                  p_idx = coalesce(first(na.omit(dd_idx)), suppressWarnings(min(d_idx, na.rm = TRUE))),
                  .groups = "drop") %>%
        arrange(desc(f)) %>% slice(1)
      ult_id <- ult_info$Escenario_ID[1]
      primer_dia_idx_ult <- ult_info$p_idx[1]
      tiene_esc_sem <- TRUE
      a <- ed_s_r %>% filter(Escenario_ID == ult_id) %>%
        group_by(across(all_of(cols_join))) %>%
        summarise(Pend_t = sum(Kg_Editado, na.rm = TRUE) / 1000, .groups = "drop")
    } else if (nrow(aj_s_r) > 0 && all(cols_join %in% names(aj_s_r))) {
      ult_info <- aj_s_r %>%
        mutate(d_idx = match(normalizar_dia_sem(Dia_Asignado), orden_dias_r)) %>%
        group_by(Escenario_ID) %>%
        summarise(f = max(Fecha_Ajuste_Esc, na.rm = TRUE),
                  p_idx = suppressWarnings(min(d_idx, na.rm = TRUE)),
                  .groups = "drop") %>%
        arrange(desc(f)) %>% slice(1)
      ult_id <- ult_info$Escenario_ID[1]
      primer_dia_idx_ult <- ult_info$p_idx[1]
      tiene_esc_sem <- TRUE
      a <- aj_s_r %>% filter(Escenario_ID == ult_id) %>%
        group_by(across(all_of(cols_join))) %>%
        summarise(Pend_t = sum(Kg_Asignado, na.rm = TRUE) / 1000, .groups = "drop")
    }

    # Real Previo por grupo (solo días estrictamente anteriores a Dia_Desde del último escenario)
    if (tiene_esc_sem && is.finite(primer_dia_idx_ult) && primer_dia_idx_ult > 1L && nrow(conc_s) > 0 && all(cols_join %in% names(conc_s))) {
      cols_prev <- cols_kg_dias[seq_len(min(primer_dia_idx_ult - 1L, 6L))]
      real_prev_df <- conc_s %>%
        mutate(.kg_prev_row = rowSums(across(all_of(cols_prev)), na.rm = TRUE)) %>%
        group_by(across(all_of(cols_join))) %>%
        summarise(Real_Prev_t = sum(.kg_prev_row, na.rm = TRUE) / 1000, .groups = "drop")
    } else {
      real_prev_df <- r %>% select(all_of(cols_join)) %>% mutate(Real_Prev_t = 0)
    }

    cnt <- conteo_2026_f() %>% filter(Semana <= s)
    if (nrow(cnt) > 0 && all(cols_join %in% names(cnt))) {
      us <- max(cnt$Semana, na.rm = TRUE)
      c_df <- cnt %>% filter(Semana == us) %>%
        group_by(across(all_of(cols_join))) %>%
        summarise(Floral_pl = mean(Total_Floral_Pl, na.rm = TRUE), Fruto_pl = mean(Total_Fruto_Pl, na.rm = TRUE), .groups = "drop")
    } else {
      c_df <- r %>% select(all_of(cols_join)) %>% mutate(Floral_pl = NA_real_, Fruto_pl = NA_real_)
    }

    fr <- frecuencia_f() %>% filter(Semana <= s)
    if (nrow(fr) > 0 && all(cols_join %in% names(fr))) {
      uf <- max(fr$Semana, na.rm = TRUE)
      f_df <- fr %>% filter(Semana == uf) %>%
        group_by(across(all_of(cols_join))) %>%
        summarise(Frec_d = mean(Frec_Dias, na.rm = TRUE), .groups = "drop")
    } else {
      f_df <- r %>% select(all_of(cols_join)) %>% mutate(Frec_d = NA_real_)
    }

    # Área total del grupo (KMZ) + Ha recorrida en Ruta de Cosecha para % Término y % Área
    k_area <- kmz_valvulas_unicas()
    if (nrow(k_area) > 0 && all(cols_join %in% names(k_area))) {
      area_kmz_df <- k_area %>%
        group_by(across(all_of(cols_join))) %>%
        summarise(Area_KMZ_ha = sum(Area_Ha, na.rm = TRUE), .groups = "drop")
    } else {
      area_kmz_df <- r %>% select(all_of(cols_join)) %>% mutate(Area_KMZ_ha = NA_real_)
    }

    if (nrow(conc_s) > 0 && all(cols_join %in% names(conc_s))) {
      ruta_ha_df <- conc_s %>%
        group_by(across(all_of(cols_join))) %>%
        summarise(Ha_Recorrida = sum(Ha_Ruta, na.rm = TRUE), .groups = "drop")
    } else {
      ruta_ha_df <- r %>% select(all_of(cols_join)) %>% mutate(Ha_Recorrida = 0)
    }

    res_out <- p %>%
      full_join(r, by = cols_join) %>%
      left_join(a, by = cols_join) %>%
      left_join(real_prev_df, by = cols_join) %>%
      left_join(area_kmz_df, by = cols_join) %>%
      left_join(ruta_ha_df, by = cols_join) %>%
      left_join(c_df, by = cols_join) %>%
      left_join(f_df, by = cols_join) %>%
      mutate(
        Proy_t = round(coalesce(Proy_t, 0), 1),
        Real_t = round(coalesce(Real_t, 0), 1),
        Ultimo_Ajuste_t = if (tiene_esc_sem) round(coalesce(Real_Prev_t, 0) + coalesce(Pend_t, 0), 1) else NA_real_,
        Delta_Pct = ifelse(!is.na(Ultimo_Ajuste_t) & Proy_t > 0, round((Ultimo_Ajuste_t - Proy_t) / Proy_t * 100, 1), NA_real_),
        Delta_Real_Pct = ifelse(!is.na(Ultimo_Ajuste_t) & Real_t > 0, round((Ultimo_Ajuste_t - Real_t) / Real_t * 100, 1), NA_real_),
        Area_ha = round(ifelse(!is.na(Area_KMZ_ha) & Area_KMZ_ha > 0, Area_KMZ_ha, coalesce(Area_ha, 0)), 1),
        Ha_Recorrida = round(coalesce(Ha_Recorrida, 0), 1),
        Pct_Termino = ifelse(Area_ha > 0, round(pmin(100, (Ha_Recorrida / Area_ha) * 100), 1), NA_real_),
        Frec_d = round(Frec_d, 1),
        Floral_pl = round(Floral_pl, 1),
        Fruto_pl = round(Fruto_pl, 1)
      ) %>%
      select(-Pend_t, -Real_Prev_t, -Area_KMZ_ha) %>%
      mutate(across(any_of("Programa"), etiqueta_programa_comercial)) %>%
      arrange(desc(coalesce(Ultimo_Ajuste_t, 0)), desc(Proy_t))

    tot_area_res <- sum(res_out$Area_ha, na.rm = TRUE)
    res_out %>%
      mutate(Area_Pct = ifelse(tot_area_res > 0, round((Area_ha / tot_area_res) * 100, 1), 0))
  })

  output$titulo_resumen_agrupado <- renderText({
    paste0("Resumen Agrupado por ", grp_label(), " (Semana ", sem_sel(), ")")
  })

  output$plot_escenarios_vs_real <- renderPlotly({
    df <- escenarios_semana_df()
    if (nrow(df) > 0 && "Fecha" %in% names(df)) df <- df %>% arrange(Fecha)
    s <- sem_sel()
    proy_t <- sum(proy_2026_f()$Kg_Proy[proy_2026_f()$Semana == s], na.rm = TRUE) / 1000
    conc_s <- conciliacion_f() %>% filter(Campana == 2026, Semana == s)
    real_t <- (if (nrow(conc_s) > 0 && sum(conc_s$Kg_SAP, na.rm = TRUE) > 0) sum(conc_s$Kg_SAP, na.rm = TRUE) else sum(cosecha_2026_f()$Kg_Total[cosecha_2026_f()$Semana == s], na.rm = TRUE)) / 1000

    # Construir barras horizontales limpias: Proyección Oficial, Cosecha Real y cada Escenario (Total Semanal Exacto)
    barras <- tibble(
      Etiqueta = c("Proyección Oficial", paste0("Cosecha Real S", s)),
      Ton      = c(proy_t, real_t),
      Color    = c("#3B82F6", "#0F172A"),
      Texto    = c(
        paste0(fmt_num(proy_t, 1), " t"),
        paste0(fmt_num(real_t, 1), " t (Real)")
      )
    )

    if (nrow(df) > 0) {
      esc_bars <- df %>%
        rowwise() %>%
        mutate(
          pct_lbl = if (!is.na(Delta_vs_Real_Pct) && real_t > 0) {
            paste0(if (Delta_vs_Real_Pct >= 0) "+" else "", fmt_num(Delta_vs_Real_Pct, 1), "% vs Real")
          } else if (!is.na(Delta_vs_Proy_Pct)) {
            paste0(if (Delta_vs_Proy_Pct >= 0) "+" else "", fmt_num(Delta_vs_Proy_Pct, 1), "% vs Proy")
          } else {
            ""
          },
          Texto = paste0(fmt_num(Total_Ajustado_Kg / 1000, 1), " t", if (nzchar(pct_lbl)) paste0(" (", pct_lbl, ")") else "")
        ) %>%
        ungroup() %>%
        transmute(
          Etiqueta = Escenario_Nombre,
          Ton      = Total_Ajustado_Kg / 1000,
          Color    = "#10B981",
          Texto    = Texto
        )
      barras <- bind_rows(barras, esc_bars)
    }

    barras <- barras %>% mutate(Etiqueta = factor(Etiqueta, levels = rev(Etiqueta)))
    max_x <- max(c(barras$Ton, 1), na.rm = TRUE) * 1.45

    plot_ly(barras, x = ~Ton, y = ~Etiqueta, type = "bar", orientation = "h",
            marker = list(color = ~Color, line = list(width = 0)),
            text = ~Texto, textposition = "outside", cliponaxis = FALSE,
            textfont = list(size = 11.5, color = "#0F172A"),
            hovertemplate = "<b>%{y}</b><br>%{text}<extra></extra>") %>%
      layout(
        xaxis = list(title = "Toneladas (t)", range = c(0, max_x), gridcolor = "#F1F5F9"),
        yaxis = list(title = ""),
        shapes = list(
          list(type = "line", x0 = real_t, x1 = real_t, y0 = -0.5, y1 = nrow(barras) - 0.5,
               line = list(color = "#0F172A", width = 1.6, dash = "dot"))
        ),
        margin = list(l = 175, r = 45, t = 12, b = 35),
        paper_bgcolor = "transparent", plot_bgcolor = "transparent"
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })

  output$plot_resumen_agrupado <- renderPlotly({
    df <- resumen_agrupado_df()
    cols_g <- intersect(grp_cols(), names(df))
    if (nrow(df) == 0 || length(cols_g) == 0) return(plotly_empty())

    df <- df %>%
      mutate(Etiqueta = apply(select(., all_of(cols_g)), 1, function(r) paste(r, collapse = " · "))) %>%
      head(18)

    plot_ly(df, x = ~factor(Etiqueta, levels = unique(Etiqueta))) %>%
      add_bars(y = ~Proy_t, name = "Proyección", marker = list(color = "#93C5FD")) %>%
      add_bars(y = ~Ultimo_Ajuste_t, name = "Último Ajuste", marker = list(color = "#10B981")) %>%
      add_bars(y = ~Real_t, name = "Real", marker = list(color = "#0F172A")) %>%
      layout(
        barmode = "group",
        xaxis = list(title = ""),
        yaxis = list(title = "Toneladas (t)", gridcolor = "#F1F5F9"),
        legend = list(orientation = "h", y = 1.15, x = 0),
        margin = list(l = 45, r = 15, t = 25, b = 75),
        paper_bgcolor = "transparent", plot_bgcolor = "transparent"
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })

  # Helpers de badges HTML idénticos a Comparativa de Escenarios de Actualización Semanal
  badge_pct_termino_dt <- function(pct) {
    dplyr::case_when(
      is.na(pct)   ~ '<span style="color:#94A3B8;font-weight:700;">-</span>',
      pct >= 99.5  ~ '<span style="background:rgba(52,199,89,0.12);color:#16A34A;padding:3px 9px;border-radius:7px;font-weight:800;font-size:12px;white-space:nowrap;">&#9679; 100%</span>',
      pct > 0      ~ sprintf('<span style="background:rgba(0,122,255,0.12);color:#0284C7;padding:3px 9px;border-radius:7px;font-weight:800;font-size:12px;white-space:nowrap;">&#9679; %1.1f%%</span>', pct),
      TRUE         ~ '<span style="background:rgba(142,142,147,0.12);color:#64748B;padding:3px 9px;border-radius:7px;font-weight:700;font-size:12px;white-space:nowrap;">0.0%</span>'
    )
  }

  badge_pct_desvio_dt <- function(pct) {
    dplyr::case_when(
      is.na(pct) ~ '<span style="color:#94A3B8;font-weight:700;">-</span>',
      pct > 0    ~ sprintf('<span style="background:rgba(52,199,89,0.12);color:#16A34A;padding:3px 9px;border-radius:7px;font-weight:800;font-size:12px;white-space:nowrap;font-variant-numeric:tabular-nums;">&#9679; %+1.1f%%</span>', pct),
      pct < 0    ~ sprintf('<span style="background:rgba(239,68,68,0.12);color:#DC2626;padding:3px 9px;border-radius:7px;font-weight:800;font-size:12px;white-space:nowrap;font-variant-numeric:tabular-nums;">&#9679; %+1.1f%%</span>', pct),
      TRUE       ~ '<span style="background:rgba(142,142,147,0.12);color:#475569;padding:3px 9px;border-radius:7px;font-weight:700;font-size:12px;white-space:nowrap;">0.0%</span>'
    )
  }

  output$tbl_escenarios_semana <- renderDT({
    s <- sem_sel()
    df <- escenarios_semana_df()
    proy_t <- sum(proy_2026_f()$Kg_Proy[proy_2026_f()$Semana == s], na.rm = TRUE) / 1000
    conc_s <- conciliacion_f() %>% filter(Campana == 2026, Semana == s)
    real_t <- (if (nrow(conc_s) > 0 && sum(conc_s$Kg_SAP, na.rm = TRUE) > 0) {
      sum(conc_s$Kg_SAP, na.rm = TRUE)
    } else {
      sum(cosecha_2026_f()$Kg_Total[cosecha_2026_f()$Semana == s], na.rm = TRUE)
    }) / 1000

    pct_proy_vs_real <- if (real_t > 0 && proy_t > 0) round(((proy_t - real_t) / real_t) * 100, 1) else NA_real_

    # Fila base de Proyección Oficial + cada escenario guardado con colores y desviaciones
    fila_proy <- tibble(
      Escenario = '<span style="background:rgba(59,130,246,0.12);color:#1D4ED8;padding:3px 9px;border-radius:7px;font-weight:800;font-size:12px;white-space:nowrap;">&#9679; Proyección Oficial</span>',
      Fecha = paste0("Semana ", s),
      `Proy. (t)` = format(round(proy_t, 1), big.mark = ","),
      `Real SAP (t)` = sprintf('<span style="font-weight:800;color:#0F172A;">%s</span>', format(round(real_t, 1), big.mark = ",")),
      `Pend. (t)` = "-",
      `Total Aj. (t)` = sprintf('<span style="font-weight:700;color:#1D4ED8;">%s</span>', format(round(proy_t, 1), big.mark = ",")),
      `% vs Proy` = badge_pct_desvio_dt(0),
      `% vs Real` = badge_pct_desvio_dt(pct_proy_vs_real)
    )

    if (nrow(df) > 0) {
      palette_esc <- c("#4338CA", "#B45309", "#6D28D9", "#0369A1", "#BE185D", "#0F766E")
      df_s <- df %>%
        mutate(
          idx_col = ((row_number() - 1L) %% length(palette_esc)) + 1L,
          col_hex = palette_esc[idx_col],
          tot_aj_t = Total_Ajustado_Kg / 1000,
          pct_real_v = round(Delta_vs_Real_Pct, 1)
        ) %>%
        transmute(
          Escenario = sprintf('<span style="color:%s;font-weight:700;">%s</span>', col_hex, htmltools::htmlEscape(Escenario_Nombre)),
          Fecha = format(Fecha, "%d/%m %H:%M"),
          `Proy. (t)` = format(round(proy_t, 1), big.mark = ","),
          `Real SAP (t)` = sprintf('<span style="font-weight:800;color:#0F172A;">%s</span>', format(round(Kg_Real / 1000, 1), big.mark = ",")),
          `Pend. (t)` = format(round(Kg_Pendiente / 1000, 1), big.mark = ","),
          `Total Aj. (t)` = sprintf('<span style="font-weight:800;color:#0F172A;">%s</span>', format(round(tot_aj_t, 1), big.mark = ",")),
          `% vs Proy` = badge_pct_desvio_dt(round(Delta_vs_Proy_Pct, 1)),
          `% vs Real` = badge_pct_desvio_dt(pct_real_v)
        )
      df_final <- bind_rows(fila_proy, df_s)
    } else {
      df_final <- fila_proy
    }

    datatable(
      df_final,
      rownames = FALSE,
      escape = FALSE,
      options = list(
        pageLength = 8,
        dom = "tp",
        scrollX = TRUE,
        columnDefs = list(
          list(className = "dt-right", targets = c(2, 3, 4, 5)),
          list(className = "dt-center", targets = c(1, 6, 7))
        )
      )
    )
  })

  output$tbl_resumen_agrupado <- renderDT({
    df <- resumen_agrupado_df()
    if (nrow(df) == 0) {
      return(datatable(tibble(Mensaje = "Sin registros para los filtros seleccionados"),
                       options = list(dom = "t"), rownames = FALSE))
    }

    cols_g <- intersect(grp_cols(), names(df))
    if (length(cols_g) == 0) cols_g <- names(df)[1]

    df_tab <- df[, cols_g, drop = FALSE]
    if ("Programa" %in% names(df_tab)) {
      names(df_tab)[names(df_tab) == "Programa"] <- "Programa Comercial"
    }

    df_tab$`% Término` <- badge_pct_termino_dt(df$Pct_Termino)
    df_tab$`Área (ha · %)` <- sprintf(
      '<span style="font-weight:700;color:#0F172A;">%s ha</span> <span style="color:#64748B;font-size:11.5px;font-weight:600;">(%1.1f%%)</span>',
      format(round(df$Area_ha, 1), big.mark = ","),
      coalesce(df$Area_Pct, 0)
    )
    df_tab$`Proy. (t)` <- format(round(df$Proy_t, 1), big.mark = ",")
    df_tab$`Últ. Ajuste (t)` <- ifelse(
      is.finite(df$Ultimo_Ajuste_t),
      sprintf('<span style="font-weight:800;color:#4338CA;">%s</span>', format(round(df$Ultimo_Ajuste_t, 1), big.mark = ",")),
      '<span style="color:#94A3B8;">-</span>'
    )
    df_tab$`Real SAP (t)` <- sprintf('<span style="font-weight:800;color:#0F172A;">%s</span>', format(round(df$Real_t, 1), big.mark = ","))
    df_tab$`% vs Proy` <- badge_pct_desvio_dt(df$Delta_Pct)
    df_tab$`% vs Real` <- badge_pct_desvio_dt(df$Delta_Real_Pct)
    df_tab$`Frec. (d)` <- ifelse(is.finite(df$Frec_d), format(round(df$Frec_d, 1), nsmall = 1), "-")
    df_tab$`Floral/pl` <- ifelse(is.finite(df$Floral_pl), format(round(df$Floral_pl, 1), nsmall = 1), "-")
    df_tab$`Fruto/pl`  <- ifelse(is.finite(df$Fruto_pl), format(round(df$Fruto_pl, 1), nsmall = 1), "-")

    # Fila TOTAL (tfoot) idéntica a Comparativa de Escenarios en Actualización Semanal
    tot_area <- sum(df$Area_ha, na.rm = TRUE)
    tot_rec  <- sum(df$Ha_Recorrida, na.rm = TRUE)
    tot_term <- if (tot_area > 0) round(pmin(100, (tot_rec / tot_area) * 100), 1) else NA_real_
    tot_proy <- sum(df$Proy_t, na.rm = TRUE)
    hay_aj   <- any(is.finite(df$Ultimo_Ajuste_t))
    tot_aj   <- if (hay_aj) sum(df$Ultimo_Ajuste_t, na.rm = TRUE) else NA_real_
    tot_real <- sum(df$Real_t, na.rm = TRUE)
    pct_proy_tot <- if (hay_aj && tot_proy > 0) round(((tot_aj - tot_proy) / tot_proy) * 100, 1) else NA_real_
    pct_real_tot <- if (hay_aj && tot_real > 0) round(((tot_aj - tot_real) / tot_real) * 100, 1) else NA_real_
    frec_prom <- mean(df$Frec_d, na.rm = TRUE)
    flor_prom <- mean(df$Floral_pl, na.rm = TRUE)
    frut_prom <- mean(df$Fruto_pl, na.rm = TRUE)

    tfoot_cells <- list()
    for (i in seq_along(cols_g)) {
      tfoot_cells[[length(tfoot_cells) + 1]] <- if (i == 1) tags$th("TOTAL", class = "dt-left") else tags$th("—", class = "dt-center")
    }
    tfoot_cells[[length(tfoot_cells) + 1]] <- tags$th(HTML(badge_pct_termino_dt(tot_term)), class = "dt-center")
    tfoot_cells[[length(tfoot_cells) + 1]] <- tags$th(HTML(sprintf("%s ha <span style='color:#64748B;font-weight:600;'>(100%%)</span>", format(round(tot_area, 1), big.mark = ","))), class = "dt-right")
    tfoot_cells[[length(tfoot_cells) + 1]] <- tags$th(format(round(tot_proy, 1), big.mark = ","), class = "dt-right")
    tfoot_cells[[length(tfoot_cells) + 1]] <- tags$th(HTML(if (hay_aj) sprintf("<span style='color:#4338CA;'>%s</span>", format(round(tot_aj, 1), big.mark = ",")) else "<span style='color:#94A3B8;'>-</span>"), class = "dt-right")
    tfoot_cells[[length(tfoot_cells) + 1]] <- tags$th(format(round(tot_real, 1), big.mark = ","), class = "dt-right")
    tfoot_cells[[length(tfoot_cells) + 1]] <- tags$th(HTML(badge_pct_desvio_dt(pct_proy_tot)), class = "dt-center")
    tfoot_cells[[length(tfoot_cells) + 1]] <- tags$th(HTML(badge_pct_desvio_dt(pct_real_tot)), class = "dt-center")
    tfoot_cells[[length(tfoot_cells) + 1]] <- tags$th(if (is.finite(frec_prom)) format(round(frec_prom, 1), nsmall = 1) else "-", class = "dt-right")
    tfoot_cells[[length(tfoot_cells) + 1]] <- tags$th(if (is.finite(flor_prom)) format(round(flor_prom, 1), nsmall = 1) else "-", class = "dt-right")
    tfoot_cells[[length(tfoot_cells) + 1]] <- tags$th(if (is.finite(frut_prom)) format(round(frut_prom, 1), nsmall = 1) else "-", class = "dt-right")

    sketch_resumen <- htmltools::withTags(table(
      class = "display",
      thead(tr(lapply(names(df_tab), th))),
      tfoot(tr(tfoot_cells))
    ))

    n_dims <- length(cols_g)
    datatable(
      df_tab,
      container = sketch_resumen,
      rownames = FALSE,
      escape = FALSE,
      options = list(
        pageLength = 12,
        dom = "frtip",
        scrollX = TRUE,
        columnDefs = list(
          list(className = "dt-center", targets = c(n_dims, n_dims + 5, n_dims + 6)),
          list(className = "dt-right",  targets = c(n_dims + 1, n_dims + 2, n_dims + 3, n_dims + 4, n_dims + 7, n_dims + 8, n_dims + 9))
        )
      )
    )
  })

  # ----------------------------------------------------------------------------
  # PANEL 4: MOTOR DE ALERTAS DE DESTRABE Y SESGO DE PROYECCIÓN
  # ----------------------------------------------------------------------------
  destrabe_df <- reactive({
    s <- sem_sel()
    s_prev <- s - 1L

    # 1. Proyección S y S-1 por Módulo-Turno-Variedad
    proy_s <- proy_2026_f() %>% filter(Semana == s) %>%
      group_by(Breeder, Modulo, Turno, Variedad) %>%
      summarise(Proy_S_Kg = sum(Kg_Proy, na.rm = TRUE), .groups = "drop")

    proy_s1 <- proy_2026_f() %>% filter(Semana == s_prev) %>%
      group_by(Modulo, Turno, Variedad) %>%
      summarise(Proy_S1_Kg = sum(Kg_Proy, na.rm = TRUE), .groups = "drop")

    # 2. Cosecha Real S-1 por Módulo-Turno-Variedad
    real_s1 <- cosecha_2026_f() %>% filter(Semana == s_prev) %>%
      group_by(Modulo, Turno, Variedad) %>%
      summarise(Real_S1_Kg = sum(Kg_Total, na.rm = TRUE), .groups = "drop")

    # Error % de Turnos Hermanos en S-1 por Módulo Desagregado
    err_mod_s1 <- proy_s1 %>%
      full_join(real_s1, by = c("Modulo", "Turno", "Variedad")) %>%
      group_by(Modulo) %>%
      summarise(
        p_m = sum(Proy_S1_Kg, na.rm = TRUE),
        r_m = sum(Real_S1_Kg, na.rm = TRUE),
        Error_Hermanos_S1_Pct = if (p_m > 0) (r_m - p_m) / p_m * 100 else NA_real_,
        .groups = "drop"
      ) %>%
      select(Modulo, Error_Hermanos_S1_Pct)

    # 3. Conteo de Fruta reciente (S-1 vs S-2) por Módulo-Turno
    cnt_sub <- conteo_2026_f() %>% filter(Semana <= s)
    if (nrow(cnt_sub) > 0) {
      sems_cnt <- sort(unique(cnt_sub$Semana), decreasing = TRUE)
      s_c1 <- sems_cnt[1]
      s_c2 <- if (length(sems_cnt) >= 2) sems_cnt[2] else NA_integer_

      cnt_1 <- cnt_sub %>% filter(Semana == s_c1) %>%
        mutate(Avanzada_Pl = coalesce(Fase1_Pl, 0) + coalesce(Fase2_Pl, 0) + coalesce(Crema_Pl, 0) + coalesce(Madura_Pl, 0)) %>%
        group_by(Modulo, Turno) %>%
        summarise(Verde_Pl = mean(Verde_Pl, na.rm = TRUE), Avanzada_S1 = mean(Avanzada_Pl, na.rm = TRUE), .groups = "drop")

      cnt_2 <- if (!is.na(s_c2)) {
        cnt_sub %>% filter(Semana == s_c2) %>%
          mutate(Avanzada_Pl = coalesce(Fase1_Pl, 0) + coalesce(Fase2_Pl, 0) + coalesce(Crema_Pl, 0) + coalesce(Madura_Pl, 0)) %>%
          group_by(Modulo, Turno) %>%
          summarise(Avanzada_S2 = mean(Avanzada_Pl, na.rm = TRUE), .groups = "drop")
      } else {
        tibble(Modulo = character(), Turno = character(), Avanzada_S2 = numeric())
      }

      cnt_join <- cnt_1 %>% left_join(cnt_2, by = c("Modulo", "Turno")) %>%
        mutate(
          Ratio_Verde_Avanz = ifelse(Avanzada_S1 > 0.5, Verde_Pl / Avanzada_S1, ifelse(Verde_Pl > 0, Verde_Pl, 0)),
          Salto_Avanz_Pct   = ifelse(!is.na(Avanzada_S2) & Avanzada_S2 > 1, (Avanzada_S1 - Avanzada_S2) / Avanzada_S2 * 100, NA_real_)
        )
    } else {
      cnt_join <- tibble(Modulo = character(), Turno = character(), Verde_Pl = numeric(),
                         Avanzada_S1 = numeric(), Ratio_Verde_Avanz = numeric(), Salto_Avanz_Pct = numeric())
    }

    base_d <- proy_s %>%
      left_join(proy_s1, by = c("Modulo", "Turno", "Variedad")) %>%
      left_join(real_s1, by = c("Modulo", "Turno", "Variedad")) %>%
      left_join(err_mod_s1, by = "Modulo") %>%
      left_join(cnt_join, by = c("Modulo", "Turno")) %>%
      mutate(
        Real_S1_Kg = coalesce(Real_S1_Kg, 0),
        Proy_S1_Kg = coalesce(Proy_S1_Kg, 0),
        Var_Proy_vs_RealS1_Pct = ifelse(Real_S1_Kg > 50, (Proy_S_Kg - Real_S1_Kg) / Real_S1_Kg * 100, NA_real_),
        Error_Turno_S1_Pct     = ifelse(Proy_S1_Kg > 50, (Real_S1_Kg - Proy_S1_Kg) / Proy_S1_Kg * 100, NA_real_),
        # Score compuesto de Riesgo de Destrabe (0 a 100)
        pts_verde   = ifelse(!is.na(Verde_Pl) & Verde_Pl >= 150 & coalesce(Ratio_Verde_Avanz, 0) >= 4, 30,
                             ifelse(!is.na(Verde_Pl) & Verde_Pl >= 100 & coalesce(Ratio_Verde_Avanz, 0) >= 2.5, 18, 0)),
        pts_caida   = ifelse(!is.na(Var_Proy_vs_RealS1_Pct) & Var_Proy_vs_RealS1_Pct <= -25, 25,
                             ifelse(!is.na(Var_Proy_vs_RealS1_Pct) & Var_Proy_vs_RealS1_Pct <= -10, 12, 0)),
        pts_salto   = ifelse(!is.na(Salto_Avanz_Pct) & Salto_Avanz_Pct >= 35, 25,
                             ifelse(!is.na(Salto_Avanz_Pct) & Salto_Avanz_Pct >= 15, 12, 0)),
        pts_hermano = ifelse(!is.na(Error_Hermanos_S1_Pct) & Error_Hermanos_S1_Pct >= 20, 20,
                             ifelse(!is.na(Error_Hermanos_S1_Pct) & Error_Hermanos_S1_Pct >= 10, 10, 0)),
        Score       = pmin(100, pts_verde + pts_caida + pts_salto + pts_hermano),
        es_sobreproy = !is.na(Var_Proy_vs_RealS1_Pct) & Var_Proy_vs_RealS1_Pct >= 30 &
                       coalesce(Verde_Pl, 0) < 100 & coalesce(Error_Hermanos_S1_Pct, 0) <= -10,
        Nivel = case_when(
          Score >= 55 & coalesce(Error_Turno_S1_Pct, 0) >= 35 ~ "ROJA_COLA",
          Score >= 55                                         ~ "ROJA_NUEVO",
          Score >= 30                                         ~ "AMBAR",
          es_sobreproy                                        ~ "AZUL_SOBREPROY",
          TRUE                                                ~ "NORMAL"
        ),
        Nivel_Label = case_when(
          Nivel == "ROJA_NUEVO"     ~ "Roja — Destrabe Nuevo",
          Nivel == "ROJA_COLA"      ~ "Roja — Cola",
          Nivel == "AMBAR"          ~ "Ámbar",
          Nivel == "AZUL_SOBREPROY" ~ "Azul — Sobreproyección",
          TRUE                      ~ "Normal"
        )
      ) %>%
      arrange(desc(Score), desc(Verde_Pl))

    base_d
  })

  destrabe_filtrado_df <- reactive({
    df <- destrabe_df()
    niv <- input$filtro_nivel_destrabe
    if (!is.null(niv) && niv != "todas") df <- df %>% filter(Nivel == niv)
    df
  })

  output$kpi_destrabe_strip <- renderUI({
    df <- destrabe_df()
    n_roja_n <- sum(df$Nivel == "ROJA_NUEVO", na.rm = TRUE)
    n_roja_c <- sum(df$Nivel == "ROJA_COLA", na.rm = TRUE)
    n_ambar  <- sum(df$Nivel == "AMBAR", na.rm = TRUE)
    n_azul   <- sum(df$Nivel == "AZUL_SOBREPROY", na.rm = TRUE)
    v_avg    <- mean(df$Verde_Pl, na.rm = TRUE)
    sc_avg   <- mean(df$Score, na.rm = TRUE)

    div(
      class = "kpi-grid", style = "grid-template-columns:repeat(4,1fr);margin-top:12px;margin-bottom:0;",
      div(class = "kpi-card",
          div(class = "kpi-label", span("Alertas Rojas"), span("Score ≥ 55")),
          div(class = "kpi-value kpi-neg", n_roja_n + n_roja_c),
          div(class = "kpi-sub", paste0(n_roja_n, " Destrabe Nuevo · ", n_roja_c, " Cola"))),
      div(class = "kpi-card",
          div(class = "kpi-label", span("Alertas Ámbar"), span("Score 30–54")),
          div(class = "kpi-value kpi-warn", n_ambar),
          div(class = "kpi-sub", "Vigilancia preventiva de maduración")),
      div(class = "kpi-card",
          div(class = "kpi-label", span("Sobreproyección (Azul)"), span("Freno")),
          div(class = "kpi-value", style = "color:#2563EB;", n_azul),
          div(class = "kpi-sub", "Proyección alta con bajo stock verde")),
      div(class = "kpi-card",
          div(class = "kpi-label", span("Stock Verde & Score"), span("Promedio")),
          div(class = "kpi-value", if (is.finite(v_avg)) paste0(fmt_num(v_avg, 0), " /pl") else "—"),
          div(class = "kpi-sub", paste0("Score medio: ", fmt_num(sc_avg, 1), " / 100")))
    )
  })

  output$plot_destrabe_matriz <- renderPlotly({
    df <- destrabe_filtrado_df() %>% filter(is.finite(Ratio_Verde_Avanz), is.finite(Var_Proy_vs_RealS1_Pct))
    if (nrow(df) == 0) return(plotly_empty() %>% layout(title = "Sin datos suficientes para matriz de destrabe"))

    cols_map <- c(
      "Roja — Destrabe Nuevo"  = "#DC2626",
      "Roja — Cola"            = "#EA580C",
      "Ámbar"                  = "#F59E0B",
      "Azul — Sobreproyección" = "#2563EB",
      "Normal"                 = "#94A3B8"
    )

    x_max <- max(c(6.5, max(df$Ratio_Verde_Avanz, na.rm = TRUE) * 1.15))
    y_min <- min(c(-65, min(df$Var_Proy_vs_RealS1_Pct, na.rm = TRUE) * 1.15))
    y_max <- max(c(65, max(df$Var_Proy_vs_RealS1_Pct, na.rm = TRUE) * 1.15))

    df <- df %>%
      mutate(
        Lbl_Pt = ifelse(Nivel %in% c("ROJA_NUEVO", "ROJA_COLA", "AZUL_SOBREPROY") | nrow(df) <= 18,
                        paste0("M", Modulo, "-T", Turno), "")
      )

    plot_ly(
      df, x = ~Ratio_Verde_Avanz, y = ~Var_Proy_vs_RealS1_Pct,
      color = ~Nivel_Label, colors = cols_map,
      type = "scatter", mode = "markers+text",
      marker = list(size = 11, opacity = 0.88, line = list(color = "#FFFFFF", width = 1.1)),
      text = ~Lbl_Pt, textposition = "top center", textfont = list(size = 9.5, color = "#1E293B"),
      cliponaxis = FALSE,
      hoverinfo = "text",
      hovertext = ~paste0("<b>M", Modulo, "-T", Turno, " (", Variedad, ")</b><br>Estado: ", Nivel_Label,
                          " (Score ", Score, ")<br>Ratio Verdes/Avanz.: ", fmt_num(Ratio_Verde_Avanz, 2),
                          "x (Verdes: ", fmt_num(Verde_Pl, 0), "/pl)<br>Δ% Proy S vs Real S-1: ",
                          ifelse(Var_Proy_vs_RealS1_Pct >= 0, "+", ""), fmt_num(Var_Proy_vs_RealS1_Pct, 1), "%")
    ) %>%
      layout(
        xaxis = list(title = "Ratio Verdes / Fruta Avanzada", range = c(0, x_max), zeroline = FALSE, gridcolor = "#F1F5F9"),
        yaxis = list(title = "Δ% Proyección (S) vs Real (S-1)", range = c(y_min, y_max), zeroline = TRUE, zerolinecolor = "#CBD5E1", gridcolor = "#F1F5F9"),
        shapes = list(
          # Cuadrante Crítico de Destrabe (Abajo-Derecha)
          list(type = "rect", x0 = 4.0, x1 = x_max, y0 = y_min, y1 = -15,
               fillcolor = "rgba(220, 38, 38, 0.08)", line = list(color = "rgba(220, 38, 38, 0.35)", dash = "dot")),
          # Cuadrante de Sobreproyección (Arriba-Izquierda)
          list(type = "rect", x0 = 0, x1 = 2.5, y0 = 20, y1 = y_max,
               fillcolor = "rgba(37, 99, 235, 0.08)", line = list(color = "rgba(37, 99, 235, 0.35)", dash = "dot")),
          # Líneas divisorias completas de los 4 sectores
          list(type = "line", x0 = 4.0, x1 = 4.0, y0 = y_min, y1 = y_max,
               line = list(color = "#DC2626", dash = "dash", width = 1.1)),
          list(type = "line", x0 = 0, x1 = x_max, y0 = -15, y1 = -15,
               line = list(color = "#EA580C", dash = "dash", width = 1.1))
        ),
        annotations = list(
          list(x = x_max * 0.97, y = y_min * 0.90, text = "ZONA CRÍTICA DE DESTRABE",
               showarrow = FALSE, xanchor = "right", font = list(size = 9.5, color = "#DC2626")),
          list(x = 0.15, y = y_max * 0.92, text = "ZONA DE SOBREPROYECCIÓN",
               showarrow = FALSE, xanchor = "left", font = list(size = 9.5, color = "#2563EB")),
          list(x = x_max * 0.97, y = y_max * 0.92, text = "ALTO STOCK / CRECIMIENTO",
               showarrow = FALSE, xanchor = "right", font = list(size = 9, color = "#64748B")),
          list(x = 0.15, y = y_min * 0.90, text = "CAÍDA ESPERADA",
               showarrow = FALSE, xanchor = "left", font = list(size = 9, color = "#64748B"))
        ),
        legend = list(orientation = "h", y = 1.14, x = 0, font = list(size = 10)),
        margin = list(l = 58, r = 18, t = 34, b = 46),
        paper_bgcolor = "transparent", plot_bgcolor = "transparent"
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })

  output$plot_destrabe_hermanos <- renderPlotly({
    df <- destrabe_df() %>%
      distinct(Modulo, Error_Hermanos_S1_Pct) %>%
      filter(is.finite(Error_Hermanos_S1_Pct)) %>%
      arrange(Error_Hermanos_S1_Pct)
    if (nrow(df) == 0) return(plotly_empty() %>% layout(title = "Sin datos de error S-1"))

    df$col_bar <- ifelse(df$Error_Hermanos_S1_Pct >= 20, "#DC2626",
                         ifelse(df$Error_Hermanos_S1_Pct <= -20, "#2563EB", "#10B981"))

    min_x <- min(df$Error_Hermanos_S1_Pct, -25, na.rm = TRUE) - 22
    max_x <- max(df$Error_Hermanos_S1_Pct, 25, na.rm = TRUE) + 28

    plot_ly(df, x = ~Error_Hermanos_S1_Pct, y = ~factor(Modulo, levels = Modulo),
            type = "bar", orientation = "h",
            marker = list(color = ~col_bar),
            text = ~paste0(ifelse(Error_Hermanos_S1_Pct >= 0, "+", ""), fmt_num(Error_Hermanos_S1_Pct, 1), "%"),
            textposition = "outside", cliponaxis = FALSE,
            hovertemplate = "<b>Módulo %{y}</b><br>Error Real vs Proy S-1: %{x:+.1f}%<extra></extra>") %>%
      layout(
        xaxis = list(title = "Error % (Real S-1 vs Proy S-1)", range = c(min_x, max_x), gridcolor = "#F1F5F9"),
        yaxis = list(title = "Módulo"),
        shapes = list(
          list(type = "line", x0 = 20, x1 = 20, y0 = -0.5, y1 = nrow(df) - 0.5, line = list(color = "#DC2626", width = 1.3, dash = "dot")),
          list(type = "line", x0 = -20, x1 = -20, y0 = -0.5, y1 = nrow(df) - 0.5, line = list(color = "#2563EB", width = 1.3, dash = "dot"))
        ),
        margin = list(l = 58, r = 35, t = 15, b = 40),
        paper_bgcolor = "transparent", plot_bgcolor = "transparent"
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })

  # Diagnóstico Profundo por Turno (requiere exactamente 1 Módulo y 1 Turno seleccionados)
  turno_unico_sel <- reactive({
    mods <- input$f_modulo
    turs <- input$f_turno
    if (length(mods) == 1 && length(turs) == 1) {
      list(ok = TRUE, mod = mods[1], tur = turs[1])
    } else {
      list(ok = FALSE, n_mod = length(mods), n_tur = length(turs))
    }
  })

  output$titulo_destrabe_g3 <- renderText({
    st <- turno_unico_sel()
    if (isTRUE(st$ok)) paste0("3. Conteo de Fruta vs Cosecha — M", st$mod, "-T", st$tur) else "3. Conteo de Fruta vs Cosecha (Por Turno)"
  })

  output$titulo_destrabe_g4 <- renderText({
    st <- turno_unico_sel()
    if (isTRUE(st$ok)) paste0("4. Maduración & Re-Forecast — M", st$mod, "-T", st$tur) else "4. Maduración & Re-Forecast (Por Turno)"
  })

  estado_bloqueo_limpio <- function(texto) {
    div(
      style = "height: 330px; display: flex; flex-direction: column; align-items: center; justify-content: center; background: #F8FAFC; border: 1px solid #E2E8F0; border-radius: 10px; padding: 24px; text-align: center;",
      div(style = "font-size: 13px; font-weight: 600; color: #334155;", "Vista disponible para 1 turno a la vez"),
      div(style = "font-size: 12px; color: #64748B; margin-top: 4px; max-width: 340px;", texto)
    )
  }

  output$ui_destrabe_g3 <- renderUI({
    st <- turno_unico_sel()
    if (!isTRUE(st$ok)) {
      return(estado_bloqueo_limpio("Selecciona exactamente 1 Módulo y 1 Turno en los filtros superiores para visualizar la evolución semanal de fruta y cosecha."))
    }
    plotlyOutput("plot_destrabe_turno_evol", height = "340px")
  })

  output$ui_destrabe_g4 <- renderUI({
    st <- turno_unico_sel()
    if (!isTRUE(st$ok)) {
      return(estado_bloqueo_limpio("Selecciona exactamente 1 Módulo y 1 Turno en los filtros superiores para visualizar la curva de maduración y re-forecast."))
    }
    tagList(
      plotlyOutput("plot_destrabe_turno_maduracion", height = "185px"),
      plotlyOutput("plot_destrabe_turno_reforecast", height = "155px")
    )
  })

  output$ui_resumen_comportamiento_turnos <- renderUI({
    tiene_mod <- length(input$f_modulo) == 1
    tiene_tur <- length(input$f_turno) >= 1
    if (!tiene_mod && !tiene_tur) {
      return(
        div(
          class = "surface-card",
          style = "padding: 14px 18px;",
          div(style = "font-size: 13px; font-weight: 600; color: #0F172A;", "Resumen de Comportamiento por Turno"),
          div(style = "font-size: 12px; color: #64748B; margin-top: 3px;",
              "Selecciona 1 Módulo o uno o más Turnos en los filtros superiores para ver el análisis del comportamiento de cada turno.")
        )
      )
    }

    df <- destrabe_filtrado_df()
    if (nrow(df) == 0) {
      return(
        div(
          class = "surface-card",
          style = "padding: 14px 18px;",
          div(style = "font-size: 13px; font-weight: 600; color: #0F172A;", "Resumen de Comportamiento por Turno"),
          div(style = "font-size: 12px; color: #64748B; margin-top: 3px;", "Sin registros de proyección/destrabe para la selección actual.")
        )
      )
    }

    s <- sem_sel()
    filas_ui <- lapply(seq_len(min(nrow(df), 30)), function(i) {
      r <- df[i, ]
      badge_col <- switch(r$Nivel,
        "ROJA_NUEVO"     = "background:#FEF2F2;color:#B91C1C;border:1px solid #FECACA;",
        "ROJA_COLA"      = "background:#FFF7ED;color:#C2410C;border:1px solid #FED7AA;",
        "AMBAR"          = "background:#FFFBEB;color:#B45309;border:1px solid #FDE68A;",
        "AZUL_SOBREPROY" = "background:#EFF6FF;color:#1D4ED8;border:1px solid #BFDBFE;",
        "background:#F1F5F9;color:#475569;border:1px solid #E2E8F0;"
      )

      partes <- character()
      if (!is.na(r$Error_Turno_S1_Pct)) {
        partes <- c(partes, paste0("en S", s - 1, " cerró ", ifelse(r$Error_Turno_S1_Pct >= 0, "+", ""),
                                   fmt_num(r$Error_Turno_S1_Pct, 1), "% vs proyección (", fmt_num(r$Real_S1_Kg, 0), " kg reales)"))
      } else if (r$Real_S1_Kg > 0) {
        partes <- c(partes, paste0("en S", s - 1, " registró ", fmt_num(r$Real_S1_Kg, 0), " kg reales"))
      }
      if (!is.na(r$Var_Proy_vs_RealS1_Pct)) {
        partes <- c(partes, paste0("para S", s, " la proyección proyecta ", fmt_num(r$Proy_S_Kg, 0), " kg (",
                                   ifelse(r$Var_Proy_vs_RealS1_Pct >= 0, "+", ""), fmt_num(r$Var_Proy_vs_RealS1_Pct, 1), "% vs Real S", s - 1, ")"))
      } else {
        partes <- c(partes, paste0("para S", s, " proyecta ", fmt_num(r$Proy_S_Kg, 0), " kg"))
      }
      if (!is.na(r$Verde_Pl)) {
        partes <- c(partes, paste0("stock verde en ", fmt_num(r$Verde_Pl, 0), " frutos/pl (ratio ", fmt_num(r$Ratio_Verde_Avanz, 1), "x)"))
      }
      if (!is.na(r$Salto_Avanz_Pct)) {
        partes <- c(partes, paste0("fruta avanzada ", ifelse(r$Salto_Avanz_Pct >= 0, "+", ""), fmt_num(r$Salto_Avanz_Pct, 1), "% vs conteo previo"))
      }
      if (!is.na(r$Error_Hermanos_S1_Pct)) {
        partes <- c(partes, paste0("sesgo del módulo M", r$Modulo, " en S", s - 1, ": ",
                                   ifelse(r$Error_Hermanos_S1_Pct >= 0, "+", ""), fmt_num(r$Error_Hermanos_S1_Pct, 1), "%"))
      }

      div(
        style = "padding: 10px 12px; border-bottom: 1px solid #F1F5F9; display: flex; flex-direction: column; gap: 4px;",
        div(
          style = "display: flex; align-items: center; justify-content: space-between; gap: 8px; flex-wrap: wrap;",
          div(
            style = "font-size: 12.5px; font-weight: 700; color: #0F172A;",
            paste0("M", r$Modulo, "-T", r$Turno, " · ", r$Variedad),
            span(style = "font-weight: 500; color: #64748B; margin-left: 6px;", r$Breeder)
          ),
          span(
            class = "tabular",
            style = paste0("font-size: 11px; font-weight: 600; padding: 2px 8px; border-radius: 999px;", badge_col),
            paste0(r$Nivel_Label, " · Score ", r$Score)
          )
        ),
        div(
          class = "tabular",
          style = "font-size: 12px; color: #475569; line-height: 1.45;",
          paste0(toupper(substr(partes[1], 1, 1)), substr(partes[1], 2, nchar(partes[1])),
                 if (length(partes) > 1) paste0("; ", paste(partes[-1], collapse = "; ")) else "", ".")
        )
      )
    })

    div(
      class = "surface-card",
      div(
        class = "card-head",
        style = "margin-bottom: 8px;",
        div(
          tags$h2(class = "card-title", paste0("Resumen de Comportamiento por Turno (", nrow(df), " turno(s))")),
          tags$p(class = "card-subtitle", "Síntesis operativa de cierre S-1, proyección S, carga verde y sesgo de módulo")
        )
      ),
      div(style = "max-height: 360px; overflow-y: auto;", filas_ui)
    )
  })

  output$plot_destrabe_turno_evol <- renderPlotly({
    st <- turno_unico_sel()
    req(isTRUE(st$ok))

    cnt_t <- ACP_DB$conteo %>%
      filter(Campana == 2026, Modulo == st$mod, Turno == st$tur, Semana >= 20) %>%
      mutate(Avanzada = coalesce(Fase1_Pl, 0) + coalesce(Fase2_Pl, 0) + coalesce(Crema_Pl, 0) + coalesce(Madura_Pl, 0)) %>%
      group_by(Semana) %>%
      summarise(Verde = mean(Verde_Pl, na.rm = TRUE), Avanzada = mean(Avanzada, na.rm = TRUE), .groups = "drop")

    cos_t <- ACP_DB$cosecha %>%
      filter(Campana == 2026, Modulo == st$mod, Turno == st$tur, Semana >= 20) %>%
      group_by(Semana) %>%
      summarise(Kg = sum(Kg_Total, na.rm = TRUE), .groups = "drop")

    df_t <- full_join(cnt_t, cos_t, by = "Semana") %>%
      mutate(ord = orden_semana_campana(Semana), Sem_Lbl = paste0("S", Semana)) %>%
      arrange(ord) %>%
      tail(12)

    if (nrow(df_t) == 0) return(plotly_empty() %>% layout(title = "Sin datos históricos para este turno"))

    plot_ly(df_t, x = ~factor(Sem_Lbl, levels = Sem_Lbl)) %>%
      add_bars(y = ~Kg, name = "Cosecha Real (kg)", marker = list(color = "rgba(15, 23, 42, 0.16)")) %>%
      add_trace(y = ~Verde, name = "Fruto Verde /pl", yaxis = "y2", type = "scatter", mode = "lines+markers",
                line = list(color = "#10B981", width = 2.4)) %>%
      add_trace(y = ~Avanzada, name = "Fruta Avanzada (F1+F2+Cr+Mad) /pl", yaxis = "y2", type = "scatter", mode = "lines+markers",
                line = list(color = "#DC2626", width = 2.4)) %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Kg Cosechados", gridcolor = "#F1F5F9"),
        yaxis2 = list(title = "Frutos / Planta", overlaying = "y", side = "right", showgrid = FALSE),
        legend = list(orientation = "h", y = 1.15, x = 0, font = list(size = 10.5)),
        hovermode = "x unified",
        margin = list(l = 55, r = 50, t = 25, b = 32),
        paper_bgcolor = "transparent", plot_bgcolor = "transparent"
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })

  output$plot_destrabe_turno_maduracion <- renderPlotly({
    st <- turno_unico_sel()
    req(isTRUE(st$ok))
    m_sel <- sub("\\..*$", "", st$mod)
    fase_sel <- if (!is.null(input$filtro_fase_maduracion_destrabe)) input$filtro_fase_maduracion_destrabe else "VERDE_F1"
    zona_cl  <- if (suppressWarnings(as.numeric(m_sel)) %in% c(1, 2, 3, 4, 5, 13, 14)) "Filtrado 7" else "Filtrado 9"

    df_t_zona <- ACP_DB$clima %>%
      filter(Zona == zona_cl, Variable == "Temperatura promedio") %>%
      select(Semana, T_Prom = Valor)

    df_m_raw <- ACP_DB$curvas_maduracion %>%
      filter(Campaign == 2026, Modulo_Raw == m_sel | Modulo_Raw == st$mod) %>%
      mutate(st_norm = toupper(trimws(as.character(state)))) %>%
      filter(st_norm %in% c("VERDE", "INICIO FASE 1")) %>%
      group_by(trial_start_week, st_norm) %>%
      summarise(dias = round(mean(sojourn_days, na.rm = TRUE), 1), .groups = "drop") %>%
      tidyr::pivot_wider(names_from = st_norm, values_from = dias) %>%
      arrange(trial_start_week) %>%
      mutate(
        VERDE    = if ("VERDE" %in% names(.)) VERDE else NA_real_,
        FASE1    = if ("INICIO FASE 1" %in% names(.)) `INICIO FASE 1` else NA_real_,
        VERDE_F1 = ifelse(!is.na(VERDE) & !is.na(FASE1), round(VERDE + FASE1, 1), NA_real_)
      ) %>%
      rowwise() %>%
      mutate(
        T_Ventana = if (nrow(df_t_zona) > 0) {
          vals_t <- df_t_zona$T_Prom[df_t_zona$Semana %in% (trial_start_week + 1):(trial_start_week + 3)]
          if (length(vals_t) > 0) round(mean(vals_t, na.rm = TRUE), 1) else NA_real_
        } else NA_real_
      ) %>%
      ungroup()

    if (nrow(df_m_raw) < 2) {
      return(plotly_empty() %>% layout(title = paste0("Sin curvas de maduración 2026 suficientes para Módulo ", st$mod)))
    }

    df_plot_c <- if (fase_sel == "TODAS") df_m_raw else df_m_raw %>% filter(!is.na(.data[[fase_sel]]))
    if (nrow(df_plot_c) < 2) return(plotly_empty() %>% layout(title = "Sin datos suficientes para la fase seleccionada"))

    t_vals_ok <- df_plot_c$T_Ventana[!is.na(df_plot_c$T_Ventana)]
    t_range   <- if (length(t_vals_ok) >= 2) c(floor(min(t_vals_ok) - 1), ceiling(max(t_vals_ok) + 1)) else c(20, 28)
    x_lvls    <- paste0("S", df_plot_c$trial_start_week)

    if (fase_sel == "TODAS") {
      dias_max <- max(c(15, max(c(df_plot_c$VERDE, df_plot_c$FASE1, df_plot_c$VERDE_F1), na.rm = TRUE) * 1.25))
      p <- plot_ly(df_plot_c, x = ~factor(paste0("S", trial_start_week), levels = x_lvls)) %>%
        add_trace(y = ~VERDE, name = "Verde", type = "scatter", mode = "lines+markers",
                  line = list(color = "#16A34A", width = 2), marker = list(color = "#16A34A", size = 5),
                  hovertemplate = "<b>%{x}</b><br>Verde: %{y:.1f} d<extra></extra>") %>%
        add_trace(y = ~FASE1, name = "Fase 1", type = "scatter", mode = "lines+markers",
                  line = list(color = "#2563EB", width = 2), marker = list(color = "#2563EB", size = 5),
                  hovertemplate = "<b>%{x}</b><br>Fase 1: %{y:.1f} d<extra></extra>") %>%
        add_trace(y = ~VERDE_F1, name = "Verde + F1", type = "scatter", mode = "lines+markers+text",
                  text = ~ifelse(!is.na(VERDE_F1), sprintf("%.1fd", VERDE_F1), ""), textposition = "top center",
                  textfont = list(size = 8.5, color = "#581C87"), cliponaxis = FALSE,
                  line = list(color = "#7E22CE", width = 2.2), marker = list(color = "#7E22CE", size = 6),
                  hovertemplate = "<b>%{x}</b><br>Verde + F1: %{y:.1f} d<extra></extra>")
      if (length(t_vals_ok) >= 2) {
        p <- p %>%
          add_trace(y = ~T_Ventana, name = paste0("T° Prom (", zona_cl, ")"), type = "scatter", mode = "lines+markers",
                    yaxis = "y2", line = list(color = "#EA580C", dash = "dot", width = 2.2),
                    marker = list(color = "#EA580C", size = 6, symbol = "diamond"),
                    hovertemplate = paste0("<b>%{x}</b><br>T° Ventana (", zona_cl, "): %{y:.1f} °C<extra></extra>"))
      }
      p %>%
        layout(
          xaxis = list(title = ""),
          yaxis = list(title = paste0("Días (M", st$mod, ")"), range = c(0, dias_max), gridcolor = "#F1F5F9"),
          yaxis2 = list(title = paste0("T° (", zona_cl, ")"), overlaying = "y", side = "right",
                        range = t_range, showgrid = FALSE,
                        titlefont = list(color = "#EA580C", size = 10.5),
                        tickfont = list(color = "#EA580C", size = 9.5)),
          legend = list(orientation = "h", y = 1.24, x = 0, font = list(size = 9.5)),
          margin = list(t = 32, r = 56, b = 26, l = 55),
          paper_bgcolor = "transparent", plot_bgcolor = "transparent"
        ) %>%
        plotly::config(displayModeBar = FALSE)
    } else {
      lbl_y <- switch(fase_sel,
                      "VERDE"    = paste0("Días VERDE (M", st$mod, ")"),
                      "FASE1"    = paste0("Días FASE 1 (M", st$mod, ")"),
                      "VERDE_F1" = paste0("Días VERDE+F1 (M", st$mod, ")"))
      col_ln <- switch(fase_sel, "VERDE" = "#16A34A", "FASE1" = "#2563EB", "VERDE_F1" = "#7E22CE")
      umbral_ref <- switch(fase_sel, "VERDE" = 10, "FASE1" = 12, "VERDE_F1" = 22)

      df_plot_c$val_plot <- df_plot_c[[fase_sel]]
      dias_max <- max(c(umbral_ref + 4, max(df_plot_c$val_plot, na.rm = TRUE) * 1.32))

      p <- plot_ly(df_plot_c, x = ~factor(paste0("S", trial_start_week), levels = x_lvls)) %>%
        add_trace(y = ~val_plot, name = lbl_y, type = "scatter", mode = "lines+markers+text",
                  text = ~sprintf("%.1fd", val_plot), textposition = "top center",
                  textfont = list(size = 9, color = col_ln), cliponaxis = FALSE,
                  line = list(color = col_ln, width = 2.5), marker = list(color = col_ln, size = 6),
                  hovertemplate = "<b>%{x}</b><br>Duración: %{y:.1f} d<extra></extra>")
      if (length(t_vals_ok) >= 2) {
        p <- p %>%
          add_trace(y = ~T_Ventana, name = paste0("T° Prom (", zona_cl, ")"), type = "scatter", mode = "lines+markers",
                    yaxis = "y2", line = list(color = "#EA580C", dash = "dot", width = 2.2),
                    marker = list(color = "#EA580C", size = 6, symbol = "diamond"),
                    hovertemplate = paste0("<b>%{x}</b><br>T° Ventana (", zona_cl, "): %{y:.1f} °C<extra></extra>"))
      }
      p %>%
        layout(
          xaxis = list(title = ""),
          yaxis = list(title = lbl_y, range = c(0, dias_max), gridcolor = "#F1F5F9"),
          yaxis2 = list(title = paste0("T° (", zona_cl, ")"), overlaying = "y", side = "right",
                        range = t_range, showgrid = FALSE,
                        titlefont = list(color = "#EA580C", size = 10.5),
                        tickfont = list(color = "#EA580C", size = 9.5)),
          shapes = list(list(type = "line", x0 = 0, x1 = nrow(df_plot_c) - 1, y0 = umbral_ref, y1 = umbral_ref,
                             line = list(color = "#DC2626", dash = "dash", width = 1))),
          legend = list(orientation = "h", y = 1.24, x = 0, font = list(size = 9.5)),
          margin = list(t = 32, r = 56, b = 26, l = 58),
          paper_bgcolor = "transparent", plot_bgcolor = "transparent"
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
  })

  output$plot_destrabe_turno_reforecast <- renderPlotly({
    st <- turno_unico_sel()
    req(isTRUE(st$ok))
    s <- sem_sel()

    real_s1 <- sum(ACP_DB$cosecha$Kg_Total[ACP_DB$cosecha$Campana == 2026 & ACP_DB$cosecha$Semana == (s - 1) &
                                             ACP_DB$cosecha$Modulo == st$mod & ACP_DB$cosecha$Turno == st$tur], na.rm = TRUE)
    proy_s  <- sum(ACP_DB$proyecciones$Kg_Proy[ACP_DB$proyecciones$Campana == 2026 & ACP_DB$proyecciones$Semana == s &
                                                 ACP_DB$proyecciones$Modulo == st$mod & ACP_DB$proyecciones$Turno == st$tur], na.rm = TRUE)
    real_s  <- sum(ACP_DB$cosecha$Kg_Total[ACP_DB$cosecha$Campana == 2026 & ACP_DB$cosecha$Semana == s &
                                             ACP_DB$cosecha$Modulo == st$mod & ACP_DB$cosecha$Turno == st$tur], na.rm = TRUE)

    aj_t <- ACP_DB$ajustes_ediciones %>%
      filter(Campana == 2026, Semana == s, Modulo == st$mod, Turno == st$tur)
    aj_kg <- if (nrow(aj_t) > 0) {
      ult_id <- aj_t %>% group_by(Escenario_ID) %>% summarise(f = max(Fecha_Ajuste_Esc, na.rm = TRUE), .groups = "drop") %>%
        arrange(desc(f)) %>% slice(1) %>% pull(Escenario_ID)
      real_s + sum(aj_t$Kg_Editado[aj_t$Escenario_ID == ult_id], na.rm = TRUE)
    } else NA_real_

    df_rf <- tibble(
      Cat = c(paste0("Real S", s - 1), paste0("Proy. S", s), paste0("Ajuste S", s), paste0("Real S", s)),
      Kg  = c(real_s1, proy_s, coalesce(aj_kg, 0), real_s),
      Col = c("#64748B", "#3B82F6", "#10B981", "#0F172A")
    ) %>% mutate(Cat = factor(Cat, levels = rev(Cat)))

    plot_ly(df_rf, x = ~Kg, y = ~Cat, type = "bar", orientation = "h",
            marker = list(color = ~Col),
            text = ~paste0(fmt_num(Kg, 0), " kg"), textposition = "outside", cliponaxis = FALSE,
            hovertemplate = "<b>%{y}</b><br>%{x:,.0f} kg<extra></extra>") %>%
      layout(
        xaxis = list(title = "Kg", range = c(0, max(df_rf$Kg, 100, na.rm = TRUE) * 1.32), gridcolor = "#F1F5F9"),
        yaxis = list(title = ""),
        margin = list(l = 85, r = 35, t = 6, b = 28),
        paper_bgcolor = "transparent", plot_bgcolor = "transparent"
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })

  # ----------------------------------------------------------------------------
  # SECCIÓN 2: EVALUACIONES — CONTEO DE FRUTA (JORNALES, PLANTAS, CUMPLIMIENTO Y MAPA KMZ)
  # ----------------------------------------------------------------------------
  eval_conteo_f <- reactive({
    df <- filtrar_df(ACP_DB$eval_conteo, has_valvula = TRUE)
    tp <- input$eval_tipo_conteo
    if (!is.null(tp) && tp != "todos" && "Tipo_Eval" %in% names(df)) {
      df <- df %>% filter(Tipo_Eval == tp)
    }
    df
  })
  prog_conteo_f <- reactive({
    df <- filtrar_df(ACP_DB$prog_conteo, has_valvula = TRUE)
    tp <- input$eval_tipo_conteo
    if (!is.null(tp) && tp != "todos" && "Labor" %in% names(df)) {
      df <- df %>% filter(Labor == tp)
    }
    df
  })

  eval_conteo_sem <- reactive({
    s <- sem_sel()
    df_e <- eval_conteo_f()
    df_p <- prog_conteo_f()
    ult_sem_e <- if (nrow(df_e) > 0) max(df_e$Semana, na.rm = TRUE) else NA_integer_
    list(
      sem       = s,
      ult_sem_e = ult_sem_e,
      eval      = if (nrow(df_e) > 0) df_e %>% filter(Semana == s) else tibble(),
      prog      = if (nrow(df_p) > 0) df_p %>% filter(Semana == s) else tibble()
    )
  })

  eval_diario_df <- reactive({
    d <- eval_conteo_sem()$eval
    if (nrow(d) == 0) return(tibble())
    orden_d <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado")
    res <- d %>%
      filter(Dia %in% orden_d) %>%
      group_by(Dia) %>%
      summarise(
        Jornales = n_distinct(paste(DNI, Fecha)),
        Plantas  = sum(Plantas_Eval, na.rm = TRUE),
        Valvulas = n_distinct(codigo_norm, na.rm = TRUE),
        Puntos   = n(),
        .groups  = "drop"
      ) %>%
      mutate(ord = match(Dia, orden_d)) %>%
      arrange(ord) %>%
      mutate(
        Plantas_Acum = cumsum(Plantas),
        Frec_Acum_Pct = if (sum(Plantas) > 0) (Plantas_Acum / sum(Plantas)) * 100 else 0
      )
    res
  })

  output$kpi_eval_conteo_strip <- renderUI({
    st <- eval_conteo_sem()
    df_e <- st$eval
    df_p <- st$prog
    diario <- eval_diario_df()

    tot_jornales <- if (nrow(df_e) > 0) n_distinct(paste(df_e$DNI, df_e$Fecha)) else 0L
    n_dias_act   <- if (nrow(diario) > 0) nrow(diario) else 0L
    jorn_dia     <- if (n_dias_act > 0) tot_jornales / n_dias_act else 0
    tot_plantas  <- if (nrow(df_e) > 0) sum(df_e$Plantas_Eval, na.rm = TRUE) else 0
    valv_eval    <- if (nrow(df_e) > 0) n_distinct(df_e$codigo_norm, na.rm = TRUE) else 0L
    valv_prog    <- if (nrow(df_p) > 0) n_distinct(df_p$codigo_norm, na.rm = TRUE) else 0L
    pl_valv      <- if (valv_eval > 0) tot_plantas / valv_eval else 0
    pl_jornal    <- if (tot_jornales > 0) tot_plantas / tot_jornales else 0
    cumpl_pct    <- if (valv_prog > 0) pmin(100, (sum(unique(df_e$codigo_norm) %in% unique(df_p$codigo_norm)) / valv_prog) * 100) else NA_real_

    div(
      class = "kpi-grid-6",
      div(class = "kpi-card",
          div(class = "kpi-label", span("Jornales Evaluación"), span(paste0("S", st$sem))),
          div(class = "kpi-value", fmt_num(tot_jornales, 0)),
          div(class = "kpi-sub",
              if (n_dias_act > 0) paste0(n_dias_act, " días activos")
              else if (!is.na(st$ult_sem_e)) paste0("Sin evaluación · Última: S", st$ult_sem_e)
              else "Sin evaluación cargada")),
      div(class = "kpi-card",
          div(class = "kpi-label", span("Jornales / Día"), span("Promedio")),
          div(class = "kpi-value", fmt_num(jorn_dia, 1)),
          div(class = "kpi-sub", "Evaluadores diarios")),
      div(class = "kpi-card",
          div(class = "kpi-label", span("Plantas Evaluadas"), span("Muestra")),
          div(class = "kpi-value", fmt_num(tot_plantas, 0)),
          div(class = "kpi-sub", paste0(valv_eval, " válvulas eval."))),
      div(class = "kpi-card",
          div(class = "kpi-label", span("Plantas / Válvula"), span("Cobertura")),
          div(class = "kpi-value", fmt_num(pl_valv, 1)),
          div(class = "kpi-sub", paste0(nrow(df_e), " puntos totales"))),
      div(class = "kpi-card",
          div(class = "kpi-label", span("Plantas / Jornal"), span("Rendimiento")),
          div(class = "kpi-value", fmt_num(pl_jornal, 1)),
          div(class = "kpi-sub", "Productividad campo")),
      div(class = "kpi-card",
          div(class = "kpi-label", span("Cumplimiento"), span(paste0("Prog: ", valv_prog))),
          div(class = paste("kpi-value", if (!is.na(cumpl_pct) && cumpl_pct >= 85) "kpi-pos" else "kpi-warn"),
              if (!is.na(cumpl_pct)) paste0(fmt_num(cumpl_pct, 1), "%") else "—"),
          div(class = "kpi-sub", paste0(sum(unique(df_e$codigo_norm) %in% unique(df_p$codigo_norm)), " / ", valv_prog, " válv. prog.")))
    )
  })

  output$plot_eval_jornales_dia <- renderPlotly({
    df <- eval_diario_df()
    if (nrow(df) == 0) {
      return(plotly_empty(type = "scatter", mode = "markers") %>%
               layout(title = list(text = "Sin registros de Conteo para esta selección", font = list(size = 12, color = "#64748B")),
                      paper_bgcolor = "transparent", plot_bgcolor = "transparent") %>%
               plotly::config(displayModeBar = FALSE))
    }

    cols_d <- unname(COLORES_DIA_ACP[df$Dia])
    plot_ly(df, x = ~factor(Dia, levels = Dia)) %>%
      add_bars(y = ~Jornales, name = "Jornales", marker = list(color = cols_d),
               text = ~Jornales, textposition = "outside", cliponaxis = FALSE,
               hovertemplate = "<b>%{x}</b><br>Jornales: %{y}<extra></extra>") %>%
      add_trace(y = ~Frec_Acum_Pct, name = "Frec. Acumulada (%)", yaxis = "y2",
                type = "scatter", mode = "lines+markers",
                line = list(color = "#0F172A", width = 2.2), marker = list(size = 5, color = "#0F172A"),
                hovertemplate = "<b>%{x}</b><br>Frec. Acumulada: %{y:.1f}%<extra></extra>") %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Jornales", gridcolor = "#F1F5F9", range = c(0, max(df$Jornales, 5) * 1.25)),
        yaxis2 = list(title = "Acum. %", overlaying = "y", side = "right", range = c(0, 108), showgrid = FALSE),
        legend = list(orientation = "h", y = 1.18, x = 0, font = list(size = 10)),
        margin = list(l = 42, r = 42, t = 22, b = 30),
        paper_bgcolor = "transparent", plot_bgcolor = "transparent"
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })

  output$tbl_eval_conteo_diario <- renderDT({
    df <- eval_diario_df()
    if (nrow(df) == 0) {
      return(datatable(tibble(Mensaje = "Sin datos diarios de Conteo"), options = list(dom = "t"), rownames = FALSE))
    }
    df_s <- df %>% transmute(
      `Día` = Dia,
      Jornales = Jornales,
      Plantas = round(Plantas, 0),
      `Válv.` = Valvulas,
      `Pl/Jorn` = round(ifelse(Jornales > 0, Plantas / Jornales, 0), 1),
      `Frec. Acum (%)` = round(Frec_Acum_Pct, 1)
    )
    datatable(df_s, rownames = FALSE, options = list(dom = "t", pageLength = 7, scrollX = TRUE))
  })

  # Mapa Satelital KMZ de Conteo (Estado de Cumplimiento + todas las métricas del proyecto Conteo)
  observe({
    req(identical(input$nav_seccion, "evaluaciones"))
    st <- eval_conteo_sem()
    df_e <- st$eval
    df_p <- st$prog
    met  <- if (!is.null(input$eval_mapa_metrica)) input$eval_mapa_metrica else "cumplimiento"

    meta_all <- ACP_DB$kmz$meta
    ids_activos <- kmz_filtrado()$codigo_norm

    mean_safe <- function(x) {
      x <- x[is.finite(x)]
      if (length(x) == 0) NA_real_ else mean(x)
    }
    eval_v <- if (nrow(df_e) > 0) {
      df_e %>%
        filter(!is.na(codigo_norm)) %>%
        group_by(codigo_norm) %>%
        summarise(
          n_puntos       = n(),
          Plantas        = sum(Plantas_Eval, na.rm = TRUE),
          Jornales       = n_distinct(paste(DNI, Fecha)),
          Dia_Eval       = first(Dia),
          Fecha_Sub_Max  = if (any(!is.na(Fecha_Subida_dt))) max(Fecha_Subida_dt, na.rm = TRUE) else as.POSIXct(NA, tz = "America/Lima"),
          Botones_n      = mean_safe(Botones_n[Tipo_Eval == "Conteo de Flores"]),
          Flores_n       = mean_safe(Flores_n[Tipo_Eval == "Conteo de Flores"]),
          Total_Floral_n = mean_safe(Total_Floral_n[Tipo_Eval == "Conteo de Flores"]),
          Pequenas_n     = mean_safe(Pequenas_n[Tipo_Eval == "Conteo de Fases"]),
          Verdes_n       = mean_safe(Verdes_n[Tipo_Eval == "Conteo de Fases"]),
          Fase1_n        = mean_safe(Fase1_n[Tipo_Eval == "Conteo de Fases"]),
          Fase2_n        = mean_safe(Fase2_n[Tipo_Eval == "Conteo de Fases"]),
          Cremas_n       = mean_safe(Cremas_n[Tipo_Eval == "Conteo de Fases"]),
          Maduras_n      = mean_safe(Maduras_n[Tipo_Eval == "Conteo de Fases"]),
          Cosech_n       = mean_safe(Cosech_n[Tipo_Eval == "Conteo de Fases"]),
          Yemas_n        = mean_safe(Yemas_n[Tipo_Eval == "Conteo de Fases"]),
          Org_Flores_Pl  = mean_safe(Org_Pl[Tipo_Eval == "Conteo de Flores"]),
          Org_Fases_Pl   = mean_safe(Org_Pl[Tipo_Eval == "Conteo de Fases"]),
          Total_Org_Pl   = ifelse(is.na(Org_Flores_Pl) & is.na(Org_Fases_Pl), NA_real_,
                                  coalesce(Org_Flores_Pl, 0) + coalesce(Org_Fases_Pl, 0)),
          .groups        = "drop"
        )
    } else {
      tibble(
        codigo_norm = character(), n_puntos = integer(), Plantas = numeric(),
        Jornales = integer(), Dia_Eval = character(),
        Fecha_Sub_Max = as.POSIXct(character(), tz = "America/Lima"),
        Botones_n = numeric(), Flores_n = numeric(), Total_Floral_n = numeric(),
        Pequenas_n = numeric(), Verdes_n = numeric(), Fase1_n = numeric(),
        Fase2_n = numeric(), Cremas_n = numeric(), Maduras_n = numeric(),
        Cosech_n = numeric(), Yemas_n = numeric(),
        Org_Flores_Pl = numeric(), Org_Fases_Pl = numeric(), Total_Org_Pl = numeric()
      )
    }

    prog_v <- if (nrow(df_p) > 0) {
      df_p %>%
        filter(!is.na(codigo_norm)) %>%
        group_by(codigo_norm) %>%
        summarise(
          Dia_Prog     = first(Dia_Prog),
          Fecha_Prog   = if (any(!is.na(Fecha_Prog))) first(na.omit(Fecha_Prog)) else as.Date(NA),
          Tiene_Equipo = any(Tiene_Equipo, na.rm = TRUE),
          Puntos_Prog  = sum(Puntos_Prog, na.rm = TRUE),
          .groups      = "drop"
        )
    } else {
      tibble(codigo_norm = character(), Dia_Prog = character(), Fecha_Prog = as.Date(character()),
             Tiene_Equipo = logical(), Puntos_Prog = numeric())
    }

    joined <- meta_all %>%
      left_join(eval_v, by = "codigo_norm") %>%
      left_join(prog_v, by = "codigo_norm") %>%
      mutate(
        dim = es_valvula & !(codigo_norm %in% ids_activos),
        ev_ok = !is.na(n_puntos) & n_puntos > 0,
        pr_ok = !is.na(Dia_Prog),
        hora_lim_str = ifelse(coalesce(Tiene_Equipo, FALSE), "17:30:00", "18:30:00"),
        deadline_prog = ifelse(!is.na(Fecha_Prog), paste(as.character(Fecha_Prog), hora_lim_str), NA_character_),
        deadline_dt   = suppressWarnings(as.POSIXct(deadline_prog, tz = "America/Lima")),
        fuera_hora    = !is.na(Fecha_Sub_Max) & !is.na(deadline_dt) & (Fecha_Sub_Max > deadline_dt),
        fuera_dia     = coalesce(Dia_Eval, "") != coalesce(Dia_Prog, ""),
        Estado_Eval = case_when(
          ev_ok & pr_ok & (fuera_dia | fuera_hora) ~ "Fuera de Fecha",
          ev_ok & pr_ok  ~ "A Tiempo",
          !ev_ok & pr_ok ~ "Faltante",
          ev_ok & !pr_ok ~ "No Programada",
          TRUE ~ "Sin Registro"
        ),
        Detalle_Hora = ifelse(
          ev_ok & pr_ok & fuera_hora,
          paste0("Subido: ", format(Fecha_Sub_Max, "%d/%m %H:%M"), " (límite ", substr(hora_lim_str, 1, 5), ")"),
          ""
        )
      )

    if (met == "cumplimiento") {
      cols_est <- c("A Tiempo" = "#10B981", "Fuera de Fecha" = "#F59E0B", "Faltante" = "#EF4444", "No Programada" = "#3B82F6")
      c_vec <- unname(cols_est[joined$Estado_Eval])
      fill_col <- ifelse(!joined$es_valvula | joined$dim | is.na(c_vec), "#CBD5E1", c_vec)
      fill_op  <- ifelse(!joined$es_valvula | joined$dim | is.na(c_vec), 0.16, 0.82)
      lbl_html <- paste0(
        "<div style='font-weight:700;'>", joined$codigo_norm, " · ", joined$Variedad, "</div>",
        "<div style='color:#94A3B8;font-size:11px;'>", joined$Breeder, " · M", joined$Modulo, "</div>",
        "<div style='margin-top:3px;'><b>Estado:</b> ", joined$Estado_Eval, "</div>",
        ifelse(nzchar(joined$Detalle_Hora), paste0("<div style='font-size:11px;color:#FCD34D;'>", joined$Detalle_Hora, "</div>"), ""),
        ifelse(joined$ev_ok, paste0("<div style='font-size:11px;color:#CBD5E1;'>Eval: ", joined$Dia_Eval,
                                    " · ", fmt_num(joined$Plantas, 0), " pl · ", joined$n_puntos, " pts</div>"), ""),
        ifelse(joined$pr_ok, paste0("<div style='font-size:11px;color:#94A3B8;'>Prog: ", joined$Dia_Prog, "</div>"), "")
      )
      leg_obj <- list(
        type  = "cats",
        title = paste0("Cumplimiento Conteo · S", st$sem),
        items = lapply(names(cols_est), function(nm) list(label = nm, color = cols_est[[nm]]))
      )
    } else if (met == "prog_dia") {
      # Colores oficiales del Excel de Programación en Google Drive (Fill_RGB)
      cols_prog_excel <- c(
        "Lunes"     = "#34A853",
        "Martes"    = "#FBBC04",
        "Miércoles" = "#EA4335",
        "Jueves"    = "#4285F4",
        "Viernes"   = "#F8FAFC",
        "Sábado"    = "#A855F7"
      )
      c_vec <- unname(cols_prog_excel[joined$Dia_Prog])
      fill_col <- ifelse(!joined$es_valvula | joined$dim | is.na(c_vec), "#CBD5E1", c_vec)
      fill_op  <- ifelse(!joined$es_valvula | joined$dim | is.na(c_vec), 0.16, 0.86)
      lbl_html <- paste0(
        "<div style='font-weight:700;'>", joined$codigo_norm, " · ", joined$Variedad, "</div>",
        "<div style='color:#94A3B8;font-size:11px;'>", joined$Breeder, " · M", joined$Modulo, "</div>",
        "<div style='margin-top:3px;'><b>Programado:</b> ", ifelse(joined$pr_ok, joined$Dia_Prog, "No programada"), "</div>",
        ifelse(joined$pr_ok & !is.na(joined$Fecha_Prog),
               paste0("<div style='font-size:11px;color:#CBD5E1;'>Fecha: ", format(joined$Fecha_Prog, "%d/%m/%Y"),
                      " · Puntos prog: ", fmt_num(joined$Puntos_Prog, 0), "</div>"), ""),
        ifelse(joined$ev_ok,
               paste0("<div style='font-size:11px;color:#86EFAC;'>Ejecutado: ", joined$Dia_Eval,
                      " · ", fmt_num(joined$Plantas, 0), " pl (", joined$Estado_Eval, ")</div>"),
               ifelse(joined$pr_ok, "<div style='font-size:11px;color:#FCA5A5;'>Pendiente de evaluación</div>", ""))
      )
      dias_pres <- intersect(names(cols_prog_excel), unique(joined$Dia_Prog[!joined$dim & joined$pr_ok]))
      if (length(dias_pres) == 0) dias_pres <- names(cols_prog_excel)[1:5]
      leg_obj <- list(
        type  = "cats",
        title = paste0("Programación por Día (Excel) · S", st$sem),
        items = lapply(dias_pres, function(nm) list(label = nm, color = cols_prog_excel[[nm]]))
      )
    } else {
      val_vec <- if (met %in% names(joined)) suppressWarnings(as.numeric(joined[[met]])) else rep(NA_real_, nrow(joined))
      v_ok <- val_vec[!joined$dim & is.finite(val_vec)]
      vmin <- if (length(v_ok) > 0) min(v_ok) else 0
      vmax <- if (length(v_ok) > 0) max(v_ok) else 10
      if (abs(vmax - vmin) < 1e-6) vmax <- vmin + 1
      pal_cols <- if (met == "Total_Org_Pl") c("#ECFDF5", "#6EE7B7", "#10B981", "#065F46") else c("#FFFBEB", "#FDE68A", "#F59E0B", "#B45309")
      pal_fn <- colorNumeric(palette = pal_cols, domain = c(vmin, vmax), na.color = "#CBD5E1")
      fill_col <- ifelse(!joined$es_valvula | joined$dim | !is.finite(val_vec), "#CBD5E1", pal_fn(val_vec))
      fill_op  <- ifelse(!joined$es_valvula | joined$dim | !is.finite(val_vec), 0.16, 0.84)
      met_titulo <- if (met == "Total_Org_Pl") "Total Órganos / Planta" else met
      lbl_html <- paste0(
        "<div style='font-weight:700;'>", joined$codigo_norm, " · ", joined$Variedad, "</div>",
        "<div style='margin-top:3px;'><b>", met_titulo, ":</b> ",
        ifelse(is.finite(val_vec), fmt_num(val_vec, 1), "Sin dato"),
        if (met == "Total_Org_Pl") " org/pl" else "", "</div>",
        if (met == "Total_Org_Pl") {
          ifelse(joined$ev_ok, paste0(
            "<div style='font-size:11px;color:#CBD5E1;'>Fruto: ",
            ifelse(is.finite(joined$Org_Fases_Pl), fmt_num(joined$Org_Fases_Pl, 1), "—"),
            " · Floral: ", ifelse(is.finite(joined$Org_Flores_Pl), fmt_num(joined$Org_Flores_Pl, 1), "—"), " org/pl</div>"
          ), "")
        } else {
          ""
        },
        ifelse(joined$ev_ok, paste0("<div style='font-size:11px;color:#94A3B8;'>Plantas: ", fmt_num(joined$Plantas, 0),
                                    " · Puntos: ", joined$n_puntos, "</div>"), "")
      )
      leg_obj <- list(
        type   = "scale",
        title  = paste0(met_titulo, " · S", st$sem),
        colors = pal_cols,
        min    = fmt_num(vmin, 1),
        max    = fmt_num(vmax, 1)
      )
    }

    styles_map <- setNames(
      lapply(seq_len(nrow(joined)), function(i) {
        list(fill = unname(fill_col[i]), op = unname(fill_op[i]), html = unname(lbl_html[i]))
      }),
      as.character(joined$idx)
    )

    hay_filtro_m2 <- any(joined$es_valvula & joined$dim, na.rm = TRUE)
    focus_m2 <- if (hay_filtro_m2) as.list(as.character(joined$idx[joined$es_valvula & !joined$dim])) else list()

    session$sendCustomMessage("eval_maplibre_update", list(
      styles     = styles_map,
      legend     = leg_obj,
      focus_idxs = focus_m2
    ))
  })

  output$dl_excel_gerencial <- downloadHandler(
    filename = function() paste0("ACP_Dashboard_Gerencial_S", sem_sel(), "_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
    content = function(file) {
      wb <- createWorkbook()
      addWorksheet(wb, "Resumen_Agrupado")
      writeData(wb, "Resumen_Agrupado", resumen_agrupado_df())
      addWorksheet(wb, "Escenarios_vs_Real")
      writeData(wb, "Escenarios_vs_Real", escenarios_semana_df())
      addWorksheet(wb, "Alertas_Destrabe")
      writeData(wb, "Alertas_Destrabe", destrabe_df())
      addWorksheet(wb, "Clima_F7_F9")
      writeData(wb, "Clima_F7_F9", ACP_DB$clima)
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
}

shinyApp(ui = ui, server = server)
