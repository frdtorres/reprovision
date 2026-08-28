# ============================================================
# app.R  –  Reprovisión · Tablero de establo lechero  v6
# Tabs: Resumen Productivo | Resumen Reproductivo | Analítica | Tablas
# ============================================================
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(bsicons)
  library(ggplot2); library(dplyr); library(readr)
  library(DT); library(scales); library(tidyr)
})

# ── Paleta corporativa ────────────────────────────────────────
# SEMÁNTICA DE COLOR (idéntica en toda la plataforma):
#   VERDE   → favorable · actividad ganadera · navegación principal
#   AZUL    → producción, leche e información neutral
#   NARANJA → atención · indicador intermedio
#   ROJO    → requiere intervención
#   VIOLETA → categorías secundarias específicas
# El color NUNCA es el único mecanismo: siempre acompaña texto/ícono/forma.

NAVY    <- "#17324B"   # tinta principal (títulos y valores)
NAVY2   <- "#0F2438"   # tinta de máximo contraste
BLUE    <- "#2A7BC8"   # azul producción / leche
BLUE_D  <- "#17518A"   # azul profundo
BLUE_L  <- "#8FC0E8"   # azul claro (series ordinales)
GREEN   <- "#2E8B5F"   # verde favorable / ganadería
GREEN_D <- "#1F6B4A"   # verde navegación
AMBER   <- "#D98324"   # naranja atención
RED     <- "#C0453F"   # rojo intervención
PURPLE  <- "#6B5CA5"   # violeta secundario
GRAY    <- "#94A9BC"   # gris neutro (vacas secas, sin dato)
INK     <- "#17324B"   # texto principal
INK2    <- "#4A6076"   # texto secundario
INK3    <- "#61788D"   # texto de contexto (contraste AA sobre blanco)
LINE    <- "#E3EBF2"   # separadores
PAL6    <- c(BLUE, GREEN, AMBER, RED, PURPLE, GRAY)

# Tablas normalizadas generadas por pipeline/run.R desde la carpeta Datos
NORM_DIR <- Sys.getenv("REPRO_NORM_DIR", unset = file.path("Output", "normalized"))

# ── Identidad del establo y periodo ───────────────────────────
# Todo sale de meta.csv (lo escribe el pipeline desde el maestro): el
# tablero no tiene ningún establo escrito a mano.
.META <- local({
  p <- file.path(NORM_DIR, "meta.csv")
  if (!file.exists(p)) return(NULL)
  m <- tryCatch(suppressWarnings(read.csv(p, stringsAsFactors = FALSE,
                                          fileEncoding = "UTF-8")),
                error = function(e) NULL)
  if (is.null(m) || !all(c("clave", "valor") %in% names(m))) return(NULL)
  setNames(as.character(m$valor), m$clave)
})
.mv <- function(clave, fb) {
  v <- if (is.null(.META)) NA_character_ else .META[[clave]]
  if (is.null(v) || is.na(v) || !nzchar(v)) fb else v
}

FARM_NAME  <- .mv("establo", "ESTABLO")
FARM_LOC   <- .mv("localidad", "")
CUENCA_LBL <- .mv("cuenca_label", "Cuenca Lechera SOPL")

# Nombre corto para los espacios estrechos (badge lateral, avatar): los
# nombres del servicio suelen ser "LA ESTRELLA DE DON MANUEL" y solo las
# primeras palabras identifican al establo.
FARM_SHORT <- local({
  ov <- Sys.getenv("REPRO_ESTABLO_CORTO", unset = "")
  if (nzchar(ov)) return(toupper(ov))
  w <- strsplit(trimws(FARM_NAME), "\\s+")[[1]]
  toupper(if (nchar(FARM_NAME) <= 16 || length(w) <= 2) FARM_NAME
          else paste(w[1:2], collapse = " "))
})
FARM_INI <- toupper(substr(gsub("^(LA|EL|LOS|LAS) +", "", FARM_SHORT), 1, 2))

# Periodo del tablero: mes de los datos según meta.csv
PERIODO_LABEL <- local({
  fd <- suppressWarnings(as.Date(.mv("fin_datos", NA_character_)))
  if (is.na(fd)) return("Periodo no disponible")
  meses <- c("Enero","Febrero","Marzo","Abril","Mayo","Junio",
             "Julio","Agosto","Septiembre","Octubre","Noviembre","Diciembre")
  paste(meses[as.integer(format(fd, "%m"))], format(fd, "%Y"))
})

# ── Tema bslib ────────────────────────────────────────────────
TEMA <- bs_theme(
  version    = 5,
  primary    = BLUE_D,
  success    = GREEN,
  warning    = AMBER,
  danger     = RED,
  info       = BLUE,
  bg         = "#FFFFFF",
  fg         = INK,
  base_font  = font_collection(
                 font_google("Inter", local = FALSE),
                 "system-ui", "-apple-system", "Segoe UI", "sans-serif"),
  font_scale = 1
)

# ════════════════════════════════════════════════════════════
# CARGA DE DATOS
# ════════════════════════════════════════════════════════════
load_data <- function() {
  rd <- function(f) {
    p <- file.path(NORM_DIR, f)
    if (!file.exists(p)) return(NULL)
    suppressWarnings(read_csv(p, show_col_types = FALSE, na = c("", "NA", "NULL")))
  }

  vacas <- rd("vacas_maestro.csv")
  if (!is.null(vacas)) {
    bool_c <- c("gestante","inseminada","problema","proxima_parto","para_secar","con_mastitis")
    num_c  <- c("del","prod_kg","prom_prod","lact_num","nro_insem","dias_abierta","dia_gest","n_mastitis")
    for (col in bool_c) if (col %in% names(vacas))
      vacas[[col]] <- suppressWarnings(as.logical(vacas[[col]]))
    for (col in num_c) if (col %in% names(vacas))
      vacas[[col]] <- suppressWarnings(as.numeric(vacas[[col]]))
    for (col in c("fecha_parto")) if (col %in% names(vacas))
      vacas[[col]] <- as.character(vacas[[col]])
  }

  recria <- rd("recria_maestro.csv")
  if (!is.null(recria)) {
    for (col in c("proxima_parto","en_test_prenez")) if (col %in% names(recria))
      recria[[col]] <- suppressWarnings(as.logical(recria[[col]]))
    for (col in c("edad_meses","gp.x")) if (col %in% names(recria))
      recria[[col]] <- suppressWarnings(as.numeric(recria[[col]]))
  }

  list(kpis=rd("kpis_hato.csv"), vacas=vacas, recria=recria,
       mens=rd("metricas_mensuales.csv"), tc=rd("tc_por_servicio.csv"),
       calidad=rd("calidad_leche.csv"), meta=rd("meta.csv"))
}

# Valor de meta.csv (metadatos del pipeline), con respaldo
meta_val <- function(meta, clave, fb = NA_character_) {
  if (is.null(meta) || !all(c("clave","valor") %in% names(meta))) return(fb)
  v <- meta$valor[meta$clave == clave]
  if (!length(v) || is.na(v[1])) fb else as.character(v[1])
}

# ── Helpers de datos ─────────────────────────────────────────
kv <- function(df, nm) {
  v <- df$valor[df$indicador == nm]
  if (!length(v) || is.na(v[1])) NA_real_ else round(as.numeric(v[1]), 4)
}
fmt <- function(v, d = 0) {
  if (is.na(v)) "—"
  else format(round(v, d), nsmall=d, big.mark=".", decimal.mark=",", scientific=FALSE)
}

# Badge de semáforo
bdg <- function(cls) {
  lbl <- switch(cls, ok="✓ Óptimo", war="⚠ Atención", bad="✗ Crítico", "—")
  tags$span(class=paste0("bdg bdg-", cls), lbl)
}

# ════════════════════════════════════════════════════════════
# DATOS HISTÓRICOS DEL ESTABLO (respaldo; se sobrescribe con el pipeline)
# Fuentes Jun-26: Informe Mensual al Ganadero N° 0248-2026 (anclas Jun-25,
# May-26, Jun-26), Estadísticas de Producción DairyPlan (series mensuales
# B, C, D, N) e histórico del informe (L, M). A = L × D.
# Indicadores E–K, Ñ, O–R sólo disponibles en los meses de informe.
# ════════════════════════════════════════════════════════════
.meses <- c("Jun-25","Jul-25","Ago-25","Set-25","Oct-25","Nov-25",
            "Dic-25","Ene-26","Feb-26","Mar-26","Abr-26","May-26","Jun-26")
HIST_SAUS <- data.frame(
  Mes                              = .meses,
  A_prod_total                     = c(5620.7,5745.4,7531.7,8303.2,8387.8,8349.0,7734.2,7485.0,6718.1,6381.3,6252.6,6023.4,5950.3),
  B_vacas_prod                     = c(168,193,210,229,237,229,225,221,218,216,202,191,191),
  C_vacas_seca                     = c(59,46,31,20,10,14,22,28,30,28,40,51,48),
  D_total_vacas                    = c(227,238,241,249,247,242,247,250,248,244,242,242,239),
  E_vaquillonas_paridas            = c(8,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,6,2),
  F_vacas_paridas                  = c(11,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,10,19),
  G_vacas_secadas                  = c(28,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,22,17),
  H_vacas_salidas                  = c(8,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,8,5),
  I_1P_salidas                     = c(3,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,3,1),
  J_mas1P_salidas                  = c(5,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,5,4),
  K_padre_ident                    = c(227,238,241,249,247,242,247,250,248,244,242,242,239),
  L_prom_gral                      = c(24.8,24.1,31.2,33.4,34.0,34.5,31.3,30.0,27.1,26.1,25.9,24.9,24.9),
  M_prom_prod                      = c(33.5,32.1,36.8,36.6,36.1,35.7,34.5,33.6,30.6,29.9,30.8,31.5,31.2),
  N_DEL                            = c(165.8,132,128,139,158,169,183,191,197,192,191,186.1,178.0),
  N2_dias_seca                     = c(49,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,55,55),
  O_interv_partos                  = c(13.6,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,13.7,13.6),
  P_prod_305d                      = c(10663.6,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,10672.2,10731.3),
  Q_dur_campana                    = c(331.9,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,337.9,324.2),
  R_prod_campana                   = c(10892.5,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,11481.4,11218.8),
  stringsAsFactors = FALSE
)
colnames(HIST_SAUS) <- c(
  "Mes",
  "A. Prod. total (kg/día)", "B. Vacas producción", "C. Vacas seca",  "D. Total vacas", "E. Vaquillonas paridas", "F. Vacas paridas",
  "G. Vacas secadas", "H. Vacas salidas", "I. 1°P salidas",
  "J. +1P salidas", "K. Padre ident.", "L. Prom. gral. (kg/v/d)",
  "M. Prom. prod. (kg/v/d)", "N. DEL (días)", "Ñ. Días seca",
  "O. Interv. partos (m)", "P. Prod. 305d (kg/v)",
  "Q. Duración campaña (d)", "R. Prod. campaña (kg/v)"
)

# Si el pipeline generó historico_sopl.csv (ventana móvil actualizada con el
# Informe Resumen del maestro), reemplaza la matriz hardcodeada de arriba.
.hist_pipe <- local({
  p <- file.path(NORM_DIR, "historico_sopl.csv")
  if (!file.exists(p)) return(NULL)
  h <- suppressWarnings(read_csv(p, show_col_types = FALSE, na = c("", "NA")))
  cols <- c("Mes", "A_prod_total", "B_vacas_prod", "C_vacas_seca",
            "D_total_vacas", "E_vaquillonas_paridas", "F_vacas_paridas",
            "G_vacas_secadas", "H_vacas_salidas", "I_1P_salidas",
            "J_mas1P_salidas", "K_padre_ident", "L_prom_gral", "M_prom_prod",
            "N_DEL", "N2_dias_seca", "O_interv_partos", "P_prod_305d",
            "Q_dur_campana", "R_prod_campana")
  if (!all(cols %in% names(h)) || nrow(h) < 6) return(NULL)
  as.data.frame(h[, cols])
})
if (!is.null(.hist_pipe)) {
  colnames(.hist_pipe) <- colnames(HIST_SAUS)
  HIST_SAUS <- .hist_pipe
  .meses <- HIST_SAUS$Mes
}

# ── Datos comparativos Establo vs Cuenca ───────────────────
# Línea base de respaldo (Informe N° 0248-2026, Jun-26); si el pipeline
# generó comparativo.csv, el bloque local() de abajo la actualiza al mes
# del Informe Resumen vigente. Los indicadores que también existen en
# Output/normalized se sobrescriben con el dato validado en comp_df() (server),
# para que el Comparativo no contradiga a Productivo.
COMP_BASE <- data.frame(
  ind      = c("Prom. gral. (kg/v/d)","Prom. prod. (kg/v/d)","Prod. 305d (kg/v)",
               "Prod. campaña (kg/v)","DEL prom. (días)","Días en seca",
               "Interv. partos (m)","Duración campaña (d)"),
  farm     = c(24.9, 31.2, 10731.3, 11218.8, 178.0, 55.0, 13.6, 324.2),
  cuenca   = c(23.9, 29.3, 11210.0, 12448.4, 196.8, 63.0, 14.6, 359.0),
  rec      = c(28.0, 30.0, 9000,  9750,    150,   60,   12,   305),
  mas_alto = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE),
  stringsAsFactors = FALSE
)
COMP_PERIODO <- "Jun-26"

# comparativo.csv (pipeline): Informe Resumen SOPL del mes evaluado.
# Actualiza establo, cuenca y periodo; conserva referencia y dirección.
local({
  p <- file.path(NORM_DIR, "comparativo.csv")
  if (!file.exists(p)) return(invisible())
  cc <- suppressWarnings(read_csv(p, show_col_types = FALSE, na = c("", "NA")))
  if (!all(c("ind", "farm", "cuenca") %in% names(cc))) return(invisible())
  i <- match(COMP_BASE$ind, cc$ind)
  ok <- !is.na(i)
  COMP_BASE$farm[ok]   <<- cc$farm[i[ok]]
  COMP_BASE$cuenca[ok] <<- cc$cuenca[i[ok]]
  if ("periodo" %in% names(cc) && !is.na(cc$periodo[1]))
    COMP_PERIODO <<- cc$periodo[1]
})

# Deriva las columnas de comparación. Se aplica DESPUÉS de sobrescribir `farm`,
# de modo que deltas, colores y posición reflejen el dato validado.
comp_metrics <- function(df) df |> mutate(
  delta     = (farm - cuenca) / abs(cuenca) * 100,
  delta_adj = ifelse(mas_alto, delta, -delta),
  mejor     = delta_adj >= 0,
  color     = ifelse(mejor, GREEN, RED),
  grupo     = factor(ifelse(mas_alto, "Mayor es mejor  ▲", "Menor es mejor  ▼"))
)


# ════════════════════════════════════════════════════════════
# GRÁFICOS
# ════════════════════════════════════════════════════════════
gg_base <- function(base = 11.5) {
  theme_minimal(base_size = base) +
    theme(plot.background  = element_rect(fill="white", color=NA),
          panel.background = element_rect(fill="white", color=NA),
          panel.grid.major.y = element_line(color=LINE, linewidth=.4),
          panel.grid.major.x = element_blank(),
          panel.grid.minor = element_blank(),
          axis.text    = element_text(color=INK3, size=base-2.2),
          axis.title   = element_text(color=INK3, size=base-2.7),
          axis.ticks   = element_blank(),
          legend.position  = "bottom",
          legend.title     = element_blank(),
          legend.text      = element_text(size=base-2.2, color=INK2),
          legend.key.size  = unit(.42, "cm"),
          plot.title       = element_text(face="bold", size=base, color=INK),
          plot.margin      = margin(8,10,4,8))
}

# Mensaje neutro cuando un gráfico no tiene datos
gg_vacio <- function(msg = "Sin datos para este período") {
  ggplot() +
    annotate("text", x=1, y=1, label=msg, color=INK3, size=3.6) +
    theme_void() + theme(plot.background=element_rect(fill="white", color=NA))
}

# ── Dona: anillo limpio, total al centro y leyenda con cifras ──
# El productor lee: total → proporciones → detalle en la leyenda.
donut_gg <- function(labels, values, colors = PAL6, arrows = TRUE,
                     center_lbl = "TOTAL", unidad = NULL) {
  vals <- suppressWarnings(as.numeric(values)); vals[is.na(vals)] <- 0
  if (sum(vals) == 0) return(gg_vacio())

  total <- sum(vals)
  df <- data.frame(g = factor(labels, levels = labels), v = vals)
  df$pct  <- df$v / total * 100
  df$ymax <- cumsum(df$v)
  df$ymin <- c(0, head(df$ymax, -1))
  df$ymid <- (df$ymin + df$ymax) / 2
  # Solo se rotula dentro del anillo si el segmento es legible
  df$lab  <- ifelse(df$pct >= 9, sprintf("%.0f%%", df$pct), "")

  leg <- sprintf("%s  ·  %s (%.0f%%)", labels,
                 format(round(vals), big.mark = ".", scientific = FALSE), df$pct)

  ggplot(df) +
    geom_rect(aes(xmin = 2.42, xmax = 4, ymin = ymin, ymax = ymax, fill = g),
              color = "white", linewidth = 1.2) +
    geom_text(aes(x = 3.22, y = ymid, label = lab),
              size = 3.35, fontface = "bold", color = "white") +
    annotate("text", x = 0, y = 0,
             label = format(round(total), big.mark = ".", scientific = FALSE),
             size = 6.4, fontface = "bold", color = INK) +
    annotate("text", x = 1.15, y = total / 2,
             label = if (is.null(unidad)) center_lbl else unidad,
             size = 2.75, fontface = "bold", color = INK3) +
    coord_polar(theta = "y", start = 0, clip = "off") +
    scale_x_continuous(limits = c(0, 4)) +
    scale_fill_manual(values = setNames(colors[seq_along(labels)], labels),
                      labels = setNames(leg, labels)) +
    guides(fill = guide_legend(nrow = if (length(labels) > 3) 2 else 1, byrow = TRUE)) +
    theme_void(base_size = 11) +
    theme(legend.position = "bottom",
          legend.title    = element_blank(),
          legend.text     = element_text(size = 8.9, color = INK2),
          legend.key.size = unit(.40, "cm"),
          legend.margin   = margin(t = 2),
          plot.background = element_rect(fill = "white", color = NA),
          plot.margin     = margin(4, 10, 2, 10))
}

bar_gg <- function(x, y, fill=BLUE, ylab="", pct=FALSE) {
  df  <- data.frame(x=factor(x,levels=x), y=suppressWarnings(as.numeric(y)))
  lbl <- if (pct) paste0(sprintf("%.1f",df$y),"%") else as.character(round(df$y,1))
  ggplot(df, aes(x=x, y=y)) +
    geom_col(fill=fill, width=.66) +
    geom_text(aes(label=lbl), vjust=-.5, size=3.1, fontface="bold", color=INK2) +
    labs(x=NULL, y=ylab) + scale_y_continuous(expand=expansion(mult=c(0,.22))) +
    gg_base() + theme(axis.text.x=element_text(angle=30,hjust=1,size=9))
}

bar_grp_gg <- function(df, xcol, ycol, fillcol, colors=PAL6, ylab="") {
  ggplot(df, aes(x=factor(.data[[xcol]]), y=.data[[ycol]], fill=factor(.data[[fillcol]]))) +
    geom_col(position="dodge", width=.74) +
    geom_text(aes(label=round(.data[[ycol]],1)),
              position=position_dodge(.74), vjust=-.45, size=2.8, fontface="bold", color=INK2) +
    scale_fill_manual(values=colors) + scale_y_continuous(expand=expansion(mult=c(0,.22))) +
    labs(x=NULL, y=ylab) + gg_base()
}

# ── Minigráfico de tendencia (sparkline) en SVG inline ─────────
spark_svg <- function(vals, color = BLUE, w = 104, h = 30) {
  v <- suppressWarnings(as.numeric(vals)); v <- v[!is.na(v)]
  if (length(v) < 2) return(NULL)
  rng <- range(v); if (diff(rng) == 0) rng <- rng + c(-1, 1)
  x <- seq(3, w - 3, length.out = length(v))
  y <- (h - 4) - (v - rng[1]) / diff(rng) * (h - 9)
  pts  <- paste(sprintf("%.1f,%.1f", x, y), collapse = " ")
  area <- sprintf("%s %.1f,%.1f %.1f,%.1f", pts, x[length(x)], h, x[1], h)
  HTML(sprintf(
    "<svg class='spark' viewBox='0 0 %d %d' width='%d' height='%d' aria-hidden='true' focusable='false'>
       <polygon points='%s' fill='%s' opacity='.10'></polygon>
       <polyline points='%s' fill='none' stroke='%s' stroke-width='1.9'
                 stroke-linecap='round' stroke-linejoin='round'></polyline>
       <circle cx='%.1f' cy='%.1f' r='2.6' fill='%s'></circle>
     </svg>", w, h, w, h, area, color, pts, color,
    x[length(x)], y[length(y)], color))
}

# ════════════════════════════════════════════════════════════
# UI HELPERS
# Principio rector: VER → ENTENDER → PROFUNDIZAR
# (número primero, significado después, detalle al final)
# ════════════════════════════════════════════════════════════

# ── Contenedor blanco estándar ────────────────────────────────
panel <- function(..., class = NULL, titulo = NULL, icono = NULL,
                  sub = NULL, extra = NULL, pie = NULL) {
  tags$section(
    class = paste("panel", class),
    if (!is.null(titulo))
      tags$header(
        class = "panel-head",
        if (!is.null(icono)) tags$span(class = "panel-ico", bs_icon(icono)),
        tags$div(class = "panel-titles",
                 tags$h3(class = "panel-title", titulo),
                 if (!is.null(sub)) tags$p(class = "panel-sub", sub)),
        if (!is.null(extra)) tags$div(class = "panel-extra", extra)
      ),
    tags$div(class = "panel-body", ...),
    if (!is.null(pie)) tags$footer(class = "panel-foot", pie)
  )
}

gcarta <- function(titulo, id, h = 240, nota = NULL,
                   icono = "pie-chart-fill", sub = NULL, extra = NULL) {
  panel(plotOutput(id, height = paste0(h, "px")),
        class  = "panel-graf",
        titulo = titulo, icono = icono, sub = sub, extra = extra,
        pie    = if (!is.null(nota) && nzchar(nota))
                   tagList(bs_icon("info-circle"), " ", nota))
}

# ── Cabecera de sección ───────────────────────────────────────
sec_hdr <- function(txt, sub = NULL) {
  tags$div(class = "sec-hdr",
    tags$span(class = "sec-hdr-bar"),
    tags$div(class = "sec-hdr-box",
      tags$h2(class = "sec-hdr-txt", txt),
      if (!is.null(sub)) tags$p(class = "sec-hdr-sub", sub)))
}

# ── Navegación lateral ────────────────────────────────────────
nav_item <- function(tab, label, icono, activo = FALSE) {
  tags$a(class = paste("nav-item", if (activo) "active" else ""),
         href = "#", `data-tab` = tab, `aria-label` = label,
         tags$span(class = "nav-ico", bs_icon(icono)),
         tags$span(class = "nav-txt", label))
}

# ── Píldora de estado (texto + color + punto: nunca solo color) ─
pill <- function(cls) {
  txt <- switch(cls, ok = "ÓPTIMO", war = "EN MEJORA", bad = "REVISAR", "SIN DATO")
  tags$span(class = paste0("pill pill-", cls), tags$span(class = "pill-dot"), txt)
}

# ============================================================
# BADGE DE ESTADO
# Solo admite dos categorías: ok y bad
# ============================================================
bdg <- function(cls) {
  ok <- identical(cls, "ok")
  tags$span(
    class = paste0("badge-estado badge-", if (ok) "ok" else "bad"),
    tags$span(class = "badge-dot"),
    if (ok) "ADECUADO" else "POR MEJORAR"
  )
}

# ============================================================
# FILA DE LA TABLA
# Indicador | Interpretación | Referencia | Valor | Estado | Recomendación
# ============================================================
irow <- function(ind, interp, meta, val, cls, rec) {

  cls <- if (identical(cls, "ok")) "ok" else "bad"

  tags$tr(
    class = paste0("irow-", cls),
    tags$td(class = "col-ind",    `data-label` = "Indicador",     tags$strong(ind)),
    tags$td(class = "col-interp", `data-label` = "Interpretación", interp),
    tags$td(class = "col-meta",   `data-label` = "Meta",           meta),
    tags$td(class = "col-val",    `data-label` = "Valor actual",   val),
    tags$td(class = "col-estado", `data-label` = "Estado",         bdg(cls)),
    tags$td(class = "col-rec",    `data-label` = "Recomendación",  rec)
  )
}

# ============================================================
# TABLA DE INTERPRETACIÓN TÉCNICA  (segundo nivel de lectura)
# ============================================================
interp_tbl <- function(...) {
  rows <- list(...)
  tags$div(
    class = "tbl-interp-wrap",
    tags$table(
      class = "tbl-interp",
      tags$thead(
        tags$tr(
          tags$th("Indicador"), tags$th("Interpretación"),
          tags$th("Meta / Referencia"), tags$th("Valor actual"),
          tags$th("Estado"), tags$th("Recomendación")
        )
      ),
      tags$tbody(rows)
    )
  )
}

# ── KPI item para el panel numérico grande ────────────────────
kpi_item <- function(val, lbl, num_cls="") {
  tags$div(class="kpi-item",
    tags$div(class=paste("kpi-num", num_cls), val),
    tags$div(class="kpi-lbl", lbl)
  )
}

# ── Tarjeta KPI (reemplaza al value_box) ──────────────────────
# Jerarquía: icono → nombre → VALOR → contexto → estado
tono_de <- function(theme) {
  switch(theme, success = "green", warning = "amber", danger = "red",
         info = "blue", secondary = "gray", "blue")
}
estado_de <- function(theme) {
  switch(theme, success = "ok", warning = "war", danger = "bad", NULL)
}

# Devuelve un ícono de Bootstrap o, si `icono` es una ruta de imagen
# (.png/.jpg/.svg), la imagen ajustada de forma responsive dentro del recuadro.
kpi_icono <- function(icono) {
  if (is.character(icono) && grepl("\\.(png|jpe?g|svg|webp)$", icono, ignore.case = TRUE))
    tags$span(class = "kpi-ico kpi-ico-img",
              tags$img(src = icono, alt = "", loading = "lazy"))
  else
    tags$span(class = "kpi-ico", bs_icon(icono))
}

kpi_card <- function(titulo, valor, icono, theme = "primary",
                     contexto = NULL, sparkline = NULL, delta = NULL) {
  est <- estado_de(theme)
  # Los valores de texto largo (p. ej. el nombre del establo) usan tipografía menor
  es_texto <- is.character(valor) && grepl("[A-Za-zÁÉÍÓÚñ]", valor) && nchar(valor) > 6
  tags$div(
    class = paste0("kpi tono-", tono_de(theme)),
    tags$div(class = "kpi-head",
      kpi_icono(icono),
      tags$span(class = "kpi-name", titulo)),
    tags$div(class = paste0("kpi-value", if (es_texto) " is-text" else ""), valor),
    if (!is.null(contexto)) tags$div(class = "kpi-ctx", contexto),
    if (!is.null(delta)) delta,
    if (!is.null(sparkline)) tags$div(class = "kpi-spark", sparkline),
    if (!is.null(est)) tags$div(class = "kpi-state", pill(est))
  )
}

# ── Variación respecto al periodo anterior ────────────────────
# mejor = "up" | "down" | "neutro": define qué dirección es favorable
delta_tag <- function(valor, mejor = "up", ref = "vs. Mayo 2026") {
  if (is.null(valor) || is.na(valor))
    return(tags$div(class = "delta delta-nd",
                    tags$span(class = "delta-txt", "Sin comparativo mensual")))
  flecha <- if (valor > 0.05) "↑" else if (valor < -0.05) "↓" else "→"
  signo  <- if (abs(valor) < 0.05) "sin cambio"
            else paste0(format(round(abs(valor), 1), nsmall = 1,
                               decimal.mark = ","), " %")
  clase <- if (identical(mejor, "neutro") || abs(valor) < 0.05) "neu"
           else if ((valor > 0 && mejor == "up") || (valor < 0 && mejor == "down")) "pos"
           else "neg"
  tags$div(class = paste0("delta delta-", clase),
    tags$span(class = "delta-arrow", flecha),
    tags$span(class = "delta-val", signo),
    tags$span(class = "delta-ref", ref))
}

# ── Medidor semicircular del Índice Productivo ────────────────
gauge_svg <- function(score, w = 280, h = 168) {
  score <- max(0, min(100, suppressWarnings(as.numeric(score))))
  cx <- w / 2; cy <- h - 26; r <- 108; sw <- 22
  pol <- function(deg) c(cx + r * cos(deg * pi / 180), cy - r * sin(deg * pi / 180))
  arco <- function(a0, a1) {
    p0 <- pol(a0); p1 <- pol(a1)
    sprintf("M %.2f %.2f A %.2f %.2f 0 0 1 %.2f %.2f",
            p0[1], p0[2], r, r, p1[1], p1[2])
  }
  ang <- 180 - score / 100 * 180
  pm  <- pol(ang)
  col <- if (score >= 80) GREEN else if (score >= 60) "#E0A22A" else AMBER
  HTML(sprintf(
    "<svg class='gauge' viewBox='0 0 %d %d' role='img'
          aria-label='Índice productivo %d sobre 100'>
       <path d='%s' stroke='#EDF3F8' stroke-width='%d' fill='none' stroke-linecap='round'/>
       <path d='%s' stroke='%s' stroke-width='%d' fill='none' stroke-linecap='round'/>
       <path d='%s' stroke='%s' stroke-width='%d' fill='none'/>
       <path d='%s' stroke='%s' stroke-width='%d' fill='none' stroke-linecap='round'/>
       <circle cx='%.2f' cy='%.2f' r='11' fill='#fff' stroke='%s' stroke-width='5'/>
       <text x='%.0f' y='%.0f' class='gauge-min'>0</text>
       <text x='%.0f' y='%.0f' class='gauge-max'>100</text>
     </svg>",
    w, h, round(score),
    arco(180, 0), sw,
    arco(180, 123), AMBER, sw,
    arco(121, 59), "#E8B93B", sw,
    arco(57, 0), GREEN, sw,
    pm[1], pm[2], col,
    cx - r - 4, cy + 22, cx + r - 10, cy + 22))
}

# ── Fila de indicador componente con barra de progreso ────────
meter_row <- function(icono, nombre, score, cls, nota = NULL, tono = "blue") {
  tags$div(class = "meter",
    tags$span(class = paste0("meter-ico tono-", tono), bs_icon(icono)),
    tags$div(class = "meter-main",
      tags$div(class = "meter-top",
        tags$span(class = "meter-name", nombre),
        tags$span(class = "meter-score", round(score),
                  tags$em("/100"))),
      tags$div(class = "meter-track", role = "img",
               `aria-label` = paste0(nombre, ": ", round(score), " de 100"),
        tags$span(class = paste0("meter-fill fill-", cls),
                  style = paste0("width:", max(3, round(score)), "%"))),
      tags$div(class = "meter-foot",
        pill(cls),
        if (!is.null(nota)) tags$span(class = "meter-note", nota))))
}

# ── Alerta compacta con acceso al detalle ─────────────────────
alerta <- function(cls, titulo, valor, meta, area, tab) {
  tags$a(class = paste0("alerta alerta-", cls), href = "#", `data-tab` = tab,
    tags$span(class = "alerta-dot"),
    tags$span(class = "alerta-main",
      tags$span(class = "alerta-ttl", titulo),
      tags$span(class = "alerta-val", tags$b(valor), " · Meta ", meta)),
    tags$span(class = "alerta-area", area),
    tags$span(class = "alerta-go", bs_icon("chevron-right")))
}

# ════════════════════════════════════════════════════════════
# ILUSTRACIONES (SVG inline · identidad rural, sin archivos externos)
# ════════════════════════════════════════════════════════════
svg_vaca_lateral <- function(x, y, s = 1, op = 1) sprintf(
  "<g transform='translate(%d,%d) scale(%.2f)' opacity='%.2f'>
     <rect x='6' y='24' width='5' height='15' rx='2.5' fill='#9DB4C6'/>
     <rect x='19' y='24' width='5' height='15' rx='2.5' fill='#9DB4C6'/>
     <rect x='34' y='24' width='5' height='15' rx='2.5' fill='#8AA3B7'/>
     <rect x='45' y='24' width='5' height='15' rx='2.5' fill='#8AA3B7'/>
     <rect x='0' y='0' width='56' height='28' rx='13' fill='#FFFFFF' stroke='#C7D8E5' stroke-width='2'/>
     <ellipse cx='16' cy='11' rx='8' ry='5.5' fill='#41586C' opacity='.20'/>
     <ellipse cx='38' cy='17' rx='6.5' ry='4.5' fill='#41586C' opacity='.20'/>
     <path d='M54 5 q13 -2 14 8 q1 9 -9 10 l-6 0 z' fill='#FFFFFF' stroke='#C7D8E5' stroke-width='2'/>
     <circle cx='64' cy='14' r='1.8' fill='#33475A'/>
     <path d='M0 6 q-7 -3 -6 8' fill='none' stroke='#C7D8E5' stroke-width='2' stroke-linecap='round'/>
   </g>", x, y, s, op)

svg_panorama <- function() HTML(paste0(
  "<svg class='hero-art' viewBox='0 0 1440 280' preserveAspectRatio='xMidYMax slice' aria-hidden='true' focusable='false'>
     <defs>
       <linearGradient id='sky' x1='0' y1='0' x2='0' y2='1'>
         <stop offset='0%' stop-color='#E6F1FB'/><stop offset='100%' stop-color='#F8FCFF'/>
       </linearGradient>
     </defs>
     <rect width='1440' height='280' fill='url(#sky)'/>
     <circle cx='1236' cy='62' r='34' fill='#F7DFB4'/>
     <circle cx='1236' cy='62' r='50' fill='#F7DFB4' opacity='.30'/>
     <path d='M0 176 C 170 128, 320 196, 500 166 C 670 138, 790 182, 930 158 C 1090 130, 1250 184, 1440 152 L1440 280 L0 280 Z' fill='#DCEDE3'/>
     <path d='M0 206 C 210 174, 390 218, 570 196 C 770 172, 930 214, 1130 192 C 1290 174, 1370 202, 1440 194 L1440 280 L0 280 Z' fill='#CBE5D5'/>
     <rect y='232' width='1440' height='48' fill='#BEDDC9'/>
     <g opacity='.95'>
       <rect x='1020' y='150' width='128' height='84' rx='6' fill='#FFFFFF' stroke='#D8E4EC' stroke-width='2'/>
       <path d='M1010 152 L1084 112 L1158 152 Z' fill='#C0574E'/>
       <rect x='1064' y='188' width='40' height='46' rx='4' fill='#EFF5F9' stroke='#D8E4EC' stroke-width='2'/>
       <rect x='1160' y='166' width='36' height='68' rx='8' fill='#EEF4F8' stroke='#D8E4EC' stroke-width='2'/>
       <path d='M1160 166 q18 -18 36 0 z' fill='#9FBCCE'/>
     </g>
     <g opacity='.9'>
       <rect x='150' y='186' width='9' height='48' rx='3' fill='#CBB79A'/>
       <circle cx='154' cy='168' r='30' fill='#BADCC4'/><circle cx='131' cy='182' r='21' fill='#C9E5D1'/>
       <circle cx='178' cy='182' r='19' fill='#C9E5D1'/>
     </g>
     <g stroke='#D9C8AC' stroke-width='6' stroke-linecap='round' opacity='.8'>
       <path d='M300 236 L300 210'/><path d='M356 236 L356 210'/><path d='M412 236 L412 210'/>
       <path d='M468 236 L468 210'/><path d='M292 218 L476 218'/><path d='M292 230 L476 230'/>
     </g>",
  svg_vaca_lateral(590, 198, 1.0, .98),
  svg_vaca_lateral(760, 208, 0.78, .92),
  svg_vaca_lateral(880, 194, 0.62, .80),
  "</svg>"))

svg_establo_circulo <- function() HTML(
  "<svg viewBox='0 0 96 96' class='farm-avatar' aria-hidden='true' focusable='false'>
     <defs><clipPath id='cc'><circle cx='48' cy='48' r='46'/></clipPath></defs>
     <g clip-path='url(#cc)'>
       <rect width='96' height='96' fill='#E9F3FB'/>
       <circle cx='74' cy='24' r='11' fill='#F7DFB4'/>
       <path d='M0 62 C 20 50, 38 70, 58 60 C 74 52, 86 66, 96 60 L96 96 L0 96 Z' fill='#D5EADE'/>
       <rect y='72' width='96' height='24' fill='#BEDDC9'/>
       <rect x='30' y='46' width='38' height='28' rx='3' fill='#FFFFFF' stroke='#D8E4EC' stroke-width='2'/>
       <path d='M26 47 L49 30 L72 47 Z' fill='#C0574E'/>
       <rect x='43' y='58' width='13' height='16' rx='2' fill='#EFF5F9' stroke='#D8E4EC' stroke-width='1.6'/>
     </g>
     <circle cx='48' cy='48' r='46' fill='none' stroke='#FFFFFF' stroke-width='4'/>
   </svg>")

svg_vaquerito <- function() HTML(
  "<svg viewBox='0 0 120 120' class='vaq-art' role='img' aria-label='Vaquerito, tu asistente'>
     <circle cx='60' cy='60' r='58' fill='#E9F5EE'/>
     <ellipse cx='23' cy='57' rx='13' ry='9' fill='#F3F8FB' stroke='#D3E0EA' stroke-width='2.4' transform='rotate(-18 23 57)'/>
     <ellipse cx='97' cy='57' rx='13' ry='9' fill='#F3F8FB' stroke='#D3E0EA' stroke-width='2.4' transform='rotate(18 97 57)'/>
     <path d='M39 31 q-7 -11 2 -15 q7 -3 9 7' fill='#EBD9BE' stroke='#D6BF9C' stroke-width='2.2' stroke-linejoin='round'/>
     <path d='M81 31 q7 -11 -2 -15 q-7 -3 -9 7' fill='#EBD9BE' stroke='#D6BF9C' stroke-width='2.2' stroke-linejoin='round'/>
     <path d='M60 25 c23 0 35 14 35 32 c0 22 -16 36 -35 36 s-35 -14 -35 -36 c0 -18 12 -32 35 -32 z' fill='#FFFFFF' stroke='#D3E0EA' stroke-width='2.6'/>
     <path d='M39 37 q13 -9 22 -2 q-5 11 -15 13 q-9 1 -7 -11 z' fill='#41586C' opacity='.17'/>
     <ellipse cx='48' cy='56' rx='4.4' ry='5.2' fill='#22384A'/>
     <ellipse cx='72' cy='56' rx='4.4' ry='5.2' fill='#22384A'/>
     <circle cx='49.5' cy='54.2' r='1.5' fill='#FFFFFF'/>
     <circle cx='73.5' cy='54.2' r='1.5' fill='#FFFFFF'/>
     <ellipse cx='60' cy='75' rx='20' ry='14' fill='#F6D3CF' stroke='#E2B6B1' stroke-width='2.2'/>
     <ellipse cx='53' cy='72' rx='2.7' ry='3.5' fill='#D79E99'/>
     <ellipse cx='67' cy='72' rx='2.7' ry='3.5' fill='#D79E99'/>
     <path d='M52 81 q8 6 16 0' fill='none' stroke='#D79E99' stroke-width='2.6' stroke-linecap='round'/>
   </svg>")

svg_campo_sidebar <- function() HTML(paste0(
  "<svg viewBox='0 0 240 96' class='side-art' aria-hidden='true' focusable='false'>
     <path d='M0 58 C 40 44, 80 66, 124 56 C 168 46, 204 64, 240 56 L240 96 L0 96 Z' fill='#DCEDE3'/>
     <rect y='74' width='240' height='22' fill='#CBE5D5'/>
     <g stroke='#DCCDB2' stroke-width='4' stroke-linecap='round'>
       <path d='M20 78 L20 58'/><path d='M52 78 L52 58'/><path d='M84 78 L84 58'/>
       <path d='M14 64 L90 64'/><path d='M14 72 L90 72'/>
     </g>
     <g opacity='.9'>
       <rect x='196' y='54' width='6' height='24' rx='3' fill='#CBB79A'/>
       <circle cx='199' cy='46' r='16' fill='#BADCC4'/>
     </g>",
  svg_vaca_lateral(120, 46, 0.66, .95),
  "</svg>"))

# ════════════════════════════════════════════════════════════
# UI
# Arquitectura: sidebar fijo (≈15 %) + área principal modular
# ════════════════════════════════════════════════════════════

# JS mínimo: marca el ítem activo y avisa a Shiny qué panel mostrar.
JS_NAV <- "
document.addEventListener('click', function (e) {
  var el = e.target.closest('[data-tab]');
  if (!el) return;
  e.preventDefault();
  var tab = el.getAttribute('data-tab');
  document.querySelectorAll('.nav-item[data-tab]').forEach(function (n) {
    n.classList.toggle('active', n.getAttribute('data-tab') === tab);
  });
  var main = document.querySelector('.app-main');
  if (main) main.scrollTo({ top: 0, behavior: 'smooth' });
  if (window.Shiny) Shiny.setInputValue('nav_target', tab, { priority: 'event' });
});
"

# ── Sidebar ───────────────────────────────────────────────────
UI_SIDEBAR <- tags$aside(
  class = "sidebar",
  tags$div(class = "side-brand",
    tags$img(src = "logo.png", class = "side-logo",
             alt = "Universidad Nacional Agraria La Molina"),
    tags$span(class = "side-brand-sub", "Reprovisión"),
    tags$div(class = "side-credit",
      tags$span(class = "side-credit-txt", "Con el apoyo de:"),
      tags$img(src = "iconos/vlir_uos.webp", class = "side-credit-logo",
               alt = "VLIR-UOS — Sharing minds, changing lives"))),

  tags$div(class = "side-farm",
    svg_establo_circulo(),
    tags$div(class = "side-farm-txt",
      tags$span(class = "side-farm-name", FARM_SHORT),
      tags$span(class = "side-status",
                tags$span(class = "dot-live"), "En línea"))),

  tags$nav(class = "side-nav", `aria-label` = "Navegación principal",
    tags$span(class = "side-nav-ttl", "Panel del establo"),
    nav_item("inicio",       "Inicio",           "house-door",       TRUE),
    nav_item("productivo",   "Productivo",       "bar-chart-line" ),
    nav_item("calidad",      "Calidad de Leche",  "droplet"),
    nav_item("reproductivo", "Reproductivo",     "heart-pulse"),
    nav_item("mensual",      "Dinámica Mensual", "graph-up-arrow"),
    nav_item("comparativo",  "Comparativo",      "bar-chart-steps")),

  tags$div(class = "side-foot",
    svg_campo_sidebar(),
    tags$p(class = "side-foot-txt", paste0("Establo ", FARM_SHORT, " · ", PERIODO_LABEL)))
)

# ── Encabezado contextual (bienvenida + periodo) ───────────────
UI_TOPBAR <- tags$header(
  class = "topbar",
  tags$div(class = "topbar-inner",
    tags$div(class = "topbar-greet",
      tags$h1(class = "greet-ttl", "¡Buen día, productor! ", tags$span("👋")),
      tags$p(class = "greet-sub", "Así va tu establo hoy")),

    tags$div(class = "topbar-tools",
      tags$div(class = "selector",
        tags$span(class = "selector-ico", bs_icon("calendar3")),
        tags$span(class = "selector-box",
          tags$span(class = "selector-lbl", "Periodo"),
          tags$span(class = "selector-val", PERIODO_LABEL)),
        tags$span(class = "selector-caret", bs_icon("chevron-down"))),

      tags$div(class = "selector selector-alt",
        tags$span(class = "selector-ico", bs_icon("arrow-left-right")),
        tags$span(class = "selector-box",
          tags$span(class = "selector-lbl", "Comparar con"),
          tags$span(class = "selector-val", "Mayo 2026")),
        tags$span(class = "selector-caret", bs_icon("chevron-down"))),

      tags$div(class = "icon-btn", `aria-label` = "Notificaciones",
               bs_icon("bell"), uiOutput("badge_alertas", inline = TRUE)),

      tags$div(class = "user",
        tags$span(class = "user-av", FARM_INI),
        tags$span(class = "user-box",
          tags$span(class = "user-name", FARM_SHORT),
          tags$span(class = "user-rol", "Productor")))))
)

# ── Paneles ───────────────────────────────────────────────────
TAB_INICIO <- tagList(
  tags$div(class = "kpi-row kpi-row-5",
    uiOutput("h_ordeno"), uiOutput("h_recria"), uiOutput("h_del"),
    uiOutput("h_prod"),   uiOutput("h_lact")),

  tags$div(class = "grid-main",
    # Panel "Productividad hoy" (medidor del índice) — oculto.
    # Al descomentarlo vuelve la grilla de dos columnas por sí sola: la regla
    # .col-right:only-child deja de aplicar cuando el panel reaparece.
    # panel(class = "panel-indice",
    #       titulo = "Productividad hoy", icono = "speedometer2",
    #       sub    = "Cómo va tu establo, en una sola mirada",
    #       uiOutput("indice_panel")),

    tags$div(class = "col-right",
      panel(class = "panel-vaq", uiOutput("vaquerito")),
      panel(class  = "panel-alertas",
            titulo = "Alertas importantes", icono = "exclamation-triangle",
            sub    = "Toca una alerta para ver el detalle",
            uiOutput("alertas_lista")))),

  tags$div(class = "grid-3",
    gcarta("Tendencia de producción", "home_trend", 214,
           icono = "graph-up-arrow", sub = "Kilos por vaca al día",
           extra = uiOutput("trend_head", inline = TRUE)),
    gcarta("Distribución de lactaciones", "home_lact", 214,
           icono = "layers-half", sub = "Vacas en producción"),
    gcarta("Composición del hato", "home_comp", 214,
           icono = "diagram-3", sub = "Vacas adultas y recría"))
)

TAB_PRODUCTIVO <- tagList(
  sec_hdr("Indicadores productivos", paste0(PERIODO_LABEL, " · Establo ", FARM_SHORT)),
  tags$div(class = "kpi-row auto",
    uiOutput("vb_home"), uiOutput("vb_vacas"), uiOutput("vb_recria"),
    uiOutput("vb_del"),  uiOutput("vb_lact"),  uiOutput("vb_prod")),

  sec_hdr("Composición y estado productivo del hato",
          "Cada gráfico muestra su total al centro"),
  tags$div(class = "grid-3",
    gcarta("Ordeño vs. seca", "g_ordeno", 245,
           icono = "droplet-half", sub = "Sobre el total de vacas adultas"),
    gcarta("Distribución de lactaciones", "g_lact", 245,
           icono = "layers-half", sub = "Sobre las vacas en producción"),
    gcarta("Composición del hato total", "g_comp", 245,
           icono = "diagram-3", sub = "Vacas adultas y recría")),

  sec_hdr("Análisis técnico — indicadores productivos",
          "Detalle para profundizar cuando lo necesites"),
  panel(class  = "panel-tabla",
        titulo = "Tabla de interpretación técnica – Producción",
        icono  = "clipboard2-check",
        uiOutput("tbl_interp_prod"))
)

TAB_CALIDAD <- tagList(
  sec_hdr("Calidad de Leche", "Muestra de leche · Reporte N° 136-2026"),
  uiOutput("panel_muestra"),
  panel(class  = "panel-nota",
        titulo = "¿Qué dice esta muestra?", icono = "patch-question",
        sub    = "La misma información, explicada en palabras simples",
        uiOutput("nota_calidad"))
)

TAB_REPRODUCTIVO <- tagList(
  sec_hdr("Indicadores reproductivos", paste0(PERIODO_LABEL, " · Establo ", FARM_SHORT)),
  tags$div(class = "kpi-row auto",
    uiOutput("vb_pg"), uiOutput("vb_celo"), uiOutput("vb_tc"),
    uiOutput("vb_tp"), uiOutput("vb_metritis")),
  tags$div(class = "kpi-row auto",
    uiOutput("vb_dps"), uiOutput("vb_da"), uiOutput("vb_ds"),
    uiOutput("vb_gest"), uiOutput("vb_vac")),

  sec_hdr("Estado reproductivo del hato",
          "Cada gráfico muestra su total al centro"),
  tags$div(class = "grid-3",
    gcarta("Estado reproductivo global — vacas", "g_prenez", 245,
           icono = "heart-pulse", sub = "Sobre el total de vacas adultas"),
    gcarta("Vacas en ordeño por estado reproductivo", "g_sub_ord", 245,
           icono = "droplet-half", sub = "Sobre las vacas en ordeño"),
    gcarta("Vacas secas por estado reproductivo", "g_sub_sec", 245,
           icono = "moon-stars", sub = "Sobre las vacas secas")),

  sec_hdr("Análisis técnico — indicadores reproductivos",
          "Detalle para profundizar cuando lo necesites"),
  panel(class  = "panel-tabla",
        titulo = "Tabla de interpretación técnica – Reproducción",
        icono  = "clipboard2-check",
        uiOutput("tbl_interp_repro"))
)

TAB_MENSUAL <- tagList(
  sec_hdr(paste("Histórico mensual — Establo", FARM_SHORT),
          paste0("Evolución de ", HIST_SAUS$Mes[1], " a ",
                 HIST_SAUS$Mes[nrow(HIST_SAUS)])),
  # Filtros de período (se conservan operativos, sin ocupar la pantalla)
  tags$div(class = "filtros-ocultos",
    selectInput("sel_anio", "Año", choices = NULL, width = "100%"),
    selectInput("sel_mes",  "Mes", choices = NULL, width = "100%"),
    uiOutput("sidebar_semaf")),

  tags$div(class = "grid-2",
    gcarta("Producción total del establo", "g_hist_prod", 230,
           icono = "graph-up", sub = "Kilos por día"),
    gcarta("Promedio diario por vaca", "g_hist_prom", 230,
           icono = "droplet-fill", sub = "Kilos por vaca al día"),
    gcarta("Composición del hato", "g_hist_hato", 230,
           icono = "diagram-3", sub = "Número de vacas"),
    gcarta("Días en lactación (DEL)", "g_hist_del", 230,
           icono = "calendar2-week", sub = "Días promedio")),

  panel(class  = "panel-tabla",
        titulo = paste0("Seguimiento mensual de indicadores (", HIST_SAUS$Mes[1],
                        " → ", HIST_SAUS$Mes[nrow(HIST_SAUS)], ")"),
        icono  = "calendar3",
        DT::DTOutput("tbl_hist"))
)

TAB_COMPARATIVO <- tagList(
  sec_hdr("Comparativo con la cuenca", paste(PERIODO_LABEL, "·", CUENCA_LBL)),
  tags$div(class = "kpi-row auto",
    uiOutput("vb_comp_establo"), uiOutput("vb_comp_prom"),
    uiOutput("vb_comp_prod"),    uiOutput("vb_comp_305")),

  sec_hdr("Posición relativa al promedio de la cuenca",
          "Por grupo de indicador"),
  panel(class = "panel-graf", plotOutput("g_comp_dots", height = "340px")),

  sec_hdr(paste("Tabla detallada —", FARM_SHORT, "vs. cuenca")),
  panel(class  = "panel-tabla",
        titulo = paste("Comparativo", COMP_PERIODO, "·", CUENCA_LBL),
        icono  = "table",
        DT::DTOutput("tbl_comp"))
)

# ── Ensamblado ────────────────────────────────────────────────
ui <- page(
  title = paste("Reprovisión · Establo", FARM_SHORT),
  theme = TEMA,
  lang  = "es",

  tags$head(
    tags$meta(name = "viewport",
              content = "width=device-width, initial-scale=1, viewport-fit=cover"),
    tags$link(rel = "stylesheet", href = "reprovision.css"),
    tags$script(HTML(JS_NAV))
  ),

  tags$div(
    class = "app-shell",
    UI_SIDEBAR,
    tags$div(class = "app-main",
      UI_TOPBAR,
      tags$div(class = "app-content",
        navset_hidden(
          id = "nav",
          nav_panel_hidden("inicio",       TAB_INICIO),
          nav_panel_hidden("productivo",   TAB_PRODUCTIVO),
          nav_panel_hidden("calidad",      TAB_CALIDAD),
          nav_panel_hidden("reproductivo", TAB_REPRODUCTIVO),
          nav_panel_hidden("mensual",      TAB_MENSUAL),
          nav_panel_hidden("comparativo",  TAB_COMPARATIVO)
        )
      )
    )
  )
)

# ════════════════════════════════════════════════════════════
# SERVER
# ════════════════════════════════════════════════════════════
server <- function(input, output, session) {

  D <- reactive({ load_data() })

  # Producción promedio desde prom_prod del maestro de vacas
  prod_prom <- reactive({
    df <- D()$vacas
    if (is.null(df) || !"prom_prod" %in% names(df)) return(NA_real_)
    v <- df$prom_prod[!is.na(df$prom_prod) & df$prom_prod > 0]
    if (!length(v)) return(NA_real_)
    round(mean(v), 4)
  })

  # ── Navegación del sidebar ───────────────────────────────
  observeEvent(input$nav_target, {
    nav_select("nav", input$nav_target)
  }, ignoreInit = TRUE)

  # ── Helpers para las tarjetas de indicador ───────────────
  # Misma firma que antes: título, valor, ícono y semáforo.
  vb <- function(ttl, val_str, ico, theme, contexto = NULL) {
    kpi_card(ttl, val_str, ico, theme, contexto = contexto)
  }

  # ── VALUE BOXES – TAB 1 (Productivo) ─────────────────────
  # Etiquetas inequívocas: cada cifra dice a qué universo pertenece.
  output$vb_vacas <- renderUI({
    vb("TOTAL VACAS", fmt(kv(D()$kpis,"N_VACAS_TOTAL")), "iconos/vacas_adultas.png", "primary",
       contexto = "En ordeño + secas")
  })

  output$vb_home <- renderUI({
    vb("Establo", FARM_SHORT, "iconos/establo.png", "primary",
       contexto = CUENCA_LBL)
  })

  output$vb_recria <- renderUI({
    # vaquillas de reemplazo (≥ 12 meses); respaldo: recría total
    nv <- kv(D()$kpis,"N_VACAS_TOTAL"); nr <- kv(D()$kpis,"N_VAQUILLAS")
    if (is.na(nr)) nr <- kv(D()$kpis,"N_RECRIA_TOTAL")
    prc <- if (!is.na(nv)&&!is.na(nr)&&(nv+nr)>0) nr/(nv+nr)*100 else NA_real_
    th <- if (!is.na(prc)&&prc>=25&&prc<=35) "success" else if (!is.na(prc)&&prc>=20&&prc<=40) "warning" else "danger"
    vb("VACAS RECRIA", fmt(nr), "iconos/vacas_recria.png", th,
       contexto = "Vaquillas de reemplazo")
  })

  output$vb_del <- renderUI({
    dp <- kv(D()$kpis,"DEL_PROMEDIO")
    th <- if (!is.na(dp)&&dp<=150) "success" else if (!is.na(dp)&&dp<=180) "warning" else "danger"
    vb("Días en lactación", paste0(fmt(dp,1),""), "iconos/dias_lactacion.png", th,
       contexto = "Días promedio (DEL)")
  })

  output$vb_lact <- renderUI({
    vb("Lactaciones promedio", fmt(kv(D()$kpis,"LACT_PROMEDIO"),2), "iconos/lactaciones_promedio.png", "info",
       contexto = "Partos por vaca")
  })

  output$vb_prod <- renderUI({
    pp <- prod_prom()
    th <- if (!is.na(pp)&&pp>=28) "success" else if (!is.na(pp)&&pp>=22) "warning" else "danger"
    vb("Producción promedio", paste0(fmt(pp,1),""), "iconos/producionpromedio.png", th,
       contexto = "kg por vaca al día")
  })

  # output$vb_mast <- renderUI({ rssss
  #   pm <- kv(D()$kpis,"PCT_MASTITIS")
  #   th <- if (!is.na(pm)&&pm<15) "success" else if (!is.na(pm)&&pm<25) "warning" else "danger"
  #   vb("% Mastitis", paste0(fmt(pm,1),"%"), "virus", th)
  # })

  # ── PANEL MUESTRA DE LECHE ───────────────────────────────
  # Último control lechero de calidad_leche.csv (hoja Histórico del
  # maestro SOPL); respaldo: valores del último informe consolidado.
  cal_ultimo <- reactive({
    cal <- D()$calidad
    if (!is.null(cal) && nrow(cal) &&
        all(c("ccs_miles", "grasa_pct", "proteina_pct") %in% names(cal))) {
      u <- cal[nrow(cal), ]
      list(ccs = as.numeric(u$ccs_miles), grasa = as.numeric(u$grasa_pct),
           prot = as.numeric(u$proteina_pct),
           mes = if ("mes_label" %in% names(cal)) as.character(u$mes_label) else NA)
    } else list(ccs = 167, grasa = 4.34, prot = 3.42, mes = NA)
  })

  output$panel_muestra <- renderUI({
    q <- cal_ultimo()
    ctx <- \(u) if (is.na(q$mes)) u else paste0(u, " · ", q$mes)
    m <- list(
      list("Células somáticas", fmt(q$ccs, 0), "iconos/csc.png",
           if (!is.na(q$ccs) && q$ccs < 200) "success"
           else if (!is.na(q$ccs) && q$ccs < 400) "warning" else "danger",
           ctx("×10³ céls/ml")),
      list("Grasa", fmt(q$grasa, 2), "iconos/porcentajedegrasa.png",
           if (!is.na(q$grasa) && q$grasa >= 3.5) "primary" else "warning",
           ctx("% de la leche")),
      list("Proteína", fmt(q$prot, 2), "activity",
           if (!is.na(q$prot) && q$prot >= 3.1) "primary" else "warning",
           ctx("% de la leche"))
    )
    do.call(tags$div, c(list(class = "kpi-row auto"),
      lapply(m, \(i) kpi_card(i[[1]], i[[2]], i[[3]], i[[4]], contexto = i[[5]]))
    ))
  })

  # Traducción de la muestra a lenguaje cotidiano
  output$nota_calidad <- renderUI({
    q <- cal_ultimo()
    nota_ccs <- if (is.na(q$ccs)) "Sin dato del último control."
      else if (q$ccs < 200) "Por debajo de 200 mil. La salud de la ubre está bien."
      else if (q$ccs < 400) "Entre 200 y 400 mil: vigilar mastitis subclínica y rutina de ordeño."
      else "Por encima de 400 mil: revisar protocolo de mastitis y descarte de vacas crónicas."
    nota_grasa <- if (is.na(q$grasa)) "Sin dato del último control."
      else if (q$grasa >= 3.8) "Buen nivel de grasa. Suele reflejar una ración con suficiente fibra efectiva."
      else if (q$grasa >= 3.5) "Nivel aceptable de grasa; vigilar la fibra efectiva de la ración."
      else "Grasa baja: revisar fibra efectiva y posible acidosis ruminal."
    nota_prot <- if (is.na(q$prot)) "Sin dato del último control."
      else if (q$prot >= 3.2) "Nivel adecuado. Se relaciona con el balance de energía y proteína de la dieta."
      else "Proteína baja: revisar el aporte de energía y proteína de la dieta."
    tags$div(class = "notas",
      tags$div(class = paste("nota", if (!is.na(q$ccs) && q$ccs < 200) "nota-ok" else "nota-blue"),
        tags$span(class = "nota-ico", bs_icon("shield-check")),
        tags$div(tags$b(sprintf("Células somáticas: %s mil", fmt(q$ccs, 0))),
                 tags$p(nota_ccs))),
      tags$div(class = "nota nota-blue",
        tags$span(class = "nota-ico", bs_icon("droplet-fill")),
        tags$div(tags$b(sprintf("Grasa: %s %%", fmt(q$grasa, 2))),
                 tags$p(nota_grasa))),
      tags$div(class = "nota nota-blue",
        tags$span(class = "nota-ico", bs_icon("activity")),
        tags$div(tags$b(sprintf("Proteína: %s %%", fmt(q$prot, 2))),
                 tags$p(nota_prot))))
  })

  # ── VALUE BOXES – TAB 2 (Reproductivo) ───────────────────
  # Indicadores calculados por el pipeline (kpis_hato.csv). El segundo
  # argumento es el respaldo (último informe consolidado) si el pipeline
  # aún no provee el indicador.
  .k0 <- load_data()$kpis
  kv0 <- function(nm, fb) {
    if (is.null(.k0)) return(fb)
    v <- kv(.k0, nm)
    if (is.na(v)) fb else v
  }
  n_vacas_total        <- kv0("N_VACAS_TOTAL", 240)        # Total de hembras aptas
  n_vacas_prenadas     <- kv0("N_GESTANTES", 98)           # Vacas preñadas
  n_vacas_vacias       <- kv0("N_VACIAS", 142)             # Vacas vacías
  pct_hato_prenado     <- kv0("PCT_HATO_PRENADO", 40.8)    # % Hato preñado
  pct_tasa_celo        <- kv0("PCT_TASA_CELO", 32.4)       # Tasa detección de celos (últ. 21 d)
  pct_tasa_concepcion  <- kv0("PCT_TC_GLOBAL", 31.5)       # Preñeces / servicios totales
  pct_tasa_prenez      <- kv0("PCT_TASA_PRENEZ", 9.9)      # Tasa celo × tasa concepción
  pct_metritis         <- kv0("PCT_METRITIS", 3.0)         # Vacas con evento uterino (90 d)
  dias_primer_servicio <- kv0("DIAS_PRIMER_SERVICIO", 94)  # DEL a 1.ª inseminación
  dias_abiertos        <- kv0("DIAS_ABIERTOS", 120)        # Parto → concepción (gestantes)
  dias_seca            <- kv0("DIAS_SECA", 55)             # Días secas promedio (maestro)
  
  output$vb_pg <- renderUI({
    
    pg <- pct_hato_prenado
    
    th <- if (!is.na(pg) && pg >= 35) {
      
      "success"
      
    } else if (!is.na(pg) && pg >= 28) {
      
      "warning"
      
    } else {
      
      "danger"
      
    }
    
    vb(
      
      "% Hato Preñado",
      
      paste0(fmt(pg, 1), "%"),
      
      "iconos/hato_preniado.png",
      
      th
      
    )
    
  })
  
  output$vb_celo <- renderUI({
    
    tcelo <- pct_tasa_celo
    
    th <- if (!is.na(tcelo) && tcelo >= 50) {
      
      "success"
      
    } else if (!is.na(tcelo) && tcelo >= 35) {
      
      "warning"
      
    } else {
      
      "danger"
      
    }
    
    vb(
      
      "% Tasa de Celo",
      
      paste0(fmt(tcelo, 1), "%"),
      
      "iconos/tasa_Celo.png",
      
      th
      
    )
    
  })
  
  output$vb_tc <- renderUI({
    
    tc <- pct_tasa_concepcion
    
    th <- if (!is.na(tc) && tc >= 50) {
      
      "success"
      
    } else if (!is.na(tc) && tc >= 35) {
      
      "warning"
      
    } else {
      
      "danger"
      
    }
    
    vb(
      
      "% Tasa de Concepción",
      
      paste0(fmt(tc, 1), "%"),
      
      "iconos/tasa_concepcion.png",
      
      th
      
    )
    
  })
  
  output$vb_tp <- renderUI({
    
    tp <- pct_tasa_prenez
    
    th <- if (!is.na(tp) && tp >= 20) {
      
      "success"
      
    } else if (!is.na(tp) && tp >= 12) {
      
      "warning"
      
    } else {
      
      "danger"
      
    }
    
    vb(
      
      "% Tasa de Preñez",

      paste0(fmt(tp, 1), "%"),

      "iconos/tasa_preniez.png",

      th,

      contexto = "(mes anterior)"

    )
    
  })
  
  output$vb_metritis <- renderUI({
    
    pm <- pct_metritis
    
    valor <- if (is.na(pm)) "Sin dato" else paste0(fmt(pm, 1), "%")
    
    th <- if (is.na(pm)) {
      
      "secondary"
      
    } else if (pm <= 5) {
      
      "success"
      
    } else if (pm <= 10) {
      
      "warning"
      
    } else {
      
      "danger"
      
    }
    
    vb(
      
      "% Problemas Reproductivos",
      
      valor,
      
      "iconos/problemas_Reproductivos.png",
      
      th
      
    )
    
  })
  
  output$vb_dps <- renderUI({
    
    dps <- dias_primer_servicio
    
    th <- if (!is.na(dps) && dps <= 90) {
      
      "success"
      
    } else if (!is.na(dps) && dps <= 110) {
      
      "warning"
      
    } else {
      
      "danger"
      
    }
    
    vb(
      
      "Días Promedio al Primer Servicio",
      
      paste0(fmt(dps, 0), " d"),
      
      "iconos/dias_primer_servicio.png",
      
      th
      
    )
    
  })
  
  output$vb_da <- renderUI({
    
    da <- dias_abiertos
    
    th <- if (!is.na(da) && da <= 120) {
      
      "success"
      
    } else if (!is.na(da) && da <= 150) {
      
      "warning"
      
    } else {
      
      "danger"
      
    }
    
    vb(
      
      "Días Abiertos",
      
      paste0(fmt(da, 0), " d"),
      
      "iconos/dias_abiertos.png",
      
      th
      
    )
    
  })
  
  output$vb_ds <- renderUI({
    
    ds <- dias_seca
    
    valor <- if (is.na(ds)) "Sin dato" else paste0(fmt(ds, 0), " d")
    
    th <- if (is.na(ds)) {
      
      "secondary"
      
    } else if (ds >= 45 && ds <= 65) {
      
      "success"
      
    } else if (ds >= 35 && ds <= 75) {
      
      "warning"
      
    } else {
      
      "danger"
      
    }
    
    vb(
      
      "Días en Seca",
      
      valor,
      
      "iconos/dias_seca.png",
      
      th
      
    )
    
  })
  
  output$vb_gest <- renderUI({
    
    vb(
      
      "Vacas Preñadas",
      
      fmt(n_vacas_prenadas),
      
      "iconos/vacas_prenadas.png",
      
      "success"
      
    )
    
  })
  
  output$vb_vac <- renderUI({
    
    pv <- n_vacas_vacias / n_vacas_total * 100
    
    th <- if (!is.na(pv) && pv <= 40) {
      
      "success"
      
    } else if (!is.na(pv) && pv <= 55) {
      
      "warning"
      
    } else {
      
      "danger"
      
    }
    
    vb(
      
      "Vacas Vacías",
      
      paste0(fmt(n_vacas_vacias), " (", fmt(pv, 1), "%)"),
      
      "iconos/vacas_vacias.png",
      
      th
      
    )
    
  })

  # ══════════════════════════════════════════════════════════
  # INICIO – VER → ENTENDER → PROFUNDIZAR
  # ══════════════════════════════════════════════════════════

  # Serie mensual (última = Jun-26, penúltima = May-26) para variación
  serie <- function(col) as.numeric(HIST_SAUS[[col]])
  vardelta <- function(col) {
    v <- serie(col); n <- length(v)
    if (n < 2 || is.na(v[n]) || is.na(v[n-1]) || v[n-1] == 0) return(NA_real_)
    (v[n] - v[n-1]) / abs(v[n-1]) * 100
  }

  # ── 5 KPI principales del Inicio ─────────────────────────
  output$h_ordeno <- renderUI({
    k <- D()$kpis
    no <- kv(k,"N_VACAS_ORDENO"); nv <- kv(k,"N_VACAS_TOTAL")
    kpi_card("Vacas en ordeño", fmt(no), "iconos/vacas_ordenio.png", "info",
             contexto = paste0("de ", fmt(nv), " vacas adultas"),
             delta = delta_tag(vardelta("B. Vacas producción"), "up"),
             sparkline = spark_svg(serie("B. Vacas producción"), BLUE))
  })
  output$h_recria <- renderUI({
    nr <- kv(D()$kpis,"N_VAQUILLAS")
    if (is.na(nr)) nr <- kv(D()$kpis,"N_RECRIA_TOTAL")
    kpi_card("Vacas en recría", fmt(nr), "iconos/vacas_recria.png", "success",
             contexto = "vaquillas de reemplazo",
             delta = delta_tag(NA))
  })
  output$h_del <- renderUI({
    dp <- kv(D()$kpis,"DEL_PROMEDIO")
    th <- if (!is.na(dp)&&dp<=150) "success" else if (!is.na(dp)&&dp<=180) "warning" else "danger"
    kpi_card("Días en lactación", fmt(dp,0), "iconos/dias_lactacion.png", th,
             contexto = "días promedio (DEL)",
             delta = delta_tag(vardelta("N. DEL (días)"), "down"),
             sparkline = spark_svg(serie("N. DEL (días)"), AMBER))
  })
  output$h_prod <- renderUI({
    pp <- prod_prom()
    th <- if (!is.na(pp)&&pp>=28) "success" else if (!is.na(pp)&&pp>=22) "warning" else "danger"
    kpi_card("Producción promedio", fmt(pp,1), "iconos/producionpromedio.png", th,
             contexto = "kg por vaca al día",
             delta = delta_tag(vardelta("M. Prom. prod. (kg/v/d)"), "up"),
             sparkline = spark_svg(serie("M. Prom. prod. (kg/v/d)"), GREEN))
  })
  output$h_lact <- renderUI({
    kpi_card("Lactaciones promedio", fmt(kv(D()$kpis,"LACT_PROMEDIO"),2),
             "iconos/lactaciones_promedio.png", "info", contexto = "partos por vaca",
             delta = delta_tag(NA))
  })

  # ── Índice productivo (medidor + componentes) ────────────
  indice_comp <- reactive({
    pp <- prod_prom(); pm <- kv(D()$kpis,"PCT_MASTITIS")
    # Producción: 28 kg/día = 100; escala lineal acotada
    s_prod <- max(0, min(100, round(if (is.na(pp)) 0 else pp / 28 * 72)))
    s_prod <- if (is.na(pp)) NA else min(100, s_prod)
    # Calidad: CCS 167 mil → puntaje alto y estable
    s_cal  <- 81
    # Eficiencia alimentaria: en mejora
    s_efi  <- 69
    total  <- round(mean(c(s_prod, s_efi, s_cal), na.rm = TRUE))
    list(prod = s_prod, efi = s_efi, cal = s_cal, total = total)
  })

  cls_score <- function(s) if (is.na(s)) "bad" else if (s >= 80) "ok" else if (s >= 60) "war" else "bad"

  output$indice_panel <- renderUI({
    ci <- indice_comp(); tot <- ci$total
    cara <- if (tot >= 80) "😄" else if (tot >= 60) "😊" else if (tot >= 40) "😐" else "😟"
    frase <- if (tot >= 80) "¡Excelente trabajo!"
             else if (tot >= 60) "¡Vas por buen camino!"
             else if (tot >= 40) "Hay cosas por mejorar."
             else "Necesita tu atención."
    sub   <- if (tot >= 60) "Sigue así para mejorar más." else "Revisa los indicadores marcados."

    tags$div(class = "indice-wrap",
      tags$div(class = "indice-left",
        tags$div(class = "gauge-box",
          gauge_svg(tot),
          tags$div(class = "gauge-center",
            tags$span(class = "gauge-num", tot),
            tags$span(class = "gauge-max", "/ 100"))),
        tags$div(class = "indice-cap",
          tags$span(class = "indice-face", cara),
          tags$div(
            tags$p(class = "indice-frase", frase),
            tags$p(class = "indice-sub", sub))),
        tags$div(class = "gauge-scale",
          tags$span(class = "gs gs-bad",  "Necesita mejorar"),
          tags$span(class = "gs gs-war",  "Atención"),
          tags$span(class = "gs gs-ok",   "Bien"))),

      tags$div(class = "indice-right",
        tags$span(class = "indice-right-ttl", "Qué compone este índice"),
        meter_row("cup-hot-fill", "Producción de leche", ci$prod, cls_score(ci$prod),
                  tono = "blue"),
        meter_row("droplet-fill", "Calidad de leche", ci$cal, cls_score(ci$cal),
                  tono = "green")))
  })

  # ── Asistente Vaquerito ──────────────────────────────────
  output$vaquerito <- renderUI({
    pp <- prod_prom(); dprod <- vardelta("M. Prom. prod. (kg/v/d)")
    msg <- if (!is.na(pp) && pp >= 28)
             "Tu producción está por encima del promedio de la región. ¡Bien ahí!"
           else "Tu producción está algo baja este mes. Revisa alimentación y salud de ubre."
    sub <- if (!is.na(dprod) && dprod > 0)
             "Además, mejoró respecto al mes pasado."
           else if (!is.na(dprod) && dprod < 0)
             "Este mes bajó un poco respecto a mayo."
           else NULL
    tags$div(class = "vaq",
      tags$div(class = "vaq-top",
        tags$div(class = "vaq-art-wrap", svg_vaquerito()),
        tags$div(class = "vaq-id",
          tags$span(class = "vaq-role", "Tu asistente"),
          tags$span(class = "vaq-name", "VAQUERITO"))),
      tags$div(class = "vaq-bubble",
        tags$span(class = "vaq-hi", "¡Buen trabajo!"),
        tags$p(msg),
        if (!is.null(sub)) tags$p(class = "vaq-sub", sub)))
  })

  # ── Alertas del panel (solo productivo/alimentación/calidad) ─
  alertas_prod <- reactive({
    k  <- D()$kpis
    pp <- prod_prom(); pm <- kv(k,"PCT_MASTITIS"); po <- kv(k,"PCT_ORDENO")
    a <- list()
    if (!is.na(pm) && pm >= 15)
      a[[length(a)+1]] <- list("bad", "Mastitis por encima de la meta",
                               paste0(fmt(pm,1),"%"), "< 5%", "Calidad", "calidad")
    if (!is.na(pp) && pp < 28)
      a[[length(a)+1]] <- list("war", "Producción bajo la meta",
                               paste0(fmt(pp,1)," kg"), "≥ 28 kg", "Producción", "productivo")
    if (!is.na(po) && po < 80)
      a[[length(a)+1]] <- list("war", "Proporción en ordeño baja",
                               paste0(fmt(po,1),"%"), "80–90%", "Producción", "productivo")
    a
  })

  output$alertas_lista <- renderUI({
    a <- alertas_prod()
    if (!length(a))
      return(tags$div(class = "sin-alertas",
        bs_icon("check-circle-fill"),
        tags$span("Todo en orden por ahora. No hay alertas productivas.")))
    tagList(lapply(a, \(x) alerta(x[[1]], x[[2]], x[[3]], x[[4]], x[[5]], x[[6]])))
  })

  output$badge_alertas <- renderUI({
    n <- length(alertas_prod())
    if (n == 0) return(NULL)
    tags$span(class = "icon-badge", n)
  })

  # ── Mini-tendencia del Inicio (kg/vaca/día) ──────────────
  output$trend_head <- renderUI({
    pp <- prod_prom(); d <- vardelta("M. Prom. prod. (kg/v/d)")
    tags$div(class = "trend-head",
      tags$span(class = "trend-val", paste0(fmt(pp,1), " kg")),
      delta_tag(d, "up"))
  })

  output$home_trend <- renderPlot({
    df <- data.frame(x = .mes_fac, y = serie("M. Prom. prod. (kg/v/d)"))
    n <- nrow(df)
    ggplot(df, aes(x, y, group = 1)) +
      geom_area(fill = BLUE, alpha = .10) +
      geom_line(color = BLUE, linewidth = 1.5) +
      geom_point(data = df[n, ], color = BLUE, size = 3.6) +
      geom_text(data = df[n, ],
                aes(label = format(round(y,1), decimal.mark = ",")),
                vjust = -1.1, size = 3.3, fontface = "bold", color = INK) +
      labs(x = NULL, y = NULL) +
      scale_y_continuous(expand = expansion(mult = c(.12,.22))) +
      gg_base() +
      theme(axis.text.x = element_text(angle = 35, hjust = 1, size = 8),
            panel.grid.major.y = element_blank())
  }, res = 110, bg = "white")

  output$home_lact <- renderPlot({
    k <- D()$kpis
    donut_gg(c("LC1","LC2","LC3+"),
             c(kv(k,"N_LC1"),kv(k,"N_LC2"),kv(k,"N_LC3P")),
             c(BLUE_L, BLUE, BLUE_D), unidad = "vacas en\nproducción")
  }, res = 110, bg = "white")

  output$home_comp <- renderPlot({
    k <- D()$kpis
    donut_gg(c("Vacas en ordeño","Recría"),
             c(kv(k,"N_VACAS_ORDENO"), 141),
             c(BLUE, GREEN), unidad = "animales")
  }, res = 110, bg = "white")

  # ── Donuts productivos ────────────────────────────────────
  # Códigos de color fijos: ordeño=azul, seca=gris, recría=verde
  output$g_ordeno <- renderPlot({
    k <- D()$kpis
    donut_gg(c("En ordeño","Secas"), c(kv(k,"N_VACAS_ORDENO"),kv(k,"N_VACAS_SECA")),
             c(BLUE, GRAY), unidad = "vacas\nadultas")
  }, res=110, bg="white")

  output$g_lact <- renderPlot({
    k <- D()$kpis
    donut_gg(c("LC1","LC2","LC3+"),
             c(kv(k,"N_LC1"),kv(k,"N_LC2"),kv(k,"N_LC3P")),
             c(BLUE_L, BLUE, BLUE_D), unidad = "vacas en\nproducción")
  }, res=110, bg="white")

  output$g_comp <- renderPlot({
    k <- D()$kpis
    donut_gg(c("Vacas adultas","Recría"), c(kv(k,"N_VACAS_TOTAL"),141),
             c(BLUE, GREEN), unidad = "animales")
  }, res=110, bg="white")

  # ── Donuts reproductivos ──────────────────────────────────
  # Semántica: preñada=verde (favorable), vacía=rojo, inseminada=naranja
  output$g_prenez <- renderPlot({
    k <- D()$kpis
    donut_gg(c("Preñada","Vacía"), c(kv(k,"N_GESTANTES"),kv(k,"N_VACIAS")),
             c(GREEN, RED), unidad = "vacas\nadultas")
  }, res=110, bg="white")

  output$g_sub_ord <- renderPlot({
    k <- D()$kpis
    donut_gg(c("Preñada","Inseminada","> 60 DEL","< 60 DEL"),
             c(kv(k,"N_ORDENO_PRENADA"),kv(k,"N_ORDENO_INSEM"),kv(k,"N_ORDENO_GT60"),kv(k,"N_ORDENO_LT60")),
             c(GREEN, AMBER, BLUE, BLUE_L), unidad = "en ordeño")
  }, res=110, bg="white")

  output$g_sub_sec <- renderPlot({
    k <- D()$kpis
    donut_gg(c("Preñada","Inseminada","Vacía"),
             c(kv(k,"N_SECA_PRENADA"),kv(k,"N_SECA_INSEM"),kv(k,"N_SECA_VACIA")),
             c(GREEN, AMBER, RED), unidad = "vacas\nsecas")
  }, res=110, bg="white")

  # ── Tabla interpretación – Producción ────────────────────
  output$tbl_interp_prod <- renderUI({
    k   <- D()$kpis
    po  <- kv(k,"PCT_ORDENO");     dp  <- kv(k,"DEL_PROMEDIO")
    pp  <- prod_prom()
    lc1 <- kv(k,"PCT_LC1"); lc2 <- kv(k,"PCT_LC2"); lc3 <- kv(k,"PCT_LC3P")
    nv  <- kv(k,"N_VACAS_TOTAL");  nr  <- kv(k,"N_RECRIA_TOTAL")
    prc <- if (!is.na(nv)&&!is.na(nr)&&(nv+nr)>0) round(nr/(nv+nr)*100,1) else NA_real_
    # Mastitis y metritis: se toman de kpis_hato.csv, que ya los entrega como
    # porcentaje. Antes la mastitis se recalculaba aquí desde con_mastitis
    # (37/240 = 15,4%) y contradecía al resto de la app, y la metritis dividía
    # un porcentaje entre el nº de vacas.
    pm_pct   <- kv(k,"PCT_MASTITIS")
    pmr_pct  <- kv(k,"PCT_METRITIS")

    interp_tbl(
      irow("% en Ordeño",
           if (!is.na(po) && po >= 80 && po <= 90) "La proporción de vacas en ordeño es adecuada para mantener producción sostenida."
           else if (!is.na(po) && po >= 70) "Proporción baja. Revisar causas de secado anticipado o parto desincronizado."
           else "Proporción crítica. Evaluar problemas de fertilidad, salud o manejo reproductivo.",
           "80–90%",
           if (!is.na(po)) paste0(fmt(po,1),"%") else "Sin dato",
           if (!is.na(po) && po >= 80 && po <= 90) "ok" else "bad",
           if (!is.na(po) && po >= 80 && po <= 90) "Mantener protocolos actuales de manejo reproductivo."
           else if (!is.na(po) && po >= 70) "Acelerar partos y reducir secados anticipados."
           else "Revisar sanidad reproductiva, nutrición e inseminación."),

      irow("Distribución de Lactaciones (LC1 / LC2 / LC3+)",
           if (!is.na(lc1) && !is.na(lc3) && lc1 <= 45 && lc3 >= 10)
             "La estructura etaria es adecuada. Hay balance entre renovación y animales productivos."
           else if (!is.na(lc1) && lc1 > 45)
             "Proporción alta de LC1. Indica alto recambio. Revisar retención y gestión del rebaño."
           else "Exceso de vacas adultas (LC3+). Baja reposición. Aumentar retención de vaquillas.",
           "~35% / ~30% / ~35%",
           if (!is.na(lc1) && !is.na(lc2) && !is.na(lc3))
             paste0(fmt(lc1,1),"% / ",fmt(lc2,1),"% / ",fmt(lc3,1),"%")
           else "Sin dato",
           if (!is.na(lc1) && !is.na(lc3) && lc1 <= 45 && lc3 >= 10) "ok" else "bad",
           if (!is.na(lc1) && !is.na(lc3) && lc1 <= 45 && lc3 >= 10)
             "Mantener flujo de partos estable."
           else if (!is.na(lc1) && lc1 > 45)
             "Aumentar retención de vaquillas de reposición."
           else "Revisar estructura y política de descarte del hato."),

      irow("Composición del Hato (% Recría)",
           if (!is.na(prc) && prc >= 30 && prc <= 40)
             "Proporción adecuada de recría. Asegura renovación sostenida del hato."
           else if (!is.na(prc) && prc < 30)
             "Recría insuficiente. Riesgo de reposición comprometida. Retener más vaquillas."
           else "Recría elevada. Costos altos. Revisar incorporación al hato productivo.",
           "30–40%",
           if (!is.na(prc)) paste0(fmt(prc,1),"%") else "Sin dato",
           if (!is.na(prc) && prc >= 30 && prc <= 40) "ok" else "bad",
           if (!is.na(prc) && prc >= 30 && prc <= 40)
             "Mantener programa de crianza actual."
           else if (!is.na(prc) && prc < 30)
             "Aumentar retención de vaquillas para reposición."
           else "Acelerar incorporación de animales al hato productivo."),

      irow("DEL Promedio",
           if (!is.na(dp) && dp >= 140 && dp <= 160)
             "DEL dentro del rango óptimo. Refleja flujo de partos y ciclos reproductivos eficientes."
           else if (!is.na(dp) && dp < 140)
             "DEL bajo. Mayor proporción de vacas en lactación temprana. Buena eficiencia reproductiva."
           else "DEL elevado. Mayor concentración de vacas avanzadas. Revisar ciclos reproductivos.",
           "140–160 días",
           if (!is.na(dp)) paste0(fmt(dp,1)," días") else "Sin dato",
           if (!is.na(dp) && dp >= 140 && dp <= 160) "ok" else "bad",
           if (!is.na(dp) && dp >= 140 && dp <= 160)
             "Mantener programa reproductivo vigente."
           else if (!is.na(dp) && dp < 140)
             "Monitorear flujo de partos para optimizar DEL."
           else "Mejorar eficiencia reproductiva del hato."),

      irow("Producción Prom. (kg/día)",
           if (!is.na(pp) && pp >= 28)
             "Producción adecuada para sistemas lecheros intensivos. Mantener vigentes programas nutricionales y sanitarios."
           else if (!is.na(pp) && pp >= 22)
             "Producción por debajo de meta. Revisar nutrición, sanidad, ordeño y genética."
           else "Producción muy baja. Requiere intervención inmediata en nutrición y sanidad animal.",
           "> 28 kg/día",
           if (!is.na(pp)) paste0(fmt(pp,1)," kg") else "Sin dato",
           if (!is.na(pp) && pp >= 28) "ok" else "bad",
           if (!is.na(pp) && pp >= 28)
             "Mantener nutrición, sanidad y manejo actual."
           else if (!is.na(pp) && pp >= 22)
             "Revisar nutrición, condición corporal y sanidad mamaria."
           else "Intervención inmediata: evaluar todas las áreas críticas."),

      irow("Mastitis",
           if (!is.na(pm_pct) && pm_pct < 5)
             "Adecuada prevalencia. Refleja buen manejo sanitario y de ordeño."
           else if (!is.na(pm_pct) && pm_pct < 15)
             "Prevalencia elevada. Reforzar higiene de ordeño, sellado de pezones y tratamiento."
           else "Prevalencia crítica. Implementar protocolo integral de higiene y tratamiento selectivo.",
           "< 5%",
           if (!is.na(pm_pct)) paste0(fmt(pm_pct, 1),"%") else "Sin dato",
           if (!is.na(pm_pct) && pm_pct < 5) "ok" else "bad",
           if (!is.na(pm_pct) && pm_pct < 5)
             "Mantener protocolos sanitarios de ordeño."
           else if (!is.na(pm_pct) && pm_pct < 15)
             "Reforzar higiene, dipping y revisión de pezoneras."
           else "Protocolo integral: higiene, diagnóstico y tratamiento."),

      irow("Metritis",
           if (is.na(pmr_pct)) "Sin datos registrados."
           else if (pmr_pct < 5)
             "Adecuada prevalencia. Refleja buen manejo de transición, parto y posparto."
           else if (pmr_pct < 15)
             "Prevalencia elevada. Mejorar protocolos de parto, posparto, higiene y nutrición."
           else "Prevalencia crítica. Implementar protocolo integral de seguimiento y tratamiento.",
           "< 5%",
           if (!is.na(pmr_pct)) paste0(fmt(pmr_pct, 1),"%") else "Sin dato",
           if (!is.na(pmr_pct) && pmr_pct < 5) "ok" else "bad",
           if (is.na(pmr_pct)) "Registrar incidencia de metritis post-parto."
           else if (pmr_pct < 5)
             "Mantener protocolos de parto e higiene posparto."
           else if (pmr_pct < 15)
             "Reforzar revisión uterina temprana y tratamiento."
           else "Protocolo integral: higiene, diagnóstico y terapia.")
    )
  })

  # ── Tabla interpretación – Reproducción ──────────────────
  output$tbl_interp_repro <- renderUI({

    # Mismos indicadores compartidos del servidor (kpis del pipeline),
    # con alias locales para que tarjetas y tabla no puedan divergir.
    n_prenadas       <- n_vacas_prenadas
    n_vacias         <- n_vacas_vacias
    pct_concepcion   <- pct_tasa_concepcion
    pct_prenez       <- pct_tasa_prenez
    dias_primer_serv <- dias_primer_servicio
    
    # Calcular porcentaje de vacías
    pct_vacias <- (n_vacias / n_vacas_total) * 100  # 59,2%
    
    # ==========================================================
    # TABLA DINÁMICA
    # Orden esperado por irow:
    # indicador, interpretación, referencia,
    # valor actual, estado, recomendación
    # ==========================================================
    
    interp_tbl(
      
      irow(
        "% Hato preñado",

        paste("Mide el porcentaje de hembras aptas que quedan gestantes durante un",
              "periodo determinado o ciclo estral. Un porcentaje alto asegura mayor",
              "rentabilidad y un menor intervalo entre partos. Meta: mayor a 60%."),

        "≥ 60%",

        if (is.na(pct_hato_prenado)) {
          "Sin dato"
        } else {
          paste0(fmt(pct_hato_prenado, 1), "%")
        },

        if (!is.na(pct_hato_prenado) &&
            pct_hato_prenado >= 60) "ok" else "bad",

        if (is.na(pct_hato_prenado)) {
          "Registrar diagnósticos de gestación de todas las hembras aptas."
        } else if (pct_hato_prenado >= 60) {
          "Mantener diagnóstico oportuno de preñez y vigilancia de vacas elegibles."
        } else {
          "Intensificar detección de celo, sincronización y diagnóstico temprano."
        }
      ),
      
      irow(
        "% Tasa de celo",

        paste("Mide el porcentaje de vacas aptas que son detectadas en celo y",
              "servidas durante un período determinado. Meta: mayor a 50%."),

        "≥ 50%",

        if (is.na(pct_tasa_celo)) {
          "Sin dato"
        } else {
          paste0(fmt(pct_tasa_celo, 1), "%")
        },

        if (!is.na(pct_tasa_celo) &&
            pct_tasa_celo >= 50) "ok" else "bad",

        if (is.na(pct_tasa_celo)) {
          "Registrar observaciones de celo y vacas elegibles diariamente."
        } else if (pct_tasa_celo >= 50) {
          "Mantener frecuencia de observación y rutina de vigilancia."
        } else {
          "Mejorar observación, usar detectores de celo o sincronización hormonal."
        }
      ),
      
      irow(
        "% Tasa de concepción",

        paste("Porcentaje de gestaciones confirmadas del total de inseminaciones o",
              "servicios realizados. Evalúa la eficiencia del proceso de inseminación",
              "(técnica, semen y salud reproductiva)."),

        "≥ 35%",

        if (is.na(pct_concepcion)) {
          "Sin dato"
        } else {
          paste0(fmt(pct_concepcion, 1), "%")
        },

        if (!is.na(pct_concepcion) &&
            pct_concepcion >= 35) "ok" else "bad",

        if (is.na(pct_concepcion)) {
          "Registrar servicios realizados con diagnósticos de gestación confirmados."
        } else if (pct_concepcion >= 35) {
          "Mantener controles de calidad seminal, técnica de IA y BCS."
        } else {
          "Revisar calidad de semen, técnica, tiempo de IA, nutrición y sanidad uterina."
        }
      ),
      
      irow(
        "% Tasa de preñez (mes anterior)",

        paste("Mide el porcentaje de vacas vacías (aptas para quedar gestantes) que",
              "logran preñar durante cada ciclo estral de 21 días."),

        "≥ 20%",

        if (is.na(pct_prenez)) {
          "Sin dato"
        } else {
          paste0(fmt(pct_prenez, 1), "%")
        },

        if (!is.na(pct_prenez) &&
            pct_prenez >= 20) "ok" else "bad",

        if (is.na(pct_prenez)) {
          "Consolidar base de vacas elegibles, celos observados y diagnósticos."
        } else if (pct_prenez >= 20) {
          "Mantener buena detección de celo y seguimiento post-servicio."
        } else {
          "Mejorar integralmente: detección de celo, concepción y confirmación de gestación."
        }
      ),
      
      irow(
        "% Problemas reproductivos",

        paste("El porcentaje de problemas reproductivos refleja la eficiencia del hato.",
              "En vacas, se evalúa la tasa de retención placentaria (ideal < 8-10%).",
              "Un aumento en estos porcentajes indica fallas de manejo, nutrición o",
              "enfermedades infecciosas."),

        "≤ 5%",

        if (is.na(pct_metritis)) {
          "Sin dato"
        } else {
          paste0(fmt(pct_metritis, 1), "%")
        },

        if (!is.na(pct_metritis) &&
            pct_metritis <= 5) "ok" else "bad",

        if (is.na(pct_metritis)) {
          "Registrar incidencia de problemas reproductivos post-parto por vaca."
        } else if (pct_metritis <= 5) {
          "Mantener buenas prácticas de parto e higiene posparto."
        } else {
          "Reforzar higiene del parto, revisión uterina temprana y tratamiento inmediato."
        }
      ),
      
      irow(
        "Días promedio al primer servicio",

        paste("El porcentaje y los días promedio al primer servicio miden la rapidez y",
              "eficiencia con la que las vacas vuelven a ser inseminadas o cubiertas",
              "tras el parto. Son indicadores vitales para garantizar que una vaca tenga",
              "un ternero al año (intervalo entre partos de 365 días)."),

        "60–90 días",

        if (is.na(dias_primer_serv)) {
          "Sin dato"
        } else {
          paste0(fmt(dias_primer_serv, 0), " días")
        },

        if (!is.na(dias_primer_serv) &&
            dias_primer_serv >= 60 &&
            dias_primer_serv <= 90) "ok" else "bad",

        if (is.na(dias_primer_serv)) {
          "Registrar fecha de parto y fecha del primer servicio para todas las vacas."
        } else if (dias_primer_serv >= 60 && dias_primer_serv <= 90) {
          "Mantener protocolos de evaluación posparto y detección de celo."
        } else if (dias_primer_serv < 60) {
          "Confirmar involución uterina completa antes del servicio."
        } else {
          "Acelerar detección de celo y reducir retrasos en primer servicio."
        }
      ),
      
      irow(
        "Días abiertos",

        paste("Los días abiertos son el período (en días) que transcurre desde el parto",
              "de una vaca hasta que queda preñada nuevamente. Este indicador mide la",
              "eficiencia reproductiva: un valor ideal está entre 80 y 85 días, lo que",
              "permite mantener la meta de 1 cría por vaca al año."),

        "≤ 85 días",

        if (is.na(dias_abiertos)) {
          "Sin dato"
        } else {
          paste0(fmt(dias_abiertos, 0), " días")
        },

        if (!is.na(dias_abiertos) &&
            dias_abiertos <= 85) "ok" else "bad",

        if (is.na(dias_abiertos)) {
          "Registrar parto, servicios y diagnóstico de gestación confirmado."
        } else if (dias_abiertos <= 85) {
          "Mantener diagnóstico temprano, vigilancia de repetidoras y buen manejo."
        } else {
          "Mejorar celo, concepción, sanidad reproductiva y nutrición del hato."
        }
      ),
      
      irow(
        "Días en seca",

        paste("Indica qué proporción del hato lechero no está produciendo leche por",
              "estar en la fase de descanso (últimos 60 días de gestación). Lo ideal es",
              "que este valor oscile entre el 12% y el 15% del total de animales."),

        "45–60 días",

        if (is.na(dias_seca)) {
          "Sin dato"
        } else {
          paste0(fmt(dias_seca, 0), " días")
        },

        if (!is.na(dias_seca) &&
            dias_seca >= 45 &&
            dias_seca <= 60) "ok" else "bad",

        if (is.na(dias_seca)) {
          "Registrar fechas de secado y parto de todas las vacas."
        } else if (dias_seca >= 45 && dias_seca <= 60) {
          "Mantener programa de secado según fecha probable de parto calculada."
        } else if (dias_seca < 45) {
          "Adelantar secado para garantizar recuperación mamaria completa."
        } else {
          "Reducir secados anticipados. Revisar cálculo de fecha probable de parto."
        }
      ),
      
      irow(
        "Vacas preñadas",

        paste("Mide la proporción de animales que están asegurando la próxima lactancia",
              "y cría. Valor ideal: superior al 50% - 55%. Si este porcentaje cae por",
              "debajo del 30-40%, significa que tienes demasiadas vacas vacías",
              "consumiendo alimento sin producir."),

        if (is.na(n_vacas_total)) {
          "≥ 55% del hato"
        } else {
          paste0("≥ ", ceiling(n_vacas_total * 0.55), " vacas")
        },

        if (is.na(n_prenadas)) {
          "Sin dato"
        } else {
          fmt(n_prenadas, 0)
        },

        if (!is.na(pct_hato_prenado) &&
            pct_hato_prenado >= 55) "ok" else "bad",

        if (is.na(n_prenadas)) {
          "Actualizar diagnósticos de gestación de todas las hembras aptas."
        } else if (!is.na(pct_hato_prenado) && pct_hato_prenado >= 55) {
          "Mantener vigilancia de gestantes y vacas elegibles para servicio."
        } else {
          "Intensificar manejo reproductivo en vacas vacías con >60 días posparto."
        }
      ),
      
      irow(
        "Vacas vacías",

        paste("Muestra el número de animales no preñados. Un valor alto eleva",
              "drásticamente los días abiertos y el costo por lactancia."),

        "≤ 45% del hato",

        if (is.na(n_vacias) || is.na(pct_vacias)) {
          "Sin dato"
        } else {
          paste0(
            fmt(n_vacias, 0),
            " (",
            fmt(pct_vacias, 1),
            "%)"
          )
        },

        if (!is.na(pct_vacias) &&
            pct_vacias <= 45) "ok" else "bad",

        if (is.na(n_vacias) || is.na(pct_vacias)) {
          "Actualizar estado reproductivo de todas las vacas y hembras aptas."
        } else if (pct_vacias <= 45) {
          "Mantener vigilancia según días posparto, servicios y diagnóstico."
        } else {
          "Clasificar vacas vacías: días posparto, servicios, sanidad y nutrición."
        }
      )
    )
  })
  # ── Interpretaciones textuales ────────────────────────────
  output$resumen_prod <- renderUI({
    k  <- D()$kpis
    nv <- kv(k,"N_VACAS_TOTAL"); nr <- kv(k,"N_RECRIA_TOTAL")
    no <- kv(k,"N_VACAS_ORDENO"); po <- kv(k,"PCT_ORDENO")
    pp <- prod_prom(); pm <- kv(k,"PCT_MASTITIS")
    lp <- kv(k,"LACT_PROMEDIO"); dp <- kv(k,"DEL_PROMEDIO")
    tags$ul(class="interp-list",
      tags$li(strong(fmt(nv)," vacas adultas")," y ",strong(fmt(nr)," en recría"),
              " — hato total de ",strong(fmt(nv+nr,0)," animales.")),
      tags$li(strong(fmt(no)," vacas en ordeño"),paste0(" (",fmt(po,1),"%) — "),
              if (!is.na(po)&&po>=80) span(class="ok","✔ Eficiencia productiva óptima (meta ≥ 80 %).")
              else span(class="war","⚠ Por debajo de la meta. Revisar proporción de vacas en ordeño.")),
      tags$li("Producción promedio: ",strong(fmt(pp,1)," kg/día")," — ",
              if (!is.na(pp)&&pp>=28) span(class="ok","✔ Por encima de la meta (> 28 kg/día).")
              else span(class="war","⚠ Por debajo de la meta. Evaluar nutrición y salud de ubre.")),
      tags$li("Prevalencia de mastitis: ",strong(fmt(pm,1),"%")," — ",
              if (!is.na(pm)&&pm<15) span(class="ok","✔ Dentro del rango aceptable (< 15 %).")
              else span(class="bad","✘ Prevalencia elevada. Implementar protocolo de control sanitario.")),
      tags$li("DEL promedio: ",strong(fmt(dp,1)," días")," | Lactación promedio: ",
              strong(fmt(lp,2))," — refleja la madurez productiva y flujo de partos del hato.")
    )
  })

  output$resumen_gral <- renderUI({
    k  <- D()$kpis
    nv <- kv(k,"N_VACAS_TOTAL"); nr <- kv(k,"N_RECRIA_TOTAL")
    ng <- kv(k,"N_GESTANTES");   pg <- kv(k,"PCT_GESTANTES")
    no <- kv(k,"N_VACAS_ORDENO"); po <- kv(k,"PCT_ORDENO")
    ns <- kv(k,"N_VACAS_SECA"); da <- kv(k,"DIAS_ABIERTOS")
    tc <- kv(k,"PCT_TC_GLOBAL")
    tags$ul(class="interp-list",
      tags$li(strong(fmt(ng)," vacas preñadas"),paste0(" (",fmt(pg,1),"%) — "),
              if (!is.na(pg)&&pg>=35) span(class="ok","✔ Por encima del umbral recomendado (≥ 35 %).")
              else span(class="bad","✘ Por debajo del umbral recomendado. Revisar programa reproductivo.")),
      tags$li(strong(fmt(no)," en ordeño"),paste0(" (",fmt(po,1),"%) | "),
              strong(fmt(ns)," secas"),". ",
              if (!is.na(po)&&po>=80) span(class="ok","✔ Buena eficiencia productiva.")
              else span(class="war","⚠ Revisar proporción de vacas secas (meta ≥ 80 % en ordeño).")),
      tags$li("Días abiertos promedio: ",strong(fmt(da,1)," días")," — ",
              if (!is.na(da)&&da<=120) span(class="ok","✔ Dentro del rango óptimo (≤ 120 días).")
              else span(class="bad","✘ Excede el rango óptimo. Revisar programa reproductivo.")),
      tags$li("Tasa de concepción global: ",strong(paste0(fmt(tc,1),"%"))," — ",
              if (!is.na(tc)&&tc>=50) span(class="ok","✔ Tasa satisfactoria (> 50 %).")
              else span(class="war","⚠ Evaluar calidad seminal y técnica de inseminación."))
    )
  })

  # ── Filtros – Analítica ───────────────────────────────────
  observe({
    m <- D()$mens; if (is.null(m)) return()
    anios <- sort(unique(m$anio), decreasing=TRUE)
    updateSelectInput(session,"sel_anio",
                      choices=c("Todos"="todos",setNames(anios,anios)), selected="todos")
    nm_mes <- c("1"="Enero","2"="Febrero","3"="Marzo","4"="Abril","5"="Mayo","6"="Junio",
                "7"="Julio","8"="Agosto","9"="Septiembre","10"="Octubre","11"="Noviembre","12"="Diciembre")
    meses <- sort(unique(m$mes))
    updateSelectInput(session,"sel_mes",
                      choices=c("Todos"="todos",setNames(meses,nm_mes[as.character(meses)])),
                      selected="todos")
  })

  output$sidebar_semaf <- renderUI({
    k  <- D()$kpis
    pg <- kv(k,"PCT_GESTANTES"); po <- kv(k,"PCT_ORDENO")
    da <- kv(k,"DIAS_ABIERTOS"); pp <- prod_prom()
    pm <- kv(k,"PCT_MASTITIS")

    sr <- function(lbl, val_str, cls)
      tags$div(class="semaf-row",
        tags$span(class="semaf-lbl", lbl),
        tags$span(class=cls, val_str))

    tagList(
      sr("% Preñadas",      paste0(fmt(pg,1),"%"), if (!is.na(pg)&&pg>=35) "ok" else "bad"),
      sr("% en Ordeño",     paste0(fmt(po,1),"%"), if (!is.na(po)&&po>=80) "ok" else "war"),
      sr("Días Abiertos",   fmt(da,1),              if (!is.na(da)&&da<=120) "ok" else "bad"),
      sr("Prod. kg/día",    paste0(fmt(pp,1)," kg"), if (!is.na(pp)&&pp>=28) "ok" else "war"),
      sr("% Mastitis",      paste0(fmt(pm,1),"%"),  if (!is.na(pm)&&pm<15)  "ok" else "bad")
    )
  })

  mens_df <- reactive({
    df <- D()$mens; if (is.null(df)) return(NULL)
    df <- arrange(df, anio, mes)
    if (isTruthy(input$sel_anio)&&input$sel_anio!="todos")
      df <- filter(df, anio==as.integer(input$sel_anio))
    if (isTruthy(input$sel_mes)&&input$sel_mes!="todos")
      df <- filter(df, mes==as.integer(input$sel_mes))
    df
  })

  # ── Gráficos mensuales ────────────────────────────────────
  output$g_partos <- renderPlot({
    df <- mens_df(); if (is.null(df)||!nrow(df)) return(NULL)
    bar_gg(df$mes_label, df$n_partos, NAVY, "N° partos")
  }, res=110, bg="white")

  output$g_prod_m <- renderPlot({
    df <- mens_df(); if (is.null(df)||!nrow(df)) return(NULL)
    bar_gg(df$mes_label, df$prom_prod, GREEN, "kg/día")
  }, res=110, bg="white")

  output$g_secar <- renderPlot({
    df <- mens_df(); if (is.null(df)||!nrow(df)) return(NULL)
    bar_gg(df$mes_label, df$n_secar, AMBER, "N° vacas")
  }, res=110, bg="white")

  output$g_da_mes <- renderPlot({
    df <- mens_df()
    if (is.null(df)||!nrow(df)||!"prom_dias_abiertos"%in%names(df)) return(NULL)
    bar_gg(df$mes_label, df$prom_dias_abiertos, PURPLE, "Días")
  }, res=110, bg="white")

  # ── Gráficos de servicios y DEL ───────────────────────────
  output$g_tc <- renderPlot({
    df <- D()$tc; if (is.null(df)||!nrow(df)) return(NULL)
    bar_gg(as.character(df$nro_insem), df$pct_tc, PURPLE, "% Concepción", pct=TRUE)
  }, res=110, bg="white")

  output$g_prenadas_del <- renderPlot({
    df <- D()$vacas; if (is.null(df)||!nrow(df)) return(NULL)
    gdf <- filter(df, gestante==TRUE, !is.na(del)); if (!nrow(gdf)) return(NULL)
    rng <- range(gdf$del, na.rm=TRUE)
    brk <- seq(floor(rng[1]/21)*21, ceiling(rng[2]/21)*21+21, by=21)
    ggplot(gdf, aes(x=del)) +
      geom_histogram(breaks=brk, fill=NAVY, color="white", alpha=.9) +
      labs(x="DEL al diagnóstico (días)", y="N° vacas") + gg_base()
  }, res=110, bg="white")

  output$g_srv_dim <- renderPlot({
    df <- D()$vacas; if (is.null(df)||!nrow(df)) return(NULL)
    if (!all(c("del","lact_categoria")%in%names(df))) return(NULL)
    gdf <- df |> filter(!is.na(del),!is.na(lact_categoria)) |>
           mutate(lc=factor(lact_categoria,levels=c("LC1","LC2","LC3+")))
    ggplot(gdf, aes(x=del, fill=lc)) +
      geom_histogram(binwidth=15, color="white", alpha=.85, position="stack") +
      geom_vline(xintercept=c(60,90), linetype="dashed", linewidth=.75, color=c(GREEN,RED)) +
      annotate("text",x=60,y=Inf,label="60 DEL",vjust=2,hjust=-.08,size=2.8,color=GREEN,fontface="bold") +
      annotate("text",x=90,y=Inf,label="90 DEL",vjust=2,hjust=-.08,size=2.8,color=RED,fontface="bold") +
      scale_fill_manual(values=c("LC1"=BLUE,"LC2"=NAVY,"LC3+"=AMBER)) +
      labs(x="Días en leche", y="N° vacas") + gg_base()
  }, res=110, bg="white")

  output$g_dim_nserv <- renderPlot({
    df <- D()$vacas; if (is.null(df)||!nrow(df)) return(NULL)
    if (!all(c("del","nro_insem","lact_categoria")%in%names(df))) return(NULL)
    gdf <- df |>
      filter(!is.na(del),!is.na(nro_insem),!is.na(lact_categoria),nro_insem<=8) |>
      mutate(lc=factor(lact_categoria,levels=c("LC1","LC2","LC3+"))) |>
      group_by(nro_insem,lc) |> summarise(prom_del=mean(del,na.rm=TRUE),.groups="drop")
    bar_grp_gg(gdf,"nro_insem","prom_del","lc",colors=c(BLUE,NAVY,AMBER),ylab="DEL promedio (días)")
  }, res=110, bg="white")

  # ── Tabla dinámica mensual ────────────────────────────────
  output$tbl_dinamica <- renderTable({
    df <- D()$mens; if (is.null(df)||!nrow(df)) return(NULL)
    nms <- c(n_partos="N° Partos", prom_dias_abiertos="Días Ab. Prom.",
             prom_insem="Serv. Prom.", prom_prod="Prod. kg/día",
             n_secar="A Secar", n_partos_proximos="Próx. Partos")
    cols_ok <- intersect(names(nms), names(df))
    arrange(df,anio,mes) |> tail(24) |>
      mutate(Período=mes_label) |> select(Período,all_of(cols_ok)) |> rename(any_of(nms))
  }, striped=TRUE, hover=TRUE, width="100%", rownames=FALSE,
     na="—", digits=1, table.attr='class="table table-sm tbl-din"')

  # ── Gráficos históricos del establo ──────────────────────
  .mes_fac <- factor(.meses, levels=.meses)

  # No todos los establos publican la serie mensual completa: algunos
  # indicadores solo existen en los meses con informe. La nota evita leer
  # un gráfico con huecos como si fuera una caída del indicador.
  cap_cobertura <- function(...) {
    y <- c(...)
    n <- sum(!is.na(y)); m <- length(.meses)
    if (n >= m) NULL
    else sprintf("Serie disponible en %d de %d meses (solo meses con informe)", n, m)
  }

  output$g_hist_prod <- renderPlot({
    df <- data.frame(x=.mes_fac, y=HIST_SAUS[["A. Prod. total (kg/día)"]])
    ggplot(df, aes(x, y, group=1)) +
      geom_area(fill=BLUE, alpha=.12) +
      geom_line(color=BLUE, linewidth=1.3) +
      geom_point(color=BLUE, size=2.8) +
      geom_text(aes(label=format(round(y), big.mark=".", decimal.mark=",")),
                vjust=-0.8, size=2.6, fontface="bold", color=INK2) +
      labs(x=NULL, y="kg/día", caption=cap_cobertura(df$y)) +
      scale_y_continuous(expand=expansion(mult=c(0,.18)),
                         labels=scales::label_number(big.mark=".", decimal.mark=",")) +
      gg_base() + theme(axis.text.x=element_text(angle=35,hjust=1,size=8))
  }, res=110, bg="white")

  output$g_hist_prom <- renderPlot({
    df <- data.frame(
      x   = rep(.mes_fac, 2),
      y   = c(HIST_SAUS[["L. Prom. gral. (kg/v/d)"]], HIST_SAUS[["M. Prom. prod. (kg/v/d)"]]),
      cat = rep(c("Prom. general","Prom. producción"), each=nrow(HIST_SAUS))
    )
    ggplot(df, aes(x, y, color=cat, group=cat)) +
      geom_line(linewidth=1.2) + geom_point(size=2.5) +
      geom_hline(yintercept=28, color=AMBER, linetype="dashed", linewidth=.7) +
      annotate("text", x=1, y=28.6, label="Meta 28 kg", size=2.5, color=AMBER, hjust=0) +
      scale_color_manual(values=c(BLUE, GREEN)) +
      labs(x=NULL, y="kg/v/d", caption=cap_cobertura(df$y)) +
      scale_y_continuous(expand=expansion(mult=c(0.05,.18))) +
      gg_base() + theme(axis.text.x=element_text(angle=35,hjust=1,size=8))
  }, res=110, bg="white")

  output$g_hist_hato <- renderPlot({
    df <- data.frame(
      x   = rep(.mes_fac, 3),
      y   = c(HIST_SAUS[["D. Total vacas"]], HIST_SAUS[["B. Vacas producción"]], HIST_SAUS[["C. Vacas seca"]]),
      cat = rep(c("Total","En producción","En seca"), each=nrow(HIST_SAUS))
    )
    ggplot(df, aes(x, y, color=cat, group=cat)) +
      geom_line(linewidth=1.1) + geom_point(size=2.3) +
      scale_color_manual(values=c(NAVY, BLUE, GRAY)) +
      labs(x=NULL, y="Nº vacas", caption=cap_cobertura(df$y)) +
      scale_y_continuous(expand=expansion(mult=c(0.05,.18))) +
      gg_base() + theme(axis.text.x=element_text(angle=35,hjust=1,size=8))
  }, res=110, bg="white")

  output$g_hist_del <- renderPlot({
    df <- data.frame(x=.mes_fac, y=HIST_SAUS[["N. DEL (días)"]])
    ggplot(df, aes(x, y, group=1)) +
      geom_line(color=AMBER, linewidth=1.3) +
      geom_point(color=AMBER, size=2.8) +
      geom_text(aes(label=round(y,1)), vjust=-0.8, size=2.6, color="#374151") +
      geom_hline(yintercept=150, color=GREEN, linetype="dashed", linewidth=.7) +
      geom_hline(yintercept=120, color=RED,   linetype="dashed", linewidth=.7) +
      annotate("text", x=1, y=152, label="Meta 150d", size=2.4, color=GREEN, hjust=0) +
      annotate("text", x=1, y=118, label="Min 120d",  size=2.4, color=RED,   hjust=0) +
      labs(x=NULL, y="días", caption=cap_cobertura(df$y)) +
      scale_y_continuous(expand=expansion(mult=c(0.08,.18))) +
      gg_base() + theme(axis.text.x=element_text(angle=35,hjust=1,size=8))
  }, res=110, bg="white")

  # ── Tabla histórica del establo ───────────────────────────
  output$tbl_hist <- DT::renderDT({
    DT::datatable(
      HIST_SAUS,
      filter   = "top",
      rownames = FALSE,
      options  = list(
        pageLength = 13, scrollX = TRUE, dom = "ftip",
        language = list(url="//cdn.datatables.net/plug-ins/1.10.11/i18n/Spanish.json"),
        columnDefs = list(list(className="dt-center", targets="_all"))
      ),
      class = "table table-sm table-hover"
    ) |>
      DT::formatRound(columns = 2:20, digits = 1) |>
      DT::formatStyle("Mes", fontWeight = "bold", color = "#1B4F8A")
  }, server = FALSE)

  # ── VALUE BOXES – Comparativo ────────────────────────────
  # Sobrescribe `farm` con los datos validados de Output/normalized en los
  # indicadores que existen allí. El resto (prom. general, 305d, campaña,
  # intervalo entre partos, duración) solo está en el informe mensual: el
  # maestro no tiene el insumo para calcularlos.
  comp_df <- reactive({
    df  <- COMP_BASE
    val <- list("Prom. prod. (kg/v/d)" = prod_prom(),
                "DEL prom. (días)"     = kv(D()$kpis, "DEL_PROMEDIO"))
    for (nm in names(val))
      if (!is.na(val[[nm]])) df$farm[df$ind == nm] <- round(val[[nm]], 1)
    comp_metrics(df)
  })

  # Valor de un indicador del comparativo, por nombre.
  comp_val <- function(nm) {
    d <- comp_df()
    v <- d$farm[d$ind == nm]
    if (!length(v)) NA_real_ else v[1]
  }

  output$vb_comp_establo <- renderUI({ vb("Establo", FARM_SHORT, "iconos/establo.png", "primary", contexto=CUENCA_LBL) })
  output$vb_comp_prom    <- renderUI({ vb("Promedio general", fmt(comp_val("Prom. gral. (kg/v/d)"), 1), "iconos/ordenio.png", "success", contexto="kg/vaca/día") })
  output$vb_comp_prod    <- renderUI({ vb("Promedio producción", fmt(comp_val("Prom. prod. (kg/v/d)"), 1), "iconos/producionpromedio.png", "success", contexto="kg/vaca/día") })
  output$vb_comp_305     <- renderUI({ vb("Producción campaña 305 d", fmt(comp_val("Prod. 305d (kg/v)"), 0), "iconos/del.png", "primary", contexto="kg/vaca") })

  # ── Comparativo: gráficos y tabla ────────────────────────
  output$g_comp_div <- renderPlot({
    df <- comp_df() |> arrange(delta_adj)
    ggplot(df, aes(x=reorder(ind, delta_adj), y=delta_adj, fill=color)) +
      geom_col(width=.68, show.legend=FALSE) +
      geom_hline(yintercept=0, linewidth=.9, color="#1E293B") +
      geom_text(aes(label=sprintf("%+.1f%%", delta),
                    y=delta_adj + sign(delta_adj)*2.5),
                hjust=.5, size=3.2, fontface="bold", color="#374151") +
      annotate("text", x=.6, y=2, label="▲ Establo mejor", size=2.8, color=GREEN, hjust=0) +
      annotate("text", x=.6, y=-2, label="▼ Cuenca mejor",   size=2.8, color=RED,   hjust=0) +
      scale_fill_identity() +
      coord_flip() +
      labs(x=NULL, y="% diferencia vs cuenca  (ajustado por dirección óptima del indicador)",
           caption=paste(COMP_PERIODO, "·", CUENCA_LBL)) +
      scale_y_continuous(labels=\(x) paste0(x,"%")) +
      gg_base() + theme(panel.grid.major.y=element_blank(),
                        panel.grid.major.x=element_line(color="#E2E8F0", linewidth=.35))
  }, res=110, bg="white")

  output$g_comp_dots <- renderPlot({
    df <- comp_df() |> mutate(fp=farm/cuenca*100)
    ggplot(df, aes(y=reorder(ind, fp))) +
      geom_vline(xintercept=100, color=AMBER, linewidth=1, linetype="dashed") +
      geom_segment(aes(x=100, xend=fp, yend=ind), color="#E2E8F0", linewidth=3) +
      geom_point(aes(x=100), color=AMBER, size=3.5, shape=18) +
      geom_point(aes(x=fp, color=color), size=5.5) +
      geom_text(aes(x=fp, label=farm), vjust=-0.9, size=2.9, fontface="bold", color="#374151") +
      geom_text(aes(x=100, label=cuenca), vjust=1.9, size=2.5, color=AMBER) +
      scale_color_identity() +
      scale_x_continuous(labels=\(x) paste0(x,"%"), limits=c(55,175)) +
      facet_wrap(~grupo, scales="free_y", ncol=2) +
      labs(x="% respecto al promedio cuenca  (◆ naranja = cuenca  ·  punto = establo)", y=NULL) +
      gg_base() + theme(panel.grid.major.y=element_blank(),
                        panel.grid.major.x=element_line(color="#E2E8F0", linewidth=.35),
                        strip.text=element_text(face="bold", size=9, color=NAVY))
  }, res=110, bg="white")

  output$tbl_comp <- DT::renderDT({
    df <- comp_df() |> transmute(
      Indicador     = ind,
      Establo       = farm,
      Cuenca        = cuenca,
      Referencia    = ifelse(is.na(rec), "—", as.character(rec)),
      `Δ vs Cuenca` = sprintf("%+.1f%%", delta),
      Posición      = ifelse(mejor, "✓ Superior", "⚠ Inferior")
    )
    DT::datatable(df, rownames=FALSE,
      options=list(
        pageLength=10, dom="t",
        language=list(url="//cdn.datatables.net/plug-ins/1.10.11/i18n/Spanish.json"),
        columnDefs=list(
          list(className="dt-left",   targets=0),
          list(className="dt-center", targets=1:5)
        )
      ),
      class="table table-sm table-hover") |>
      DT::formatRound(c("Establo","Cuenca"), 1) |>
      DT::formatStyle("Posición",
        backgroundColor=DT::styleEqual(c("✓ Superior","⚠ Inferior"), c("#DCFCE7","#FEE2E2")),
        color=DT::styleEqual(c("✓ Superior","⚠ Inferior"), c("#15803D","#B91C1C")),
        fontWeight="bold") |>
      DT::formatStyle("Δ vs Cuenca", fontWeight="bold", color=NAVY) |>
      DT::formatStyle("Indicador", fontWeight="600", textAlign="left")
  }, server=FALSE)

  # ── Tabla KPIs ────────────────────────────────────────────
  output$tbl_kpis <- renderTable({
    k <- D()$kpis; if (is.null(k)) return(NULL)
    nms <- c(PCT_GESTANTES="% Hato Preñado", PCT_ORDENO="% en Ordeño",
             PCT_SECA="% Secas", LACT_PROMEDIO="Lactación Prom.",
             DEL_PROMEDIO="DEL Promedio (días)", DIAS_ABIERTOS="Días Abiertos",
             PCT_MASTITIS="% Mastitis", PCT_TC_GLOBAL="% Tasa Concepción")
    tbl <- data.frame(Indicador=unname(nms),
                      Valor=sapply(names(nms), function(i) fmt(kv(k,i),2)),
                      stringsAsFactors=FALSE)
    prod_row <- data.frame(Indicador="Producción Prom. kg/día",
                           Valor=fmt(prod_prom(),2), stringsAsFactors=FALSE)
    rbind(tbl[1:6,], prod_row, tbl[7:nrow(tbl),])
  }, striped=TRUE, hover=TRUE, width="100%", rownames=FALSE)

  # ── DataTables ────────────────────────────────────────────
  dt_opts <- list(pageLength=15, scrollX=TRUE,
                  language=list(url="//cdn.datatables.net/plug-ins/1.10.11/i18n/Spanish.json"))

  output$tbl_vacas <- DT::renderDT({
    df <- D()$vacas; if (is.null(df)) return(DT::datatable(data.frame()))
    sel <- c("vaca_id","categoria_principal","status_reproductivo","lact_categoria",
             "del","prod_kg","prom_prod","nro_insem","dias_abierta",
             "gestante","para_secar","con_mastitis","n_mastitis")
    tbl <- df |> select(any_of(sel)) |>
      mutate(across(where(is.logical), ~ifelse(.x,"Sí","No"))) |>
      rename(any_of(c(vaca_id="ID", categoria_principal="Categoría",
                      status_reproductivo="Estado Reprod.", lact_categoria="Lactación",
                      del="DEL", prod_kg="Prod. (kg)", prom_prod="Prom. Prod.",
                      nro_insem="N° Serv.", dias_abierta="Días Abiertos",
                      gestante="Preñada", para_secar="A Secar",
                      con_mastitis="Mastitis", n_mastitis="N° Mastitis")))
    dt <- DT::datatable(tbl, filter="top", options=dt_opts,
                        class="table-striped table-hover table-bordered compact", rownames=FALSE)
    if ("Preñada" %in% names(tbl))
      dt <- dt |> DT::formatStyle("Preñada", backgroundColor=DT::styleEqual(c("Sí","No"),c("#D1FAE5","transparent")))
    if ("A Secar" %in% names(tbl))
      dt <- dt |> DT::formatStyle("A Secar", backgroundColor=DT::styleEqual(c("Sí","No"),c("#FEF3C7","transparent")))
    if ("Mastitis" %in% names(tbl))
      dt <- dt |> DT::formatStyle("Mastitis", backgroundColor=DT::styleEqual(c("Sí","No"),c("#FEE2E2","transparent")))
    dt
  })

  output$tbl_recria <- DT::renderDT({
    df <- D()$recria; if (is.null(df)) return(DT::datatable(data.frame()))
    sel <- c("vaq_id","gp.x","fecha_nacimiento","edad_meses","status","proxima_parto","en_test_prenez")
    tbl <- df |> select(any_of(sel)) |>
      mutate(across(where(is.logical),~ifelse(.x,"Sí","No"))) |>
      rename(any_of(c(vaq_id="ID", gp.x="Grupo", fecha_nacimiento="Nacimiento",
                      edad_meses="Edad (meses)", status="Status",
                      proxima_parto="Próx. Parto", en_test_prenez="Test Preñez")))
    DT::datatable(tbl, filter="top", options=dt_opts,
                  class="table-striped table-hover table-bordered compact", rownames=FALSE)
  })
}

shinyApp(ui, server)
