# ============================================================
# pipeline/utils.R — Utilidades compartidas
# ============================================================

suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(tidyr); library(readr)
})

log_info <- function(fmt, ...) cat(sprintf(paste0("  ", fmt, "\n"), ...))
log_step <- function(fmt, ...) cat(sprintf(paste0("== ", fmt, "\n"), ...))

# Normaliza un nombre de archivo para el emparejamiento: mayúsculas, sin
# acentos y sin extensión, de modo que un solo patrón sirva para cualquier
# establo y mes ("VACAS SECAS - Sausalito Julio 2026", "VACAS SECAS - LA
# ESTRELLA -").
norm_name <- function(x) {
  x <- sub("\\.xlsx?$", "", basename(x), ignore.case = TRUE)
  # macOS entrega los nombres en forma descompuesta (NFD): la "Ñ" llega como
  # N + tilde combinante. Se quitan las marcas combinantes y luego se mapean
  # los caracteres precompuestos, de modo que el patrón funcione en cualquier
  # sistema de archivos.
  x <- gsub("[̀-ͯ]", "", x, perl = TRUE)
  x <- chartr("ÁÀÄÂÉÈËÊÍÌÏÎÓÒÖÔÚÙÜÛÑÇáàäâéèëêíìïîóòöôúùüûñç",
              "AAAAEEEEIIIIOOOOUUUUNCaaaaeeeeiiiioooouuuunc", x)
  toupper(x)
}

# Localiza los archivos de la carpeta de datos que coinciden con un patrón.
# Devuelve una ruta (o NA); con multiple = TRUE devuelve todas las coincidencias.
find_file <- function(dir, patron, requerido = FALSE, alias = "", multiple = FALSE) {
  todos <- list.files(dir, pattern = "\\.xlsx?$", full.names = TRUE)
  todos <- todos[!startsWith(basename(todos), "~$")]   # temporales de Excel
  hits  <- todos[grepl(patron, norm_name(todos))]
  if (!length(hits)) {
    msg <- sprintf("Archivo no encontrado (%s): patrón '%s' en %s", alias, patron, dir)
    if (requerido) stop(msg, call. = FALSE)
    warning(msg, call. = FALSE)
    return(if (multiple) character(0) else NA_character_)
  }
  hits <- sort(hits)
  if (multiple) return(hits)
  if (length(hits) > 1)
    warning(sprintf("Varios archivos coinciden con '%s'; se usa: %s",
                    patron, basename(hits[1])), call. = FALSE)
  hits[1]
}

# Lee una hoja completa sin cabeceras (los reportes DairyPlan tienen
# cabeceras multilínea corruptas: los datos se mapean por posición)
read_sheet_raw <- function(path, sheet = 1) {
  as.data.frame(suppressMessages(
    read_excel(path, sheet = sheet, col_names = FALSE,
               col_types = "text", .name_repair = "minimal")
  ), stringsAsFactors = FALSE)
}

num <- function(x) suppressWarnings(as.numeric(x))
int <- function(x) suppressWarnings(as.integer(round(num(x))))

# Una fila es de datos si col1 es un ID entero de animal (≥ 100).
# Descarta cabeceras, subtotales ("T  228") y filas de promedios (0.87).
is_id <- function(x) {
  n <- num(x)
  !is.na(n) & n == round(n) & n >= 100
}

# Fecha desde número de serie Excel (origen 1899-12-30)
serial_date <- function(x) {
  n <- num(x)
  out <- as.Date(rep(NA_real_, length(n)), origin = "1970-01-01")
  ok <- !is.na(n) & n > 20000 & n < 80000   # ~1954 a ~2119
  out[ok] <- as.Date(round(n[ok]), origin = "1899-12-30")
  out
}

# Fecha desde texto ddmmyy del maestro SOPL ("020626" → 2026-06-02)
ddmmyy_date <- function(x) {
  x <- trimws(as.character(x))
  x[!grepl("^\\d{6}$", x)] <- NA
  as.Date(x, format = "%d%m%y")
}

# Moda de un vector de fechas (para autodetectar la fecha de referencia)
fecha_moda <- function(fechas) {
  fechas <- fechas[!is.na(fechas)]
  if (!length(fechas)) return(as.Date(NA))
  tb <- sort(table(fechas), decreasing = TRUE)
  as.Date(names(tb)[1])
}

# Etiqueta de mes en español, estilo del informe SOPL ("Jul-26")
MESES_ES <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun",
              "Jul", "Ago", "Set", "Oct", "Nov", "Dic")
mes_label_es <- function(fecha) {
  ifelse(is.na(fecha), NA_character_,
         paste0(MESES_ES[as.integer(format(fecha, "%m"))], "-", format(fecha, "%y")))
}
ym_of <- function(fecha) format(fecha, "%Y-%m")

# Media que devuelve NA (no NaN) con vector vacío
media <- function(x) { x <- x[!is.na(x)]; if (!length(x)) NA_real_ else mean(x) }
