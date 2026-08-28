# ============================================================
# pipeline/run.R — Orquestador del pipeline Reprovisión V5
#
# Uso (desde la carpeta software/):
#   Rscript pipeline/run.R
# Con otra carpeta de datos:
#   REPRO_DATA_DIR="/ruta/a/Datos" Rscript pipeline/run.R
#
# Lee la carpeta Datos (Maestro.xlsx + reportes DairyPlan) y escribe
# las tablas normalizadas que consume app.R en Output/normalized/.
# ============================================================

# Ejecutable desde cualquier directorio: ancla el wd a software/
local({
  args <- commandArgs(trailingOnly = FALSE)
  farg <- grep("^--file=", args, value = TRUE)
  if (length(farg)) {
    setwd(dirname(dirname(normalizePath(sub("^--file=", "", farg[1])))))
  }
})
if (!file.exists("app.R"))
  stop("Ejecute desde la carpeta software/ (no se encontró app.R)", call. = FALSE)

source(file.path("pipeline", "utils.R"))
source(file.path("pipeline", "config.R"))
source(file.path("pipeline", "extract.R"))
source(file.path("pipeline", "transform.R"))
source(file.path("pipeline", "validate.R"))

cfg <- PIPE_CFG
t0  <- Sys.time()

log_step("Reprovisión V5 — pipeline de normalización")
log_info("Carpeta de datos : %s", normalizePath(cfg$data_dir, mustWork = FALSE))

# ---- 1. Localizar fuentes ----------------------------------
log_step("1/5 Localizando fuentes")
rutas <- lapply(names(cfg$archivos), function(nm) {
  a <- cfg$archivos[[nm]]
  find_file(cfg$data_dir, a$patron, a$requerido, nm)
})
names(rutas) <- names(cfg$archivos)
for (nm in names(rutas))
  log_info("%-12s %s", nm, ifelse(is.na(rutas[[nm]]), "— no disponible —",
                                  basename(rutas[[nm]])))

# ---- 2. Extraer --------------------------------------------
log_step("2/5 Extrayendo fuentes")
src <- list(
  maestro     = extract_maestro(rutas$maestro),
  historico   = extract_historico(rutas$maestro),
  informe     = extract_informe_resumen(rutas$maestro),
  prod2       = extract_prod2(rutas$prod2),
  prod1       = extract_prod1(rutas$prod1),
  secas       = extract_secas(rutas$secas),
  gestantes   = extract_gestantes(rutas$gestantes),
  inseminadas = extract_inseminadas(rutas$inseminadas),
  mastitis    = extract_mastitis(rutas$mastitis),
  registros   = extract_registros(rutas$registros),
  revisiones  = extract_revisiones(rutas$revisiones),
  acciones    = extract_acciones(rutas$acciones),
  vaquillas   = extract_vaquillas(rutas$vaquillas),
  vaq_test    = extract_vaq_test(rutas$vaq_test)
)
log_info("maestro %d vacas · ordeño %d · secas %d · gestantes %d · recría (registros) %d",
         nrow(src$maestro), nrow(src$prod2), nrow(src$secas),
         nrow(src$gestantes), sum(src$registros$categoria != "Vacas", na.rm = TRUE))

fecha_ref <- detectar_fecha_ref(src$inseminadas, src$vaq_test, cfg)
fin_datos <- detectar_fin_datos(src$inseminadas, src$mastitis, src$acciones, fecha_ref)
log_info("fecha de referencia DairyPlan: %s · último dato: %s",
         fecha_ref, fin_datos)

# ---- 3. Transformar ----------------------------------------
log_step("3/5 Construyendo tablas normalizadas")
out <- list()
out$vacas    <- build_vacas_maestro(src, fecha_ref, fin_datos, cfg)
out$recria   <- build_recria_maestro(src, out$vacas, fecha_ref, cfg)
out$kpis     <- build_kpis(out$vacas, out$recria, src, fecha_ref, fin_datos, cfg)
out$metricas <- build_metricas_mensuales(out$vacas, out$recria, src,
                                         src$historico, fecha_ref, cfg)
out$tc       <- build_tc_servicio(src)
out$calidad  <- build_calidad(src$historico)
out$comp     <- build_comparativo(src$informe, cfg)
out$hist     <- build_historico_sopl(src$informe, src$historico,
                                     file.path("pipeline", "data", "historico_seed.csv"))
log_info("vacas %d · recría %d · kpis %d · meses %d · calidad %d · histórico %d",
         nrow(out$vacas), nrow(out$recria), nrow(out$kpis),
         nrow(out$metricas), nrow(out$calidad), nrow(out$hist))

# ---- 4. Validar --------------------------------------------
log_step("4/5 Validando")
val <- validar_salidas(out, src, fecha_ref, fin_datos)
for (a in val$avisos)    log_info("AVISO  : %s", a)
for (p in val$problemas) log_info("ERROR  : %s", p)
if (length(val$problemas))
  stop("Validación fallida: no se escribieron salidas.", call. = FALSE)

# ---- 5. Escribir -------------------------------------------
log_step("5/5 Escribiendo salidas en %s", cfg$out_dir)
if (cfg$backup && dir.exists(cfg$out_dir) &&
    length(list.files(cfg$out_dir, pattern = "\\.csv$"))) {
  bkp <- paste0(cfg$out_dir, "_bkp_", format(Sys.time(), "%Y%m%d_%H%M"))
  dir.create(bkp, recursive = TRUE, showWarnings = FALSE)
  file.copy(list.files(cfg$out_dir, pattern = "\\.csv$", full.names = TRUE), bkp)
  log_info("respaldo previo en %s", bkp)
}
dir.create(cfg$out_dir, recursive = TRUE, showWarnings = FALSE)

escribir <- function(df, nombre) {
  write_csv(df, file.path(cfg$out_dir, nombre), na = "NA")
  log_info("✓ %-24s %d filas", nombre, nrow(df))
}
escribir(out$vacas,    "vacas_maestro.csv")
escribir(out$recria,   "recria_maestro.csv")
escribir(out$kpis,     "kpis_hato.csv")
escribir(out$metricas, "metricas_mensuales.csv")
escribir(out$tc,       "tc_por_servicio.csv")
escribir(out$calidad,  "calidad_leche.csv")
escribir(out$comp,     "comparativo.csv")
escribir(out$hist,     "historico_sopl.csv")

meta <- tibble(
  clave = c("fecha_referencia", "fin_datos", "mes_informe", "n_informe",
            "fecha_control", "generado", "carpeta_datos"),
  valor = c(as.character(fecha_ref), as.character(fin_datos),
            mes_label_es(src$informe$meta$mes_evaluado),
            src$informe$meta$n_informe,
            as.character(src$informe$meta$fecha_control),
            format(Sys.time(), "%Y-%m-%d %H:%M"),
            basename(normalizePath(cfg$data_dir, mustWork = FALSE)))
)
escribir(meta, "meta.csv")

log_step("Pipeline completado en %.1f s", as.numeric(Sys.time() - t0, units = "secs"))
