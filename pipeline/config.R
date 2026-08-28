# ============================================================
# pipeline/config.R — Configuración del pipeline Reprovisión V5
# Entrada : carpeta Datos (Maestro.xlsx + reportes Excel DairyPlan)
# Salida  : Output/normalized/*.csv (consumidos por app.R)
# ============================================================

PIPE_CFG <- local({
  list(
    # Carpeta de entrada. Sobrescribible: REPRO_DATA_DIR=/ruta Rscript pipeline/run.R
    data_dir = Sys.getenv("REPRO_DATA_DIR", unset = file.path("..", "Datos")),
    out_dir  = file.path("Output", "normalized"),
    backup   = TRUE,   # respalda Output/normalized antes de sobrescribir

    # Fecha de referencia de los reportes DairyPlan (YYYY-MM-DD).
    # Por defecto se autodetecta como moda de (fecha_insem + dias_insem).
    fecha_ref_override = Sys.getenv("REPRO_FECHA_REF", unset = ""),

    # Parámetros zootécnicos
    dias_gestacion  = 280L,  # gestación promedio
    dias_secado     = 60L,   # secado esperado = parto esperado − 60 d
    vent_prox_parto = 30L,   # "próximo parto" si pare en ≤ 30 d
    vent_para_secar = 60L,   # "para secar" si el secado cae en ≤ 60 d
    vwp             = 50L,   # período voluntario de espera (elegibilidad a servicio)
    vent_celo       = 21L,   # ventana de un ciclo para tasa de detección de celo
    vent_mastitis   = 30L,   # caso de mastitis "activo" (días hacia atrás)
    vent_metritis   = 90L,   # ventana de eventos uterinos (días hacia atrás)
    horizonte_meses = 10L,   # meses futuros proyectados en metricas_mensuales

    eventos_uterinos = c("METRITIS", "RET PLACENTA", "T.UTERINA",
                         "UTERO PEREZOSO", "M. EMBRIONARIA"),
    status_problema  = c("Matar", "Pront"),

    # Patrones de archivo tolerantes al renombre mensual
    # ("... - Sausalito Julio 2026.xlsx" → "... - Sausalito Agosto 2026.xlsx")
    archivos = list(
      maestro     = list(patron = "^Maestro.*\\.xlsx$",                        requerido = TRUE),
      prod2       = list(patron = "^PRODUCCION DE LECHE 2\\b.*\\.xlsx$",       requerido = TRUE),
      prod1       = list(patron = "^PRODUCCION DE LECHE -.*\\.xlsx$",          requerido = FALSE),
      secas       = list(patron = "^VACAS SECAS\\b.*\\.xlsx$",                 requerido = TRUE),
      gestantes   = list(patron = "^VACAS GESTANTES\\b.*\\.xlsx$",             requerido = TRUE),
      inseminadas = list(patron = "^VACAS INSEMINADAS\\b.*\\.xlsx$",           requerido = TRUE),
      mastitis    = list(patron = "^ANIMALES CON MASTIT.*\\.xlsx$",            requerido = FALSE),
      registros   = list(patron = "^REGISTROS DE TODO EL REBA.*\\.xlsx$",      requerido = TRUE),
      revisiones  = list(patron = "^REPORTE DE REVISIONES\\b.*\\.xlsx$",       requerido = FALSE),
      vaquillas   = list(patron = "^VAQUILLAS -.*\\.xlsx$",                    requerido = FALSE),
      vaq_test    = list(patron = "^VAQUILLAS PARA TEST\\b.*\\.xlsx$",         requerido = FALSE),
      acciones    = list(patron = "^ACCIONES VACAS NO INSEMINADAS\\b.*\\.xlsx$", requerido = FALSE)
    ),

    # Comparativo establo vs cuenca: valores de referencia técnica y
    # dirección óptima de cada indicador (TRUE = mayor es mejor)
    comparativo_ref = data.frame(
      letra    = c("L", "M", "P", "R", "N", "Ñ", "O", "Q"),
      ind      = c("Prom. gral. (kg/v/d)", "Prom. prod. (kg/v/d)",
                   "Prod. 305d (kg/v)",    "Prod. campaña (kg/v)",
                   "DEL prom. (días)",     "Días en seca",
                   "Interv. partos (m)",   "Duración campaña (d)"),
      rec      = c(28, 30, 9000, 9750, 150, 60, 12, 305),
      mas_alto = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE),
      stringsAsFactors = FALSE
    )
  )
})
