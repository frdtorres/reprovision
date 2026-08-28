# ============================================================
# pipeline/config.R — Configuración del pipeline Reprovisión V6
# Entrada : carpeta Datos (Maestro.xlsx + reportes Excel DairyPlan)
# Salida  : Output/normalized/*.csv (consumidos por app.R)
#
# V6 es agnóstica al establo: la identidad de la finca (nombre, código,
# localidad, propietario) se lee del Maestro, y los patrones de archivo
# toleran las distintas convenciones de nombre de los reportes DairyPlan
# ("... - Sausalito Julio 2026.xlsx", "... - LA ESTRELLA -.xlsx").
# ============================================================

PIPE_CFG <- local({
  list(
    # Carpeta de entrada. Sobrescribible: REPRO_DATA_DIR=/ruta Rscript pipeline/run.R
    data_dir = Sys.getenv("REPRO_DATA_DIR", unset = file.path("..", "Datos")),
    out_dir  = Sys.getenv("REPRO_OUT_DIR",
                          unset = file.path("Output", "normalized")),
    backup   = TRUE,   # respalda Output/normalized antes de sobrescribir

    # Fecha de referencia de los reportes DairyPlan (YYYY-MM-DD).
    # Por defecto se autodetecta como moda de (fecha_insem + dias_insem).
    fecha_ref_override = Sys.getenv("REPRO_FECHA_REF", unset = ""),

    # Etiqueta del universo de comparación del Informe Resumen SOPL
    cuenca_label = Sys.getenv("REPRO_CUENCA", unset = "Cuenca Lechera SOPL"),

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
    edad_vaquilla   = 12,    # meses desde los que la recría cuenta como reemplazo

    eventos_uterinos = c("METRITIS", "RET PLACENTA", "T.UTERINA",
                         "UTERO PEREZOSO", "M. EMBRIONARIA"),
    status_problema  = c("Matar", "Pront"),

    # Rangos de validación (evitan publicar una corrida corrupta)
    rango_vacas = c(50L, 2000L),
    min_recria  = 20L,

    # Patrones de archivo, evaluados sobre el nombre en mayúsculas: el mismo
    # patrón sirve para cualquier establo y mes.
    archivos = list(
      maestro     = list(patron = "^MAESTRO",                        requerido = TRUE),
      # Los reportes de producción se distinguen por LAYOUT, no por nombre:
      # en Sausalito son "PRODUCCION DE LECHE" y "... 2"; en Estrella solo
      # existe "PRODUCCION DE LECHE", con el layout del 2.
      produccion  = list(patron = "^PRODUCCION DE LECHE",            requerido = TRUE,
                         multiple = TRUE),
      secas       = list(patron = "^VACAS SECAS",                    requerido = TRUE),
      gestantes   = list(patron = "^VACAS GESTANTES|^ANIMALES GESTANTES", requerido = TRUE),
      inseminadas = list(patron = "^VACAS INSEMINADAS",              requerido = TRUE),
      registros   = list(patron = "^REGISTROS DE TODO EL REBA",      requerido = TRUE),
      mastitis    = list(patron = "^ANIMALES CON MASTIT",            requerido = FALSE),
      revisiones  = list(patron = "^REPORTE DE REVISIONES",          requerido = FALSE),
      acciones    = list(patron = "^ACCIONES VACAS NO INSEMINADAS",  requerido = FALSE),
      vaquillas   = list(patron = "^VAQUILLAS +-",                   requerido = FALSE),
      vaq_test    = list(patron = "^VAQUILLAS PARA TEST",            requerido = FALSE),
      # Reportes presentes solo en algunos establos: listas explícitas que
      # reemplazan a las estimaciones cuando están disponibles.
      a_secar     = list(patron = "^VACAS A SECAR",                  requerido = FALSE),
      prox_parto  = list(patron = "^VACAS PROXIMAS AL PARTO",        requerido = FALSE),
      vaq_prox    = list(patron = "^VAQUILLAS PROXIMAS AL PARTO",    requerido = FALSE),
      problema    = list(patron = "^VACAS PROBLEMA",                 requerido = FALSE),
      test_prenez = list(patron = "^TEST DE PRE",                    requerido = FALSE)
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
