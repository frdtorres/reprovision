# ============================================================
# pipeline/extract.R — Lectura de las fuentes de la carpeta Datos
# Cada función devuelve un tibble tipado. El mapeo es por posición
# de columna porque los exports DairyPlan traen cabeceras corruptas.
# ============================================================

# ---- Identidad del establo (hoja "Datos del informe") ------
# La V6 no asume ningún establo: nombre, código, localidad y propietario
# salen del maestro y llegan al tablero vía meta.csv.
extract_farm_meta <- function(path) {
  hojas  <- excel_sheets(path)
  campos <- c(establo = "^ESTABLO", codigo = "C(Ó|O)DIGO",
              localidad = "^LOCALIDAD", propietario = "^PROPIETARIO")
  out <- setNames(rep(NA_character_, length(campos)), names(campos))
  # "Datos del informe" trae el valor en la col 2; "Informe Resumen" en la 3
  for (cand in list(list("Datos del informe", 2L), list("Informe Resumen", 3L))) {
    hoja <- hojas[hojas == cand[[1]]][1]
    if (is.na(hoja)) next
    r  <- read_sheet_raw(path, hoja)
    c1 <- toupper(trimws(as.character(r[[1]])))
    for (nm in names(campos)) {
      if (!is.na(out[[nm]])) next
      i <- grep(campos[[nm]], c1)[1]
      if (is.na(i) || cand[[2]] > ncol(r)) next
      v <- trimws(as.character(r[i, cand[[2]]]))
      if (!is.na(v) && nzchar(v)) out[[nm]] <- v
    }
    if (!anyNA(out)) break
  }
  as.list(out)
}

# ---- Maestro SOPL (base principal) -------------------------
extract_maestro <- function(path) {
  hojas <- excel_sheets(path)
  hoja  <- hojas[hojas == "Maestro"][1]
  m <- suppressMessages(read_excel(path, sheet = hoja))
  pick <- function(prefix) {
    j <- grep(paste0("^", prefix, ","), names(m))
    if (!length(j)) return(rep(NA, nrow(m)))
    m[[j[1]]]
  }
  tibble(
    vaca_id          = as.character(int(pick("NUM_NOM"))),
    lact_num         = int(pick("M_NUMP")),
    fecha_nacimiento = ddmmyy_date(pick("M_FECHA_NA")),
    fecha_parto      = ddmmyy_date(pick("M_FPARTO")),
    fecha_seca       = ddmmyy_date(pick("M_FSECA")),
    dias_seca        = num(pick("M_DIAS_SEC")),
    prod_305         = num(pick("M_L305")),
    prod_campana     = num(pick("M_LCAM")),
    prod_periodo     = num(pick("M_LPERIOD")),
    interv_partos    = num(pick("M_INTERV_P")),
    prod_vida        = num(pick("M_LVIDA")),
    estado_sopl      = int(pick("M_ESTD"))
  ) %>% filter(!is.na(vaca_id))
}

# Serie histórica mensual del maestro (leche y calidad por control)
extract_historico <- function(path) {
  hojas <- excel_sheets(path)
  hoja  <- grep("Hist", hojas, value = TRUE)[1]
  h <- suppressMessages(read_excel(path, sheet = hoja))
  tibble(
    fecha_control = as.Date(h[[1]]),
    prom_gral     = num(h[[2]]),
    prom_prod     = num(h[[3]]),
    grasa_pct     = num(h[[4]]),
    proteina_pct  = num(h[[5]]),
    ccs_miles     = num(h[[6]])
  ) %>% filter(!is.na(fecha_control))
}

# Informe Resumen SOPL: indicadores A..R del mes evaluado,
# mes anterior y año anterior, más metadatos del informe
extract_informe_resumen <- function(path) {
  hojas <- excel_sheets(path)
  hoja  <- grep("Informe Resumen", hojas, value = TRUE)[1]
  r  <- read_sheet_raw(path, hoja)
  c1 <- trimws(as.character(r[[1]]))

  buscar <- function(etq) {
    i <- which(startsWith(c1, etq))[1]
    if (is.na(i)) NA_character_ else as.character(r[i, 3])
  }
  meta <- list(
    n_informe     = buscar("N° INFORME"),
    mes_evaluado  = serial_date(buscar("MES EVALUADO")),
    fecha_control = serial_date(buscar("FECHA DE CONTROL"))
  )

  # Los serials de "mes anterior" y "año anterior" están en la fila de
  # cabecera que empieza en "Cantidad"/"Promedio" (cols 10 y 11)
  hdr <- which(!is.na(as.character(r[[10]])) &
               !is.na(num(as.character(r[[10]]))))[1]
  meta$mes_anterior <- serial_date(as.character(r[hdr, 10]))
  meta$anio_anterior <- serial_date(as.character(r[hdr, 11]))

  filas <- grepl("^([A-Z]|Ñ)\\. ", c1)
  ind <- tibble(
    letra         = sub("^([A-ZÑ])\\..*$", "\\1", c1[filas]),
    descripcion   = c1[filas],
    establo       = num(as.character(r[filas, 5])),
    cuenca        = num(as.character(r[filas, 9])),
    mes_anterior  = num(as.character(r[filas, 10])),
    anio_anterior = num(as.character(r[filas, 11]))
  ) %>% distinct(letra, .keep_all = TRUE)

  list(meta = meta, indicadores = ind)
}

# ---- Reportes DairyPlan ------------------------------------

# Helper: filas de datos de un reporte (col1 = ID de animal)
.data_rows <- function(d) d[is_id(as.character(d[[1]])), , drop = FALSE]
.col <- function(d, j) if (j <= ncol(d)) as.character(d[[j]]) else rep(NA_character_, nrow(d))

# Los establos publican uno o dos reportes de producción con el mismo
# prefijo de nombre. Se distinguen por LAYOUT: el reporte de estado actual
# ("prod_actual") lleva el status reproductivo como texto en la columna 3;
# el de acumulados de lactación ("prod_acum") lleva ahí un número o vacío.
classify_produccion <- function(paths) {
  out <- list(actual = NA_character_, acum = NA_character_)
  for (p in paths) {
    d <- .data_rows(read_sheet_raw(p))
    if (!nrow(d)) next
    c3 <- .col(d, 3)
    es_texto <- mean(!is.na(c3) & is.na(num(c3))) > 0.5
    if (es_texto && is.na(out$actual)) out$actual <- p
    else if (!es_texto && is.na(out$acum)) out$acum <- p
  }
  out
}

# PRODUCCIÓN DE LECHE (estado actual): vacas en ordeño con producción del día
extract_prod2 <- function(path) {
  if (is.na(path)) return(tibble(vaca_id = character()))
  d <- .data_rows(read_sheet_raw(path))
  tibble(
    vaca_id   = as.character(int(.col(d, 1))),
    gp        = int(.col(d, 2)),
    status    = .col(d, 3),
    del_dp    = num(.col(d, 5)),    # días en leche según DairyPlan (ref. interna)
    kg_ultimo = num(.col(d, 10)),   # kg del último ordeño
    prod_act  = num(.col(d, 12)),   # producción actual 24 h
    prom_act  = num(.col(d, 13)),   # promedio de la lactación en curso
    max_prod  = num(.col(d, 17)),
    total_lact = num(.col(d, 20))
  )
}

# PRODUCCION DE LECHE (acumulados de la lactación actual)
extract_prod1 <- function(path) {
  if (is.na(path)) return(tibble(vaca_id = character(), lact_num = integer(),
                                 dias_lact = numeric()))
  d <- .data_rows(read_sheet_raw(path))
  tibble(
    vaca_id   = as.character(int(.col(d, 1))),
    lact_num  = int(.col(d, 4)),
    dias_lact = num(.col(d, 11))
  )
}

# VACAS SECAS: incluye fecha esperada de parto
extract_secas <- function(path) {
  d <- .data_rows(read_sheet_raw(path))
  tibble(
    vaca_id         = as.character(int(.col(d, 1))),
    gp              = int(.col(d, 2)),
    status          = .col(d, 3),
    lact_num        = int(.col(d, 6)),
    fecha_insem     = serial_date(.col(d, 9)),
    dias_prenez     = num(.col(d, 10)),
    toro            = .col(d, 12),
    fecha_parto_esp = serial_date(.col(d, 13)),
    dias_vacia      = num(.col(d, 14))
  )
}

# VACAS GESTANTES
extract_gestantes <- function(path) {
  d <- .data_rows(read_sheet_raw(path))
  tibble(
    vaca_id      = as.character(int(.col(d, 1))),
    lote         = int(.col(d, 2)),
    lact_num     = int(.col(d, 3)),
    fecha_parto  = serial_date(.col(d, 5)),
    dias_lech    = num(.col(d, 7)),
    estatus      = .col(d, 9),
    dia_gest     = num(.col(d, 11)),
    nro_insem    = int(.col(d, 16)),
    dias_abierta = num(.col(d, 18)),
    prom_prod    = num(.col(d, 20))
  )
}

# VACAS INSEMINADAS (aún sin diagnóstico de preñez)
extract_inseminadas <- function(path) {
  d <- .data_rows(read_sheet_raw(path))
  tibble(
    vaca_id      = as.character(int(.col(d, 1))),
    lote         = int(.col(d, 2)),
    lact_num     = int(.col(d, 3)),
    fecha_parto  = serial_date(.col(d, 4)),
    fecha_insem  = serial_date(.col(d, 6)),
    toro         = .col(d, 7),
    nro_insem    = int(.col(d, 9)),
    dias_insem   = num(.col(d, 11)),
    dias_abierta = num(.col(d, 13)),
    prom_prod    = num(.col(d, 15))
  )
}

# ANIMALES CON MASTITIS: bloques por animal con eventos en filas siguientes
extract_mastitis <- function(path) {
  if (is.na(path)) return(tibble(vaca_id = character(), fecha = as.Date(character())))
  d  <- read_sheet_raw(path)
  c1 <- as.character(d[[1]])
  fechas <- serial_date(.col(d, 11))
  cur <- NA_character_
  out <- vector("list", nrow(d))
  for (i in seq_len(nrow(d))) {
    if (!is.na(c1[i])) cur <- if (is_id(c1[i])) as.character(int(c1[i])) else NA_character_
    if (!is.na(cur) && !is.na(fechas[i]))
      out[[i]] <- tibble(vaca_id = cur, fecha = fechas[i])
  }
  bind_rows(out)
}

# REGISTROS DE TODO EL REBAÑO: todas las categorías, con fecha de nacimiento
extract_registros <- function(path) {
  d  <- read_sheet_raw(path)
  c1 <- trimws(as.character(d[[1]]))
  categoria <- NA_character_
  out <- vector("list", nrow(d))
  for (i in seq_len(nrow(d))) {
    v <- c1[i]
    if (!is.na(v) && !is_id(v)) {
      if (identical(v, "Vacas en ordeño")) categoria <- "Vacas"
      else if (grepl('^Resumen', v)) categoria <- gsub('.*"(.*)".*', "\\1", v)
    } else if (is_id(v)) {
      # las celdas combinadas del export desplazan columnas según la
      # sección: fecha de nacimiento en col 9 o 10, grupo en col 4 o 5
      fnac <- serial_date(.col(d, 9)[i])
      if (is.na(fnac)) fnac <- serial_date(.col(d, 10)[i])
      gp <- int(.col(d, 4)[i])
      if (is.na(gp)) gp <- int(.col(d, 5)[i])
      out[[i]] <- tibble(
        animal_id        = as.character(int(v)),
        nombre           = .col(d, 2)[i],
        reg              = .col(d, 3)[i],
        gp               = gp,
        madre            = .col(d, 6)[i],
        padre            = .col(d, 7)[i],
        fecha_nacimiento = fnac,
        edad_rep         = num(.col(d, 11)[i]),  # años en Vacas, meses en recría
        status           = .col(d, 13)[i],
        categoria        = categoria
      )
    }
  }
  bind_rows(out)
}

# REPORTE DE REVISIONES / ACCIONES VETERINARIAS (eventos por animal)
extract_revisiones <- function(path) {
  if (is.na(path)) return(tibble(vaca_id = character(),
                                 fecha = as.Date(character()),
                                 evento = character()))
  d  <- read_sheet_raw(path)
  c1 <- as.character(d[[1]])
  evento <- trimws(.col(d, 12))
  cur <- NA_character_
  out <- vector("list", nrow(d))
  for (i in seq_len(nrow(d))) {
    if (!is.na(c1[i])) cur <- if (is_id(c1[i])) as.character(int(c1[i])) else NA_character_
    if (!is.na(cur) && !is.na(evento[i]) && nzchar(evento[i]))
      out[[i]] <- tibble(vaca_id = cur, fecha = serial_date(.col(d, 10)[i]),
                         evento = evento[i])
  }
  bind_rows(out)
}

# ACCIONES VACAS NO INSEMINADAS (historial de acciones por vaca)
extract_acciones <- function(path) {
  if (is.na(path)) return(tibble(vaca_id = character(),
                                 fecha = as.Date(character()),
                                 evento = character()))
  d  <- read_sheet_raw(path)
  c1 <- as.character(d[[1]])
  accion <- trimws(.col(d, 7))
  cur <- NA_character_
  out <- vector("list", nrow(d))
  for (i in seq_len(nrow(d))) {
    if (!is.na(c1[i])) cur <- if (is_id(c1[i])) as.character(int(c1[i])) else NA_character_
    if (!is.na(cur) && !is.na(accion[i]) && nzchar(accion[i]))
      out[[i]] <- tibble(vaca_id = cur, fecha = serial_date(.col(d, 6)[i]),
                         evento = accion[i])
  }
  bind_rows(out)
}

# VAQUILLAS: tres secciones (a primer servicio / inseminadas / preñadas)
extract_vaquillas <- function(path) {
  vacio <- tibble(vaq_id = character(), seccion = character())
  if (is.na(path)) return(vacio)
  d  <- read_sheet_raw(path)
  c1 <- trimws(as.character(d[[1]]))
  seccion <- NA_character_
  out <- vector("list", nrow(d))
  for (i in seq_len(nrow(d))) {
    v <- c1[i]
    if (!is.na(v) && !is_id(v)) {
      if (grepl("primer servicio", v, ignore.case = TRUE)) seccion <- "por_inseminar"
      else if (grepl("inseminadas",  v, ignore.case = TRUE)) seccion <- "inseminada"
      else if (grepl("pre", v, ignore.case = TRUE) && grepl("adas", v)) seccion <- "prenada"
    } else if (is_id(v) && !is.na(seccion)) {
      fila <- switch(seccion,
        por_inseminar = tibble(
          vaq_id = as.character(int(v)), seccion = seccion,
          gp = int(.col(d, 2)[i]), edad_meses_rep = num(.col(d, 4)[i])
        ),
        inseminada = tibble(
          vaq_id = as.character(int(v)), seccion = seccion,
          gp = int(.col(d, 2)[i]), edad_meses_rep = num(.col(d, 3)[i]),
          fecha_insem = serial_date(.col(d, 7)[i]), dias_insem = num(.col(d, 8)[i]),
          toro_insem = .col(d, 10)[i], num_insem = int(.col(d, 11)[i])
        ),
        prenada = tibble(
          vaq_id = as.character(int(v)), seccion = seccion,
          gp = int(.col(d, 2)[i]), edad_meses_rep = num(.col(d, 3)[i]),
          status_rep = .col(d, 4)[i],
          fecha_insem = serial_date(.col(d, 6)[i]), toro_insem = .col(d, 7)[i],
          num_insem = int(.col(d, 8)[i]), fecha_diag = serial_date(.col(d, 9)[i]),
          tipo_diag = .col(d, 11)[i], fecha_parto = serial_date(.col(d, 13)[i]),
          dias_parto = num(.col(d, 14)[i]), edad_parto_meses = num(.col(d, 16)[i])
        )
      )
      out[[i]] <- fila
    }
  }
  res <- bind_rows(out)
  if (!nrow(res)) vacio else res
}

# VAQUILLAS PARA TEST DE PREÑEZ
extract_vaq_test <- function(path) {
  if (is.na(path)) return(tibble(vaq_id = character(),
                                 fecha_insem = as.Date(character()),
                                 dias_insem = numeric()))
  d <- .data_rows(read_sheet_raw(path))
  tibble(
    vaq_id      = as.character(int(.col(d, 1))),
    status      = .col(d, 3),
    gp          = int(.col(d, 4)),
    num_insem   = int(.col(d, 8)),
    fecha_insem = serial_date(.col(d, 9)),
    dias_insem  = num(.col(d, 11)),
    edad_meses  = num(.col(d, 13))
  )
}

# ============================================================
# Reportes disponibles solo en algunos establos (V6).
# Todos devuelven un tibble vacío si el archivo no existe, de modo que
# el pipeline siga funcionando con el set reducido de otros establos.
# ============================================================

# VACAS A SECAR: dos secciones con layouts distintos.
#   1) por gestación  → fecha de secado recomendada y parto estimado
#   2) por baja producción → candidatas a secado/descarte sin preñez
extract_a_secar <- function(path) {
  vacio <- tibble(vaca_id = character(), motivo = character(),
                  fecha_secado_rec = as.Date(character()),
                  fecha_parto_est = as.Date(character()),
                  prod_actual = numeric())
  if (is.na(path)) return(vacio)
  d  <- read_sheet_raw(path)
  c1 <- trimws(as.character(d[[1]]))
  seccion <- "gestacion"
  out <- vector("list", nrow(d))
  for (i in seq_len(nrow(d))) {
    v <- c1[i]
    if (!is.na(v) && !is_id(v)) {
      if (grepl("BAJA PRODUCCI", toupper(v))) seccion <- "baja_produccion"
    } else if (is_id(v)) {
      out[[i]] <- if (seccion == "gestacion")
        tibble(vaca_id = as.character(int(v)), motivo = seccion,
               fecha_secado_rec = serial_date(.col(d, 11)[i]),
               fecha_parto_est  = serial_date(.col(d, 13)[i]),
               prod_actual      = num(.col(d, 8)[i]))
      else
        tibble(vaca_id = as.character(int(v)), motivo = seccion,
               fecha_secado_rec = serial_date(.col(d, 15)[i]),
               fecha_parto_est  = serial_date(.col(d, 19)[i]),
               prod_actual      = num(.col(d, 6)[i]))
    }
  }
  res <- bind_rows(out)
  if (!nrow(res)) vacio else res
}

# VACAS PRÓXIMAS AL PARTO: fecha de parto confirmada por el software
extract_prox_parto <- function(path) {
  if (is.na(path)) return(tibble(vaca_id = character(),
                                 fecha_parto_est = as.Date(character())))
  d <- .data_rows(read_sheet_raw(path))
  tibble(
    vaca_id         = as.character(int(.col(d, 1))),
    gp              = int(.col(d, 2)),
    nombre          = .col(d, 3),
    lact_num        = int(.col(d, 4)),
    del             = num(.col(d, 6)),
    fecha_insem     = serial_date(.col(d, 8)),
    toro            = .col(d, 9),
    dia_gest        = num(.col(d, 10)),
    dias_seca       = num(.col(d, 12)),
    fecha_parto_est = serial_date(.col(d, 14)),
    estado          = .col(d, 16)
  )
}

# VAQUILLAS PRÓXIMAS AL PARTO
extract_vaq_prox <- function(path) {
  if (is.na(path)) return(tibble(vaq_id = character(),
                                 fecha_parto_est = as.Date(character())))
  d <- .data_rows(read_sheet_raw(path))
  tibble(
    vaq_id           = as.character(int(.col(d, 1))),
    gp               = int(.col(d, 2)),
    nombre           = .col(d, 3),
    status           = .col(d, 4),
    edad_1a_insem    = num(.col(d, 6)),
    fecha_insem      = serial_date(.col(d, 8)),
    dia_gest         = num(.col(d, 12)),
    fecha_parto_est  = serial_date(.col(d, 14)),
    edad_parto_meses = num(.col(d, 17))
  )
}

# VACAS PROBLEMA: 3+ servicios sin preñez o con patología reproductiva
extract_problema <- function(path) {
  if (is.na(path)) return(tibble(vaca_id = character(),
                                 fecha_utero = as.Date(character())))
  d <- .data_rows(read_sheet_raw(path))
  tibble(
    vaca_id       = as.character(int(.col(d, 1))),
    status        = .col(d, 2),
    gp            = int(.col(d, 3)),
    del           = num(.col(d, 5)),
    fecha_parto   = serial_date(.col(d, 7)),
    coment_parto  = .col(d, 8),
    prom_prod     = num(.col(d, 10)),
    del_insem1    = num(.col(d, 12)),
    del_insem2    = num(.col(d, 13)),
    nro_insem     = int(.col(d, 14)),
    fecha_insem   = serial_date(.col(d, 15)),
    fecha_utero   = serial_date(.col(d, 17)),
    coment_utero  = .col(d, 19)
  )
}

# TEST DE PREÑEZ (vacas): inseminadas pendientes de diagnóstico
extract_test_prenez <- function(path) {
  if (is.na(path)) return(tibble(vaca_id = character(), nro_insem = integer(),
                                 fecha_insem = as.Date(character())))
  d <- .data_rows(read_sheet_raw(path))
  tibble(
    vaca_id     = as.character(int(.col(d, 1))),
    reg         = .col(d, 2),
    status      = .col(d, 4),
    gp          = int(.col(d, 5)),
    lact_num    = int(.col(d, 7)),
    del         = num(.col(d, 9)),
    nro_insem   = int(.col(d, 10)),
    fecha_insem = serial_date(.col(d, 11)),
    dias_insem  = num(.col(d, 13)),
    iep_proy    = num(.col(d, 15))
  )
}
