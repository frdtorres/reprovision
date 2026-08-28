# ============================================================
# pipeline/transform.R — Construcción de las tablas normalizadas
# Base principal: hoja Maestro (SOPL). Complemento: reportes DairyPlan.
# ============================================================

# Fecha de referencia interna de los reportes DairyPlan.
# Los campos "días" del software se calculan contra la fecha en que se
# generó el reporte; se recupera como moda de (fecha_insem + dias_insem).
detectar_fecha_ref <- function(insem, vaq_test, cfg) {
  if (nzchar(cfg$fecha_ref_override)) return(as.Date(cfg$fecha_ref_override))
  cand <- c(insem$fecha_insem + insem$dias_insem,
            vaq_test$fecha_insem + vaq_test$dias_insem)
  ref <- fecha_moda(cand)
  if (is.na(ref)) stop("No se pudo autodetectar la fecha de referencia; ",
                       "defina REPRO_FECHA_REF=YYYY-MM-DD", call. = FALSE)
  ref
}

# Último día con eventos registrados (ancla para ventanas epidemiológicas:
# la fecha de referencia puede ser posterior al último dato real)
detectar_fin_datos <- function(insem, mastitis, acciones, fecha_ref) {
  # solo eventos ejecutados (inseminaciones y casos de mastitis); las
  # acciones/revisiones incluyen filas planificadas a futuro
  fechas <- c(insem$fecha_insem, mastitis$fecha)
  fechas <- fechas[!is.na(fechas) & fechas > as.Date("2000-01-01") &
                   fechas <= fecha_ref]
  if (!length(fechas)) return(fecha_ref)
  max(fechas)
}

# ---- Tabla maestra de vacas adultas ------------------------
build_vacas_maestro <- function(src, fecha_ref, fin_datos, cfg) {
  # Población actual: vacas en ordeño (prod2) + vacas secas
  base <- bind_rows(
    src$prod2 %>% transmute(vaca_id, categoria_principal = "ORDEÑO",
                            status, gp, del_dp, kg_ultimo, prom_act),
    src$secas %>% transmute(vaca_id, categoria_principal = "SECA",
                            status, gp)
  ) %>% distinct(vaca_id, .keep_all = TRUE)

  # Parto esperado por vaca gestante. Orden de preferencia: fechas que el
  # propio software publica (próximas al parto, a secar, secas) y, como
  # último recurso, la estimación a partir del día de gestación.
  parto_esp <- bind_rows(
    src$prox_parto %>% filter(!is.na(fecha_parto_est)) %>%
      transmute(vaca_id, fecha_parto_esp = fecha_parto_est),
    src$a_secar %>% filter(motivo == "gestacion", !is.na(fecha_parto_est)) %>%
      transmute(vaca_id, fecha_parto_esp = fecha_parto_est),
    src$secas %>% filter(!is.na(fecha_parto_esp)) %>%
      transmute(vaca_id, fecha_parto_esp),
    src$gestantes %>% filter(!is.na(dia_gest)) %>%
      transmute(vaca_id,
                fecha_parto_esp = fecha_ref + cfg$dias_gestacion - dia_gest)
  ) %>% distinct(vaca_id, .keep_all = TRUE)

  # Fecha de secado recomendada por el software (si el establo la publica)
  secado_rec <- src$a_secar %>%
    filter(!is.na(fecha_secado_rec)) %>%
    distinct(vaca_id, .keep_all = TRUE) %>%
    select(vaca_id, fecha_secado_rec, motivo_secado = motivo)

  n_mast <- src$mastitis %>% count(vaca_id, name = "n_mastitis")
  mast_activa <- src$mastitis %>%
    filter(fecha >= fin_datos - cfg$vent_mastitis) %>% distinct(vaca_id)

  vacas <- base %>%
    left_join(src$maestro %>%
                select(vaca_id, lact_num_m = lact_num, fecha_parto_m = fecha_parto,
                       prod_305, prod_campana, dias_seca_m = dias_seca),
              by = "vaca_id") %>%
    left_join(src$gestantes %>%
                select(vaca_id, lote_g = lote, lact_num_g = lact_num,
                       fecha_parto_g = fecha_parto, estatus_gest = estatus,
                       dia_gest, nro_insem_g = nro_insem,
                       dias_abierta_g = dias_abierta, prom_prod_g = prom_prod),
              by = "vaca_id") %>%
    left_join(src$inseminadas %>%
                select(vaca_id, fecha_parto_i = fecha_parto, nro_insem_i = nro_insem,
                       dias_abierta_i = dias_abierta, prom_prod_i = prom_prod),
              by = "vaca_id") %>%
    left_join(src$prod1 %>% select(vaca_id, lact_num_p1 = lact_num),
              by = "vaca_id") %>%
    left_join(parto_esp, by = "vaca_id") %>%
    left_join(secado_rec, by = "vaca_id") %>%
    left_join(n_mast, by = "vaca_id") %>%
    mutate(
      gestante   = vaca_id %in% src$gestantes$vaca_id |
                   (vaca_id %in% src$secas$vaca_id[!is.na(src$secas$dias_prenez) &
                                                   src$secas$dias_prenez > 0]),
      # inseminada = servida sin diagnóstico; el reporte de test de preñez
      # (cuando existe) completa a las que aún no figuran como inseminadas
      inseminada = !gestante & (vaca_id %in% src$inseminadas$vaca_id |
                                vaca_id %in% src$test_prenez$vaca_id),

      lact_num = coalesce(lact_num_m, lact_num_g, lact_num_p1),
      lact_categoria = case_when(
        lact_num == 1 ~ "LC1",
        lact_num == 2 ~ "LC2",
        lact_num >= 3 ~ "LC3+",
        TRUE          ~ "Sin dato"
      ),

      # Último parto: la fecha MÁS RECIENTE entre maestro y DairyPlan.
      # El maestro (control mensual) puede ir un mes atrás: una vaca que
      # parió después del control aún figura con su parto anterior.
      fecha_parto = pmax(fecha_parto_m, fecha_parto_g, fecha_parto_i,
                         fecha_ref - del_dp, na.rm = TRUE),
      del = pmax(0L, as.integer(fecha_ref - fecha_parto)),

      prod_kg   = kg_ultimo,
      prom_prod = na_if(coalesce(prom_act, prom_prod_g, prom_prod_i), 0),
      lote      = coalesce(lote_g, gp),

      nro_insem    = coalesce(nro_insem_g, nro_insem_i),
      dias_abierta = coalesce(dias_abierta_g, dias_abierta_i),

      status_reproductivo = case_when(
        gestante   ~ "Preñada",
        inseminada ~ "Inseminada",
        TRUE       ~ "Vacía"
      ),
      subcat_ordeno = case_when(
        categoria_principal != "ORDEÑO" ~ NA_character_,
        gestante                        ~ "Preñada",
        inseminada                      ~ "Insem",
        coalesce(del, 999L) < 60        ~ "<60DEL",
        TRUE                            ~ ">60DEL"
      ),
      subcat_seca = case_when(
        categoria_principal != "SECA" ~ NA_character_,
        gestante                      ~ "Preñada",
        inseminada                    ~ "Insem",
        TRUE                          ~ "Vacía"
      ),

      # Banderas operativas: mandan las listas que publica el software y,
      # si el establo no las emite, se derivan de las fechas esperadas.
      problema      = status %in% cfg$status_problema |
                      vaca_id %in% src$problema$vaca_id,
      proxima_parto = if (nrow(src$prox_parto))
                        vaca_id %in% src$prox_parto$vaca_id
                      else !is.na(fecha_parto_esp) &
                           fecha_parto_esp <= fecha_ref + cfg$vent_prox_parto,
      para_secar    = if (nrow(src$a_secar))
                        vaca_id %in% src$a_secar$vaca_id
                      else categoria_principal == "ORDEÑO" & gestante &
                           !is.na(fecha_parto_esp) &
                           (fecha_parto_esp - cfg$dias_secado) <=
                             fecha_ref + cfg$vent_para_secar,
      con_mastitis  = vaca_id %in% mast_activa$vaca_id,
      n_mastitis    = coalesce(n_mastitis, 0L)
    ) %>%
    select(vaca_id, categoria_principal, status, estatus_gest, status_reproductivo,
           subcat_ordeno, subcat_seca, lact_num, lact_categoria, del, prod_kg,
           prom_prod, lote, fecha_parto, dia_gest, nro_insem, dias_abierta,
           gestante, inseminada, problema, proxima_parto, para_secar,
           con_mastitis, n_mastitis, fecha_parto_esp, fecha_secado_rec,
           motivo_secado, prod_305, prod_campana)

  vacas
}

# ---- Tabla maestra de recría -------------------------------
build_recria_maestro <- function(src, vacas, fecha_ref, cfg) {
  base <- src$registros %>%
    filter(categoria != "Vacas",
           # vaquillas preparto que DairyPlan ya cuenta como vacas secas
           !animal_id %in% vacas$vaca_id) %>%
    transmute(
      vaq_id = animal_id, nombre_vaq = nombre, reg,
      `gp.x` = gp, fecha_nacimiento, status_reg = status,
      categoria_registro = categoria,
      # edad por fecha de nacimiento; respaldo: edad en meses del reporte
      edad_meses = coalesce(
        round(as.numeric(fecha_ref - fecha_nacimiento) / 30.44, 1),
        edad_rep)
    )

  vaq <- src$vaquillas
  # Fecha de parto de las vaquillas: la del reporte de próximas al parto
  # (confirmada) tiene prioridad sobre la del listado de preñadas.
  vaq_fpp <- src$vaq_prox %>% filter(!is.na(fecha_parto_est)) %>%
    distinct(vaq_id, .keep_all = TRUE) %>%
    select(vaq_id, fecha_parto_prox = fecha_parto_est)

  recria <- base %>%
    left_join(vaq %>% select(-any_of(c("gp"))), by = "vaq_id") %>%
    left_join(vaq_fpp, by = "vaq_id") %>%
    mutate(
      seccion = coalesce(seccion,
                         ifelse(grepl("^Vaquillas", categoria_registro),
                                "crecimiento", "terneras")),
      status  = coalesce(status_rep,
                         ifelse(seccion == "inseminada", "Insem", NA_character_),
                         status_reg),
      fecha_parto = if ("fecha_parto" %in% names(.))
                      coalesce(fecha_parto_prox, fecha_parto) else fecha_parto_prox,
      en_test_prenez = vaq_id %in% src$vaq_test$vaq_id,
      proxima_parto  = if (nrow(src$vaq_prox))
                         vaq_id %in% src$vaq_prox$vaq_id
                       else seccion == "prenada" & !is.na(fecha_parto) &
                            fecha_parto <= fecha_ref + cfg$vent_prox_parto
    ) %>%
    select(vaq_id, `gp.x`, seccion, categoria_registro, fecha_nacimiento,
           edad_meses, status, nombre_vaq, reg, any_of(c(
             "fecha_insem", "dias_insem", "num_insem", "toro_insem",
             "fecha_diag", "tipo_diag", "fecha_parto", "dias_parto",
             "edad_parto_meses")),
           proxima_parto, en_test_prenez)

  # Vaquillas de los reportes reproductivos que no figuren en registros
  extra <- setdiff(vaq$vaq_id, recria$vaq_id)
  if (length(extra)) {
    recria <- bind_rows(recria,
      vaq %>% filter(vaq_id %in% extra) %>%
        mutate(`gp.x` = gp, edad_meses = edad_meses_rep,
               status = coalesce(status_rep, "Insem"),
               proxima_parto = seccion == "prenada" & !is.na(fecha_parto) &
                               fecha_parto <= fecha_ref + cfg$vent_prox_parto,
               en_test_prenez = vaq_id %in% src$vaq_test$vaq_id) %>%
        select(any_of(names(recria))))
  }
  recria
}

# ---- KPIs del hato -----------------------------------------
build_kpis <- function(vacas, recria, src, fecha_ref, fin_datos, cfg) {
  n_vacas  <- nrow(vacas)
  n_recria <- nrow(recria)
  n_ordeno <- sum(vacas$categoria_principal == "ORDEÑO", na.rm = TRUE)
  n_seca   <- sum(vacas$categoria_principal == "SECA",   na.rm = TRUE)
  n_gest   <- sum(vacas$gestante,   na.rm = TRUE)
  n_insem  <- sum(vacas$inseminada, na.rm = TRUE)
  n_vacias <- n_vacas - n_gest
  pct <- function(n) 100 * n / max(n_vacas, 1)

  n_lc1  <- sum(vacas$lact_categoria == "LC1",  na.rm = TRUE)
  n_lc2  <- sum(vacas$lact_categoria == "LC2",  na.rm = TRUE)
  n_lc3p <- sum(vacas$lact_categoria == "LC3+", na.rm = TRUE)

  # Tasa de concepción global: preñeces / servicios totales registrados
  # (nro. de servicio concepcional de las gestantes + servicios acumulados
  # de las vacas aún inseminadas sin diagnóstico)
  # Las servidas sin diagnóstico pueden venir de dos reportes; se unifican
  # por vaca para no contar dos veces los mismos servicios.
  servidas <- bind_rows(
      src$inseminadas %>% select(vaca_id, nro_insem, fecha_insem),
      src$test_prenez %>% select(vaca_id, nro_insem, fecha_insem)
    ) %>%
    filter(!is.na(vaca_id)) %>%
    group_by(vaca_id) %>%
    summarise(nro_insem = max(nro_insem, na.rm = TRUE),
              fecha_insem = suppressWarnings(max(fecha_insem, na.rm = TRUE)),
              .groups = "drop") %>%
    mutate(nro_insem = ifelse(is.finite(nro_insem), nro_insem, NA_integer_),
           fecha_insem = as.Date(ifelse(is.finite(fecha_insem), fecha_insem, NA),
                                 origin = "1970-01-01"))

  servicios <- sum(src$gestantes$nro_insem, na.rm = TRUE) +
               sum(servidas$nro_insem, na.rm = TRUE)
  tc_glob <- if (servicios > 0) 100 * n_gest / servicios else NA_real_

  # Tasa de detección de celo (estimada): vacas servidas en los últimos
  # 21 días / vacas elegibles (vacías con DEL ≥ VWP)
  servidas_21 <- servidas %>%
    filter(!is.na(fecha_insem), fecha_insem >= fin_datos - cfg$vent_celo) %>%
    distinct(vaca_id) %>% nrow()
  elegibles <- vacas %>%
    filter(!gestante, coalesce(del, 0L) >= cfg$vwp) %>% nrow()
  tasa_celo <- if (elegibles > 0) 100 * servidas_21 / elegibles else NA_real_
  tasa_prenez <- if (!is.na(tasa_celo) && !is.na(tc_glob))
    tasa_celo * tc_glob / 100 else NA_real_

  # Salud uterina: vacas con evento uterino en la ventana reciente. Se suman
  # los controles de útero del reporte de vacas problema cuando existe.
  eventos <- bind_rows(src$revisiones, src$acciones)
  ids_uter <- eventos %>%
    filter(evento %in% cfg$eventos_uterinos,
           !is.na(fecha), fecha >= fin_datos - cfg$vent_metritis) %>%
    pull(vaca_id)
  if (nrow(src$problema))
    ids_uter <- c(ids_uter, src$problema$vaca_id[
      !is.na(src$problema$fecha_utero) &
      src$problema$fecha_utero >= fin_datos - cfg$vent_metritis])
  pct_metritis <- pct(length(unique(ids_uter)))

  dias_primer_serv <- media(c(
    src$gestantes$dias_abierta[src$gestantes$nro_insem == 1],
    src$inseminadas$dias_abierta[src$inseminadas$nro_insem == 1]))

  dias_seca_prom <- media(src$maestro$dias_seca[src$maestro$dias_seca > 0])

  tibble(
    indicador = c(
      "N_VACAS_TOTAL", "N_RECRIA_TOTAL", "N_TOTAL_HATO",
      "N_VACAS_ORDENO", "N_VACAS_SECA", "PCT_ORDENO", "PCT_SECA",
      "N_GESTANTES", "N_VACIAS", "PCT_GESTANTES", "PCT_VACIAS",
      "N_LC1", "N_LC2", "N_LC3P", "PCT_LC1", "PCT_LC2", "PCT_LC3P",
      "N_ORDENO_LT60", "N_ORDENO_GT60", "N_ORDENO_INSEM", "N_ORDENO_PRENADA",
      "N_SECA_PRENADA", "N_SECA_INSEM", "N_SECA_VACIA",
      "DEL_PROMEDIO", "LACT_PROMEDIO", "PROD_PROMEDIO",
      "DIAS_ABIERTOS", "PCT_MASTITIS", "PCT_TC_GLOBAL", "PCT_HATO_PRENADO",
      "PCT_METRITIS", "PCT_TASA_CELO", "PCT_TASA_PRENEZ",
      "DIAS_PRIMER_SERVICIO", "DIAS_SECA", "N_PARA_SECAR", "N_PROX_PARTO",
      "N_VAQUILLAS"
    ),
    valor = c(
      n_vacas, n_recria, n_vacas + n_recria,
      n_ordeno, n_seca, pct(n_ordeno), pct(n_seca),
      n_gest, n_vacias, pct(n_gest), pct(n_vacias),
      n_lc1, n_lc2, n_lc3p, pct(n_lc1), pct(n_lc2), pct(n_lc3p),
      sum(vacas$subcat_ordeno == "<60DEL",  na.rm = TRUE),
      sum(vacas$subcat_ordeno == ">60DEL",  na.rm = TRUE),
      sum(vacas$subcat_ordeno == "Insem",   na.rm = TRUE),
      sum(vacas$subcat_ordeno == "Preñada", na.rm = TRUE),
      sum(vacas$subcat_seca == "Preñada", na.rm = TRUE),
      sum(vacas$subcat_seca == "Insem",   na.rm = TRUE),
      sum(vacas$subcat_seca == "Vacía",   na.rm = TRUE),
      # DEL promedio: solo vacas en ordeño (definición estándar)
      media(vacas$del[vacas$categoria_principal == "ORDEÑO"]),
      media(vacas$lact_num), media(vacas$prom_prod),
      # días abiertos: solo vacas ya concebidas (parto → concepción)
      media(vacas$dias_abierta[vacas$gestante]),
      pct(sum(vacas$con_mastitis, na.rm = TRUE)),
      tc_glob, pct(n_gest),
      pct_metritis, tasa_celo, tasa_prenez,
      dias_primer_serv, dias_seca_prom,
      sum(vacas$para_secar, na.rm = TRUE), sum(vacas$proxima_parto, na.rm = TRUE),
      # vaquillas de reemplazo: recría con ≥ 12 meses de edad
      sum(recria$edad_meses >= cfg$edad_vaquilla, na.rm = TRUE)
    )
  )
}

# ---- Métricas mensuales (histórico + proyección) -----------
build_metricas_mensuales <- function(vacas, recria, src, historico,
                                     fecha_ref, cfg) {
  mes_de <- function(fechas) {
    tibble(fecha = fechas) %>%
      filter(!is.na(fecha)) %>%
      mutate(anio = as.integer(format(fecha, "%Y")),
             mes  = as.integer(format(fecha, "%m")),
             mes_label = format(fecha, "%Y-%m"))
  }

  # Partos ocurridos: último parto por vaca (maestro + complementos)
  partos <- mes_de(vacas$fecha_parto) %>%
    count(anio, mes, mes_label, name = "n_partos")

  # Reproducción de las gestantes agrupada por mes de su último parto
  gest_mes <- src$gestantes %>%
    filter(!is.na(fecha_parto)) %>%
    mutate(anio = as.integer(format(fecha_parto, "%Y")),
           mes  = as.integer(format(fecha_parto, "%m")),
           mes_label = format(fecha_parto, "%Y-%m")) %>%
    group_by(anio, mes, mes_label) %>%
    summarise(prom_dias_abiertos = media(dias_abierta),
              prom_insem = media(nro_insem), .groups = "drop")

  # Producción promedio real por mes (controles lecheros del maestro)
  prod_mes <- historico %>%
    mutate(anio = as.integer(format(fecha_control, "%Y")),
           mes  = as.integer(format(fecha_control, "%m")),
           mes_label = format(fecha_control, "%Y-%m")) %>%
    group_by(anio, mes, mes_label) %>%
    summarise(prom_prod = media(prom_prod), .groups = "drop")

  # Proyección: secados. Se usa la fecha recomendada por el software cuando
  # existe y, si no, el parto esperado menos el período seco objetivo.
  f_secado <- with(vacas, coalesce(
    fecha_secado_rec,
    if_else(categoria_principal == "ORDEÑO" & gestante,
            fecha_parto_esp - cfg$dias_secado, as.Date(NA))))
  secar <- mes_de(f_secado) %>%
    count(anio, mes, mes_label, name = "n_secar")

  # Proyección: partos esperados (vacas gestantes + vaquillas preñadas)
  fpp <- c(vacas$fecha_parto_esp,
           if ("fecha_parto" %in% names(recria)) recria$fecha_parto)
  prox <- mes_de(fpp) %>% count(anio, mes, mes_label, name = "n_partos_proximos")

  # Ventana: 13 meses hacia atrás y horizonte configurado hacia adelante
  ini <- seq(as.Date(format(fecha_ref, "%Y-%m-01")), by = "-13 months", length.out = 2)[2]
  fin <- seq(as.Date(format(fecha_ref, "%Y-%m-01")),
             by = paste(cfg$horizonte_meses, "months"), length.out = 2)[2]
  meses <- seq(ini, fin, by = "1 month")
  marco <- tibble(anio = as.integer(format(meses, "%Y")),
                  mes  = as.integer(format(meses, "%m")),
                  mes_label = format(meses, "%Y-%m"))

  marco %>%
    left_join(partos,   by = c("anio", "mes", "mes_label")) %>%
    left_join(gest_mes, by = c("anio", "mes", "mes_label")) %>%
    left_join(prod_mes, by = c("anio", "mes", "mes_label")) %>%
    left_join(secar,    by = c("anio", "mes", "mes_label")) %>%
    left_join(prox,     by = c("anio", "mes", "mes_label")) %>%
    mutate(across(c(n_partos, n_secar, n_partos_proximos), ~coalesce(.x, 0L))) %>%
    select(anio, mes, mes_label, n_partos, prom_dias_abiertos, prom_insem,
           prom_prod, n_secar, n_partos_proximos) %>%
    arrange(anio, mes)
}

# ---- Tasa de concepción por número de servicio -------------
build_tc_servicio <- function(src) {
  src$gestantes %>%
    filter(!is.na(nro_insem), nro_insem > 0) %>%
    count(nro_insem, name = "n_gestantes_en_ese_servicio") %>%
    mutate(pct_tc = 100 * n_gestantes_en_ese_servicio /
                    sum(n_gestantes_en_ese_servicio)) %>%
    arrange(nro_insem)
}

# ---- Calidad de leche (controles SOPL) ---------------------
build_calidad <- function(historico) {
  historico %>%
    transmute(
      ym = ym_of(fecha_control),
      mes_label = mes_label_es(fecha_control),
      fecha_control, prom_gral, prom_prod, grasa_pct, proteina_pct, ccs_miles
    ) %>% arrange(fecha_control)
}

# ---- Comparativo establo vs cuenca (Informe SOPL) ----------
build_comparativo <- function(informe, cfg) {
  cfg$comparativo_ref %>%
    left_join(informe$indicadores %>% select(letra, establo, cuenca),
              by = "letra") %>%
    mutate(
      farm   = ifelse(letra == "O", round(establo, 2), round(establo, 1)),
      cuenca = ifelse(letra == "O", round(cuenca, 2),  round(cuenca, 1)),
      periodo = mes_label_es(informe$meta$mes_evaluado),
      cuenca_label = cfg$cuenca_label
    ) %>%
    select(ind, farm, cuenca, rec, mas_alto, periodo, cuenca_label)
}

# ---- Histórico SOPL (libro mayor mensual A..R) -------------
# Mantiene la serie publicada (semilla) y actualiza/agrega los meses
# anclados en el Informe Resumen y en la hoja Histórico del maestro.
build_historico_sopl <- function(informe, historico, seed_path, n_meses = 13) {
  seed <- if (file.exists(seed_path))
    suppressMessages(read_csv(seed_path, show_col_types = FALSE)) else tibble(ym = character())

  cols_ind <- c("A_prod_total", "B_vacas_prod", "C_vacas_seca", "D_total_vacas",
                "E_vaquillonas_paridas", "F_vacas_paridas", "G_vacas_secadas",
                "H_vacas_salidas", "I_1P_salidas", "J_mas1P_salidas",
                "K_padre_ident", "L_prom_gral", "M_prom_prod", "N_DEL",
                "N2_dias_seca", "O_interv_partos", "P_prod_305d",
                "Q_dur_campana", "R_prod_campana")
  letra_de <- c(A = 1, B = 2, C = 3, D = 4, E = 5, F = 6, G = 7, H = 8, I = 9,
                J = 10, K = 11, L = 12, M = 13, N = 14, "Ñ" = 15, O = 16,
                P = 17, Q = 18, R = 19)

  upsert <- function(ledger, ym, valores) {
    if (is.na(ym)) return(ledger)
    if (!ym %in% ledger$ym) {
      fila <- as.list(setNames(rep(NA_real_, length(cols_ind)), cols_ind))
      ledger <- bind_rows(ledger, tibble(ym = ym, !!!fila))
    }
    for (nm in names(valores)) {
      v <- valores[[nm]]
      if (!is.na(v)) ledger[[nm]][ledger$ym == ym] <- v
    }
    ledger
  }

  ledger <- seed
  ind <- informe$indicadores %>% filter(letra %in% names(letra_de))

  vals_de <- function(columna) {
    v <- setNames(rep(NA_real_, length(cols_ind)), cols_ind)
    for (i in seq_len(nrow(ind)))
      v[cols_ind[letra_de[[ind$letra[i]]]]] <- ind[[columna]][i]
    as.list(v)
  }
  ledger <- upsert(ledger, ym_of(informe$meta$mes_evaluado),  vals_de("establo"))
  ledger <- upsert(ledger, ym_of(informe$meta$mes_anterior),  vals_de("mes_anterior"))
  ledger <- upsert(ledger, ym_of(informe$meta$anio_anterior), vals_de("anio_anterior"))

  # Controles lecheros: promedios generales y de producción por mes
  for (i in seq_len(nrow(historico)))
    ledger <- upsert(ledger, ym_of(historico$fecha_control[i]),
                     list(L_prom_gral = historico$prom_gral[i],
                          M_prom_prod = historico$prom_prod[i]))

  ledger %>%
    arrange(ym) %>% tail(n_meses) %>%
    mutate(Mes = mes_label_es(as.Date(paste0(ym, "-01")))) %>%
    select(ym, Mes, all_of(cols_ind))
}
