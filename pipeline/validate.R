# ============================================================
# pipeline/validate.R — Controles de calidad de las salidas
# Reglas "hard" detienen el pipeline; las "soft" solo advierten.
# ============================================================

validar_salidas <- function(out, src, fecha_ref, fin_datos, cfg) {
  problemas <- character()
  avisos    <- character()
  hard <- function(cond, msg) if (!isTRUE(cond)) problemas <<- c(problemas, msg)
  soft <- function(cond, msg) if (!isTRUE(cond)) avisos    <<- c(avisos, msg)

  v <- out$vacas; k <- out$kpis; r <- out$recria; m <- out$metricas

  # -- Estructura mínima
  hard(nrow(v) >= cfg$rango_vacas[1] && nrow(v) <= cfg$rango_vacas[2],
       sprintf("vacas_maestro: %d filas (esperado %d–%d)", nrow(v),
               cfg$rango_vacas[1], cfg$rango_vacas[2]))
  hard(!any(duplicated(v$vaca_id)), "vacas_maestro: IDs duplicados")
  hard(nrow(r) >= cfg$min_recria,
       sprintf("recria_maestro: %d filas (esperado ≥ %d)", nrow(r), cfg$min_recria))
  hard(all(c("ORDEÑO", "SECA") %in% v$categoria_principal),
       "vacas_maestro: faltan categorías ORDEÑO/SECA")

  # -- Coherencia de fechas y DEL
  soft(mean(is.na(v$del)) < 0.2,
       sprintf("DEL faltante en %.0f%% de las vacas", 100 * mean(is.na(v$del))))
  del_chk <- v %>%
    inner_join(src$prod2 %>% select(vaca_id, del_dp), by = "vaca_id") %>%
    filter(!is.na(del), !is.na(del_dp))
  if (nrow(del_chk) > 20) {
    desv <- median(abs(del_chk$del - del_chk$del_dp))
    soft(desv <= 7, sprintf(
      "DEL maestro vs DairyPlan difiere (mediana %d d): revisar fecha de referencia", desv))
  }
  soft(all(v$del <= 800, na.rm = TRUE), "DEL > 800 días en alguna vaca")

  # -- KPIs
  kvv <- function(nm) k$valor[k$indicador == nm][1]
  hard(abs(kvv("PCT_ORDENO") + kvv("PCT_SECA") - 100) < 0.5,
       "KPIs: PCT_ORDENO + PCT_SECA ≠ 100")
  for (nm in grep("^PCT_", k$indicador, value = TRUE)) {
    val <- kvv(nm)
    soft(is.na(val) || (val >= 0 && val <= 100), sprintf("KPI %s fuera de 0–100", nm))
  }
  soft(kvv("N_GESTANTES") >= nrow(src$gestantes),
       "N_GESTANTES menor que las filas del reporte de gestantes")

  # -- Métricas mensuales: la proyección debe cubrir meses futuros
  ref_ym <- format(fecha_ref, "%Y-%m")
  soft(sum(m$n_partos_proximos[m$mes_label > ref_ym]) > 0,
       "metricas_mensuales: sin partos proyectados a futuro")
  soft(sum(m$n_partos[m$mes_label <= ref_ym]) > 0,
       "metricas_mensuales: sin partos históricos")

  # -- Cobertura del maestro
  sin_maestro <- setdiff(v$vaca_id, src$maestro$vaca_id)
  soft(length(sin_maestro) <= 0.1 * nrow(v), sprintf(
    "%d vacas del hato actual no están en el maestro SOPL (%s...)",
    length(sin_maestro), paste(head(sin_maestro, 5), collapse = ",")))

  list(problemas = problemas, avisos = avisos)
}
