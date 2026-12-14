# =============================================================================
# PROYECTO ESIOS | FASE 3: DESVIACIONES, PERSISTENCIA Y EPISODIOS COLECTIVOS
# CALIBRADOS A NIVEL DE EPISODIO CON BOOTSTRAP SINCRONIZADO
# =============================================================================
# Ejecutar desde la raíz del proyecto (después de 01c2 y 01d v4.1):
#   source('02_fase3_episodios_ESIOS.R', encoding = 'UTF-8')
#
# Formulación adoptada (autor, 1-dic-2026): «Detección de episodios colectivos
# con una tasa nominal de falsas alarmas calibrada mediante bootstrap
# sincronizado y evaluada empíricamente fuera de muestra».
#
# Qué hace, por etapas de la línea de acción:
#   Etapa 3. Desviación robusta de cada serie (z con mediana y MAD por serie ×
#            hora × estación, estimadas solo en 2024) + criterio de colapso.
#   Etapa 4. Persistencia m ∈ {1,2,3} h del mismo signo.
#   Etapa 5. Conteo K_t de series activas; episodios = tramos con K_t ≥ k,
#            k ∈ {2,3,4}; estadístico de episodio S = Σ K_t (masa).
#   Calibración CONJUNTA de la rejilla (m, k) a nivel de episodio:
#     (a) con B_tasas réplicas nulas se obtiene, para cada (m, k), la tasa nula
#         r_mk(s) = episodios por año con S ≥ s;
#     (b) con B_conjunto réplicas INDEPENDIENTES se fija λ' tal que el detector
#         conjunto (unión de los episodios con r_mk(S) ≤ λ' en cualquier
#         configuración) dé en promedio λ = 12 episodios falsos por año.
#     Así no se elige a posteriori la configuración que "mejor funciona": la
#     rejilla entera es el detector y su tasa nominal se calibra de una vez.
#   Réplicas nulas: bootstrap por bloques móviles circulares de L días
#     (principal L = 7), con los mismos días para las 6 series (conserva la
#     dependencia entre series y la intradiaria). Sensibilidad L ∈ {1,3,14}.
#   Evaluación empírica: número de episodios en 2025 antes del apagón (fuera de
#     muestra) frente al esperado nominal, con prueba de Poisson exacta.
#   Comparación: detector individual (k = 1) calibrado a la misma tasa.
#
# Entradas: resultados_01d_6series_v41_sin1sep/01d_predicciones_seleccionadas.rds
# Salidas:  resultados_02_fase3/ (tablas, figuras, log, episodios)
# =============================================================================

for (pq in c('data.table', 'ggplot2')) {
  if (!requireNamespace(pq, quietly = TRUE)) stop('Instale el paquete ', pq)
}
suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
source(file.path('R', 'configuracion_02_fase3_ESIOS.R'), encoding = 'UTF-8')
C <- CFG3
dir.create(C$salida, showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(C$salida, 'figuras'), showWarnings = FALSE)
LOG <- file.path(C$salida, '02_log.txt')
if (file.exists(LOG)) invisible(file.remove(LOG))
registrar <- function(...) {
  # Para qué: rastro fechado de cada paso (evidencia del trabajo).
  m <- paste0(format(Sys.time(), '%Y-%m-%d %H:%M:%S'), ' | ', paste0(...))
  cat(m, '\n'); cat(m, '\n', file = LOG, append = TRUE)
}
guardar <- function(x, nombre) fwrite(x, file.path(C$salida, nombre), bom = TRUE)
set.seed(C$semilla)
# Para qué: persistencia, episodios, réplicas nulas y tasas de cola comunes.
source(file.path('R', '02_funciones_episodios_ESIOS.R'), encoding = 'UTF-8')
registrar('Inicio de la fase 3. Entrada: ', C$entrada,
          ' (md5 ', unname(tools::md5sum(C$entrada)), ')')
saveRDS(C, file.path(C$salida, '02_configuracion_usada.rds'))

# =============================================================================
# 1. DATOS
# =============================================================================
# Para qué: residuos fuera de muestra de los modelos seleccionados en la fase 2.
p <- as.data.table(readRDS(C$entrada))
p <- p[variable %in% C$series,
       .(variable, t_utc, fecha_local_modelo, hora_modelo, observado, esperado,
         residuo, evaluable, calidad_propia, periodo)]
if (!setequal(unique(p$variable), C$series)) stop('Faltan series en la entrada')
p[, mes := as.integer(format(fecha_local_modelo, '%m'))]
p[, estacion := fifelse(mes %in% C$meses_calidos, 'calida', 'fria')]
en_calib <- function(f) f >= C$calibracion[1] & f <= C$calibracion[2]
# Para qué: una hora sirve para calibrar si es evaluable (observada, fuera de la
# cuarentena, sin incidencia) y está en el periodo de calibración.
p[, uso_calibracion := en_calib(fecha_local_modelo) & evaluable %in% TRUE &
      is.finite(residuo)]
# Para qué: una hora se puede vigilar si hay observado y esperado (incluye la
# ventana del apagón: la cuarentena solo excluía del reajuste de los modelos).
p[, vigilable := is.finite(observado) & is.finite(esperado) &
      calidad_propia == 'observado']
registrar('Filas: ', nrow(p), '; calibración: ', p[uso_calibracion == TRUE, .N],
          '; vigilables: ', p[vigilable == TRUE, .N])

# =============================================================================
# 2. ETAPA 3: ESCALAS ROBUSTAS Y DESVIACIONES INDIVIDUALES
# =============================================================================
# Para qué: que 1.000 MW de error signifiquen lo mismo en series distintas.
# Centro y escala se estiman SOLO en 2024 y quedan fijos para 2025.
esc <- p[uso_calibracion == TRUE,
         .(centro = median(residuo), escala_mad = mad(residuo), n = .N),
         by = .(variable, hora_modelo, estacion)]
esc[, piso := pmax(1, C$piso_escala_rel * median(escala_mad)), by = variable]
esc[, escala := pmax(escala_mad, piso)]
esc[, con_piso := escala_mad < piso]
guardar(esc, '02_1_escalas_por_serie_hora_estacion.csv')
registrar('Escalas: ', nrow(esc), ' grupos; con piso aplicado: ', esc[con_piso == TRUE, .N],
          '; mínimo de observaciones por grupo: ', min(esc$n))
p <- merge(p, esc[, .(variable, hora_modelo, estacion, centro, escala)],
           by = c('variable', 'hora_modelo', 'estacion'), all.x = TRUE)
p[, z := (residuo - centro) / escala]

# Para qué: criterio relativo de colapso (p. ej., eólica a cero sin previsión).
p95 <- p[uso_calibracion == TRUE, .(p95 = quantile(observado, 0.95)), by = variable]
p <- merge(p, p95, by = 'variable')
p[, colapso := variable %in% C$series_colapso &
      esperado >= C$colapso_min_esperado_rel * p95 &
      observado < C$colapso_fraccion * esperado]
# Signo de la desviación: +1 exceso, −1 defecto, 0 normal o no vigilable.
p[, signo := fifelse(vigilable & is.finite(z) & abs(z) >= C$umbral_z, as.integer(sign(z)), 0L)]
p[vigilable & colapso %in% TRUE, signo := -1L]
tab_ind <- p[vigilable == TRUE, .(horas = .N,
                                   pct_desviada = round(100 * mean(signo != 0), 2),
                                   pct_exceso = round(100 * mean(signo > 0), 2),
                                   pct_defecto = round(100 * mean(signo < 0), 2),
                                   horas_colapso = sum(colapso, na.rm = TRUE)),
             by = .(variable, en_calibracion = en_calib(fecha_local_modelo))]
guardar(tab_ind, '02_1_frecuencia_desviaciones_individuales.csv')

# Matriz horaria (horas × 6 series) de signos, ordenada en el tiempo.
S_long <- dcast(p, t_utc + fecha_local_modelo ~ variable, value.var = 'signo', fill = 0L)
setorder(S_long, t_utc)
Z_long <- dcast(p, t_utc ~ variable, value.var = 'z')
setorder(Z_long, t_utc)
E_obs <- as.matrix(S_long[, C$series, with = FALSE]); storage.mode(E_obs) <- "integer"
fechas_h <- S_long$fecha_local_modelo
t_h <- S_long$t_utc
registrar('Matriz horaria: ', nrow(E_obs), ' horas × ', ncol(E_obs), ' series')

# =============================================================================
# 3. ETAPAS 4–5: PERSISTENCIA, CONTEO K_t Y EPISODIOS
# =============================================================================
rejilla <- CJ(m = C$rejilla_m, k = C$rejilla_k)
rejilla[, conf := sprintf('m%d_k%d', m, k)]
rejilla_ind <- data.table(m = C$rejilla_m, k = 1L)[, conf := sprintf('m%d_k1', m)]


# =============================================================================
# 4. RÉPLICAS NULAS: BOOTSTRAP DE BLOQUES MÓVILES CIRCULARES DE DÍAS
# =============================================================================
# Para qué: generar años "normales" sintéticos con residuos de 2024, tomando los
# MISMOS días para las 6 series (conserva su dependencia) en bloques de L días
# consecutivos (conserva la dependencia intradiaria y de corto plazo entre días).
filas_calib <- which(en_calib(fechas_h))
dias_calib <- sort(unique(fechas_h[filas_calib]))
# Solo días completos: todas las horas de las 6 series usables para calibrar.
completos <- p[en_calib(fecha_local_modelo), .(ok = all(uso_calibracion)), by = fecha_local_modelo]
dias_calib <- intersect(dias_calib, completos[ok == TRUE, fecha_local_modelo])
dias_calib <- as.Date(dias_calib, origin = '1970-01-01')
filas_por_dia <- split(seq_along(fechas_h), fechas_h)[as.character(dias_calib)]
Nd <- length(dias_calib)
registrar('Días de calibración completos: ', Nd, ' (excluidos: ',
          length(unique(fechas_h[filas_calib])) - Nd, ')')

calibrar_lambda <- function(nulo2, B2, lam_obj) {
  # Para qué: mayor λ' cuya tasa media de episodios del detector conjunto en las
  # réplicas independientes no supere la tasa nominal objetivo.
  anios <- B2 * C$dias_replica / 365
  cand <- sort(unique(c(nulo2$r[nulo2$r <= 10 * lam_obj], 0)))
  tasa <- function(lp) {
    if (!nrow(nulo2)) return(0)
    x <- nulo2[r <= lp][order(rep, ini)]
    if (!nrow(x)) return(0)
    x[, .(n = sum(ini > shift(cummax(as.numeric(fin)), fill = -Inf) + C$fusion_hueco_h + 1L)),
      by = rep][, sum(n)] / anios
  }
  # [V3-1, revisión 2-dic] La fusión de episodios puede hacer que el número de
  # alarmas BAJE al subir λ' (dos alarmas unidas por un episodio nuevo), así que
  # la tasa no es necesariamente monótona. Para qué: no depender de esa
  # propiedad. Se evalúa la tasa en TODOS los candidatos y se toma el mayor λ'
  # anterior al primer candidato cuya tasa supera el objetivo (regla
  # conservadora: ningún λ'' <= λ' excede la tasa nominal).
  tasas <- vapply(cand, tasa, numeric(1))
  cruce <- which(tasas > lam_obj)
  lo <- if (length(cruce)) max(1L, cruce[1] - 1L) else length(cand)
  registrar(sprintf('    λ = %g: %d candidatos; descensos de la tasa al subir λ\': %d',
                    lam_obj, length(cand), sum(diff(tasas) < 0)))
  list(lambda_prima = cand[lo], tasa_nula = tasas[lo])
}

calibrar_todo <- function(L, B1, B2, rej) {
  # Para qué: calibración completa para una longitud de bloque L.
  t0 <- Sys.time()
  nulo1 <- simular(B1, L, rej)
  colas <- tasa_cola(nulo1, B1)
  nulo2 <- asignar_r(simular(B2, L, rej), colas)
  lams <- c(C$lambda_nominal, C$lambda_sensibilidad)
  cal <- rbindlist(lapply(lams, function(lm) {
    x <- calibrar_lambda(nulo2, B2, lm)
    data.table(L = L, lambda_nominal = lm, lambda_prima = x$lambda_prima,
               tasa_nula_independiente = x$tasa_nula)
  }))
  # Umbrales individuales por configuración (descriptivos): S mínimo con r <= λ.
  umb <- colas[, .(S_umbral = if (any(r <= C$lambda_nominal)) min(S[r <= C$lambda_nominal]) else NA_real_,
                   tasa_nula_total = max(r)), by = conf]
  registrar(sprintf('  Calibración L = %d días: %d + %d réplicas en %.1f min', L, B1, B2,
                    as.numeric(difftime(Sys.time(), t0, units = 'mins'))))
  list(colas = colas, cal = cal, umbrales = umb, nulo1 = nulo1, nulo2 = nulo2)
}

# =============================================================================
# 5. CALIBRACIÓN PRINCIPAL (L = 7) Y DETECTOR INDIVIDUAL DE COMPARACIÓN
# =============================================================================
registrar('Calibración principal (detector colectivo, rejilla 3 × 3)')
CAL <- calibrar_todo(C$bloque_dias_principal, C$B_tasas, C$B_conjunto, rejilla)
guardar(CAL$cal, '02_2_calibracion_detector_conjunto.csv')
guardar(CAL$umbrales[, .(conf, S_umbral, tasa_nula_total_por_anio = round(tasa_nula_total, 2))],
        '02_2_umbrales_por_configuracion_descriptivo.csv')
guardar(CAL$colas, '02_2_tasas_nulas_de_cola.csv')
# Distribución nula de duración y participación (para caracterizar).
nulo_desc <- CAL$nulo1[, .(episodios_por_anio = .N / (C$B_tasas * C$dias_replica / 365),
                           D_mediana = as.numeric(median(D)), D_p95 = as.numeric(quantile(D, 0.95)),
                           P_p95 = as.numeric(quantile(P, 0.95)), S_p95 = as.numeric(quantile(S, 0.95))), by = conf]
guardar(nulo_desc, '02_2_episodios_nulos_descripcion.csv')

if (isTRUE(C$comparar_individual)) {
  registrar('Calibración del detector individual (k = 1)')
  CAL_IND <- calibrar_todo(C$bloque_dias_principal, C$B_tasas, C$B_conjunto, rejilla_ind)
  guardar(CAL_IND$cal, '02_2_calibracion_detector_individual.csv')
}

# =============================================================================
# 6. APLICACIÓN A LOS DATOS OBSERVADOS
# =============================================================================
periodo_de <- function(f) {
  out <- rep(NA_character_, length(f))
  for (nm in names(C$periodos)) {
    rg <- C$periodos[[nm]]; out[f >= rg[1] & f <= rg[2]] <- nm
  }
  out
}
aplicar <- function(cal, rej, etiqueta, E = E_obs) {
  # Para qué: episodios observados del detector conjunto con su tasa nula.
  eps <- asignar_r(episodios_todas(E, rej), cal$colas)
  lp <- cal$cal[lambda_nominal == C$lambda_nominal, lambda_prima]
  u <- union_alarmas(eps, lp)
  if (!nrow(u)) return(u)
  A1 <- activas(E, 1L)
  u[, `:=`(
    detector = etiqueta,
    inicio_utc = t_h[ini], fin_utc = t_h[fin],
    inicio_local = format(t_h[ini], '%Y-%m-%d %H:%M', tz = C$zona_local),
    fin_local = format(t_h[fin], '%Y-%m-%d %H:%M', tz = C$zona_local),
    duracion_h = fin - ini + 1L,
    periodo = periodo_de(fechas_h[ini]))]
  # Participación: series desviadas (m = 1) en el episodio y su signo dominante.
  u[, series := vapply(seq_len(.N), function(i) {
    filas <- ini[i]:fin[i]
    s <- colSums(E[filas, , drop = FALSE] != 0L)
    sg <- colSums(E[filas, , drop = FALSE])
    nm <- C$series[s > 0]
    paste(sprintf('%s(%s%d h)', nm, ifelse(sg[s > 0] >= 0, '+', '-'), s[s > 0]), collapse = '; ')
  }, '')]
  u[, K_max := as.integer(vapply(seq_len(.N), function(i) max(rowSums(A1[ini[i]:fin[i], , drop = FALSE])), numeric(1)))]
  u[, tasa_nula_cola := round(r_min, 3)]
  u[]
}
EP <- aplicar(CAL, rejilla, 'colectivo')
guardar(EP[, .(detector, periodo, inicio_local, fin_local, duracion_h, K_max,
               tasa_nula_cola, confs, series)], '02_3_episodios_detectados_colectivo.csv')
if (isTRUE(C$comparar_individual)) {
  EPI <- aplicar(CAL_IND, rejilla_ind, 'individual')
  guardar(EPI[, .(detector, periodo, inicio_local, fin_local, duracion_h, K_max,
                  tasa_nula_cola, confs, series)], '02_3_episodios_detectados_individual.csv')
}

# =============================================================================
# 7. EVALUACIÓN EMPÍRICA: TASA OBSERVADA FRENTE A TASA NOMINAL
# =============================================================================
contar <- function(EPx, lam) {
  # Para qué: episodios por periodo frente a lo esperado bajo la tasa nominal.
  rbindlist(lapply(names(C$periodos), function(nm) {
    rg <- C$periodos[[nm]]
    dias <- length(intersect(seq(rg[1], rg[2], by = 'day'), unique(fechas_h)))
    n <- if (nrow(EPx)) EPx[periodo == nm, .N] else 0L
    esp <- lam * dias / 365
    pt <- poisson.test(n, T = dias / 365, r = lam)
    data.table(periodo = nm, dias = dias, episodios = n, esperados_nominal = round(esp, 2),
               tasa_anual_observada = round(n / (dias / 365), 1),
               IC95_inf = round(pt$conf.int[1], 1), IC95_sup = round(pt$conf.int[2], 1),
               p_valor_poisson = signif(pt$p.value, 3),
               uso = fifelse(nm == 'calibracion_2024', 'dentro de muestra',
                     fifelse(nm == 'preapagon_2025', 'FUERA DE MUESTRA (control de la tasa)',
                             'aplicación (no es control de la tasa)')))
  }))
}
EVAL <- contar(EP, C$lambda_nominal)[, detector := 'colectivo']
if (isTRUE(C$comparar_individual)) EVAL <- rbind(EVAL, contar(EPI, C$lambda_nominal)[, detector := 'individual'])
guardar(EVAL, '02_4_evaluacion_tasa_empirica.csv')
print(EVAL)

# =============================================================================
# 8. SENSIBILIDAD A LA LONGITUD DE BLOQUE
# =============================================================================
registrar('Sensibilidad a la longitud de bloque')
SENS <- rbindlist(lapply(c(C$bloques_sensibilidad, C$bloque_dias_principal), function(L) {
  cl <- if (L == C$bloque_dias_principal) CAL else
    calibrar_todo(L, C$B_sensibilidad, C$B_sensibilidad, rejilla)
  ep <- aplicar(cl, rejilla, 'colectivo')
  ev <- contar(ep, C$lambda_nominal)
  fila <- cl$cal[lambda_nominal == C$lambda_nominal, .(L, lambda_prima, tasa_nula_independiente)]
  for (nm in ev$periodo) fila[, (paste0('episodios_', nm)) := ev[periodo == nm, episodios]]
  fila
}))
guardar(SENS, '02_5_sensibilidad_longitud_bloque.csv')
print(SENS)

# =============================================================================
# 8b. SENSIBILIDAD: ESCALAS MÓVILES (RECALIBRACIÓN MENSUAL) [1-dic-2026]
# =============================================================================
# Para qué: comprobar si el exceso de alarmas fuera de muestra se debe a que las
# escalas fijas de 2024 no siguen el crecimiento de 2025 (FV y demanda).
# Desde enero de 2025, cada mes se vuelven a estimar centro y escala con los
# 12 meses anteriores (solo horas evaluables: sin cuarentena ni incidencias).
# La distribución nula (residuos estandarizados de 2024) y λ' NO cambian.
# Es una SENSIBILIDAD prevista en la línea de acción (7-nov-2026); el detector
# principal sigue siendo el de escalas fijas.
if (isTRUE(C$escalas_moviles$activar)) {
  registrar('Sensibilidad: escalas móviles (', C$escalas_moviles$meses_ventana, ' meses)')
  p[, mes_ini := as.Date(format(fecha_local_modelo, '%Y-%m-01'))]
  meses_mov <- sort(unique(p[fecha_local_modelo >= C$escalas_moviles$desde, mes_ini]))
  p[, `:=`(centro_mov = centro, escala_mov = escala)]
  esc_mov_todas <- list()
  for (mi in seq_along(meses_mov)) {
    M <- meses_mov[mi]
    desde <- seq(M, by = paste0('-', C$escalas_moviles$meses_ventana, ' months'), length.out = 2)[2]
    ventana <- p[fecha_local_modelo >= desde & fecha_local_modelo < M &
                   evaluable %in% TRUE & is.finite(residuo)]
    e <- ventana[, .(centro_m = median(residuo), escala_mad = mad(residuo), n = .N),
                 by = .(variable, hora_modelo, estacion)]
    e[, piso := pmax(1, C$piso_escala_rel * median(escala_mad)), by = variable]
    e[, escala_m := pmax(escala_mad, piso)]
    esc_mov_todas[[mi]] <- e[, mes := M]
    p[e, on = .(variable, hora_modelo, estacion), `:=`(centro_mov = fifelse(mes_ini == M, i.centro_m, centro_mov),
                                                      escala_mov = fifelse(mes_ini == M, i.escala_m, escala_mov))]
  }
  guardar(rbindlist(esc_mov_todas), '02_6_escalas_moviles_por_mes.csv')
  p[, z_mov := (residuo - centro_mov) / escala_mov]
  p[, signo_mov := fifelse(vigilable & is.finite(z_mov) & abs(z_mov) >= C$umbral_z,
                           as.integer(sign(z_mov)), 0L)]
  p[vigilable & colapso %in% TRUE, signo_mov := -1L]
  S_mov <- dcast(p, t_utc ~ variable, value.var = 'signo_mov', fill = 0L)
  setorder(S_mov, t_utc)
  stopifnot(identical(S_mov$t_utc, t_h))
  E_mov <- as.matrix(S_mov[, C$series, with = FALSE]); storage.mode(E_mov) <- 'integer'
  tab_mov <- p[vigilable == TRUE, .(pct_desviada_fija = round(100 * mean(signo != 0), 2),
                                    pct_desviada_movil = round(100 * mean(signo_mov != 0), 2)),
               by = .(variable, periodo = periodo_de(fecha_local_modelo))][order(variable, periodo)]
  guardar(tab_mov, '02_6_desviaciones_fija_vs_movil.csv')
  EP_mov <- aplicar(CAL, rejilla, 'colectivo_escalas_moviles', E = E_mov)
  guardar(EP_mov[, .(detector, periodo, inicio_local, fin_local, duracion_h, K_max,
                     tasa_nula_cola, confs, series)], '02_6_episodios_colectivo_escalas_moviles.csv')
  EVAL_mov <- contar(EP_mov, C$lambda_nominal)[, detector := 'colectivo_escalas_moviles']
  if (isTRUE(C$comparar_individual)) {
    EPI_mov <- aplicar(CAL_IND, rejilla_ind, 'individual_escalas_moviles', E = E_mov)
    guardar(EPI_mov[, .(detector, periodo, inicio_local, fin_local, duracion_h, K_max,
                        tasa_nula_cola, confs, series)], '02_6_episodios_individual_escalas_moviles.csv')
    EVAL_mov <- rbind(EVAL_mov, contar(EPI_mov, C$lambda_nominal)[, detector := 'individual_escalas_moviles'])
  }
  guardar(EVAL_mov, '02_6_evaluacion_tasa_escalas_moviles.csv')
  print(EVAL_mov)
}

# =============================================================================
# 9. FIGURAS
# =============================================================================
K1 <- rowSums(activas(E_obs, 1L)); K2 <- rowSums(activas(E_obs, 2L))
serieK <- data.table(t_utc = t_h, fecha = fechas_h, K_m1 = K1, K_m2 = K2)
saveRDS(serieK, file.path(C$salida, '02_serie_Kt.rds'))
marcar <- function(EPx, desde, hasta) {
  if (!nrow(EPx)) return(EPx)
  EPx[inicio_utc <= as.POSIXct(paste(hasta, '23:59'), tz = 'UTC') &
        fin_utc >= as.POSIXct(paste(desde, '00:00'), tz = 'UTC')]
}
fig_K <- function(desde, hasta, nombre, titulo) {
  d <- serieK[fecha >= as.Date(desde) & fecha <= as.Date(hasta)]
  e <- marcar(EP, desde, hasta)
  g <- ggplot(d, aes(t_utc, K_m2)) +
    { if (nrow(e)) geom_rect(data = e, inherit.aes = FALSE,
                             aes(xmin = inicio_utc, xmax = fin_utc + 3600, ymin = -Inf, ymax = Inf),
                             fill = '#d95f02', alpha = 0.25) } +
    geom_step(colour = 'grey20') +
    scale_y_continuous(limits = c(0, 6), breaks = 0:6) +
    labs(x = NULL, y = expression(K[t] ~ '(persistencia 2 h)'), title = titulo,
         subtitle = 'Sombreado: episodios del detector colectivo (tasa nominal 12 falsas alarmas/año)') +
    theme_minimal(base_size = 11)
  ggsave(file.path(C$salida, 'figuras', nombre), g, width = 10, height = 3.6, dpi = 150)
}
fig_K('2025-04-20', '2025-05-20', '02_K_apagon.png', 'Conteo colectivo alrededor del apagón (28-abr-2025)')
fig_K('2024-03-25', '2025-12-31', '02_K_periodo_completo.png', 'Conteo colectivo 2024–2025')
# Tasas nulas de cola por configuración.
g <- ggplot(CAL$colas, aes(S, r, colour = conf)) + geom_step() +
  geom_hline(yintercept = C$lambda_nominal, linetype = 2) +
  scale_y_log10() + scale_x_log10() +
  labs(x = 'Masa del episodio S (suma de K_t)', y = 'Episodios nulos por año con masa >= S',
       colour = 'Configuración', title = 'Distribución nula a nivel de episodio (bootstrap sincronizado, L = 7)') +
  theme_minimal(base_size = 11)
ggsave(file.path(C$salida, 'figuras', '02_tasas_nulas_de_cola.png'), g, width = 9, height = 5, dpi = 150)
# Episodios por mes.
if (nrow(EP)) {
  em <- EP[, .N, by = .(mes = as.Date(format(t_h[ini], '%Y-%m-01')))]
  g <- ggplot(em, aes(mes, N)) + geom_col(fill = '#1b9e77') +
    geom_hline(yintercept = C$lambda_nominal / 12, linetype = 2) +
    labs(x = NULL, y = 'Episodios', title = 'Episodios colectivos por mes',
         subtitle = 'Línea: tasa nominal (1 al mes)') + theme_minimal(base_size = 11)
  ggsave(file.path(C$salida, 'figuras', '02_episodios_por_mes.png'), g, width = 9, height = 4, dpi = 150)
}

# =============================================================================
# 10. RESUMEN
# =============================================================================
lp <- CAL$cal[lambda_nominal == C$lambda_nominal]
res <- c('# Fase 3: resumen de la corrida', '',
  'Formulación: detección de episodios colectivos con una tasa nominal de falsas alarmas',
  'calibrada mediante bootstrap sincronizado y evaluada empíricamente fuera de muestra.', '',
  sprintf('- Días de calibración completos (2024): %d', Nd),
  sprintf('- Rejilla evaluada conjuntamente: m ∈ {%s}, k ∈ {%s}; |z| >= %.1f',
          paste(C$rejilla_m, collapse = ','), paste(C$rejilla_k, collapse = ','), C$umbral_z),
  sprintf('- Bloques de %d días; %d + %d réplicas independientes', C$bloque_dias_principal,
          C$B_tasas, C$B_conjunto),
  sprintf('- Tasa nominal: %d episodios falsos/año; λ\' = %.3f; tasa en réplicas independientes = %.2f/año',
          C$lambda_nominal, lp$lambda_prima, lp$tasa_nula_independiente), '',
  '## Evaluación empírica (detector colectivo)')
for (i in seq_len(nrow(EVAL[detector == 'colectivo']))) with(EVAL[detector == 'colectivo'][i], res <<- c(res,
  sprintf('- %s (%s): %d episodios; esperados %.1f; tasa %.1f/año [IC95 %.1f–%.1f]; p = %s',
          periodo, uso, episodios, esperados_nominal, tasa_anual_observada, IC95_inf, IC95_sup, p_valor_poisson)))
if (exists('EVAL_mov')) {
  res <- c(res, '', '## Sensibilidad: escalas móviles (12 meses, recalibración mensual desde 2025)')
  for (i in seq_len(nrow(EVAL_mov[detector == 'colectivo_escalas_moviles']))) with(
    EVAL_mov[detector == 'colectivo_escalas_moviles'][i], res <<- c(res,
    sprintf('- %s: %d episodios; esperados %.1f; tasa %.1f/año [IC95 %.1f–%.1f]; p = %s',
            periodo, episodios, esperados_nominal, tasa_anual_observada, IC95_inf, IC95_sup, p_valor_poisson)))
}
writeLines(res, file.path(C$salida, '02_resumen.md'))
# Para qué: objetos que necesita la validación (mismo detector y mismas réplicas).
Z_obs <- as.matrix(Z_long[, C$series, with = FALSE])
COL_long <- dcast(p, t_utc ~ variable, value.var = 'colapso', fill = FALSE)
setorder(COL_long, t_utc)
COL_obs <- as.matrix(COL_long[, C$series, with = FALSE]) & TRUE
VIG_long <- dcast(p, t_utc ~ variable, value.var = 'vigilable', fill = FALSE)
setorder(VIG_long, t_utc)
VIG_obs <- as.matrix(VIG_long[, C$series, with = FALSE]) & TRUE
obj <- list(C = C, t_h = t_h, fechas_h = fechas_h, E_obs = E_obs, Z_obs = Z_obs,
            COL_obs = COL_obs, VIG_obs = VIG_obs, dias_calib = dias_calib,
            filas_por_dia = filas_por_dia, Nd = Nd, rejilla = rejilla,
            colas = CAL$colas, cal = CAL$cal, EP = EP)
if (isTRUE(C$comparar_individual)) obj <- c(obj, list(rejilla_ind = rejilla_ind,
  colas_ind = CAL_IND$colas, cal_ind = CAL_IND$cal, EPI = EPI))
if (exists('E_mov')) {
  Zm <- dcast(p, t_utc ~ variable, value.var = 'z_mov'); setorder(Zm, t_utc)
  obj <- c(obj, list(E_mov = E_mov, Z_mov = as.matrix(Zm[, C$series, with = FALSE]),
                     EP_mov = EP_mov, EPI_mov = if (exists('EPI_mov')) EPI_mov else NULL))
}
saveRDS(obj, file.path(C$salida, '02_objetos_para_validacion.rds'))
writeLines(capture.output(sessionInfo()), file.path(C$salida, '02_sesion_R.txt'))
registrar('Fin de la fase 3')
