# =============================================================================
# PROYECTO ESIOS | VALIDACIÓN (ETAPA 6), PASO 3b
# =============================================================================
# Ejecutar desde la raíz del proyecto, después de 02 (fase 3) y 03a:
#   source('03b_validacion_ESIOS.R', encoding = 'UTF-8')
#
# Protocolo cerrado el 1-dic-2026 (decisiones del autor):
#   - Coincidencia evento–episodio: intervalo documentado (días locales completos)
#     como criterio principal; ±12 h como sensibilidad.
#   - Series esperadas = hipótesis: la concordancia se informa, no decide aciertos.
#   - Eventos que coinciden con controles (festivos, puentes, Navidad, cambios de
#     hora) se informan aparte.
#   - Una alarma en un control es «alarma en control», no falsa alarma confirmada.
#   - Episodios sin evento ni control = «no explicados»: cota superior de la tasa
#     de falsas alarmas, no falsas alarmas confirmadas.
#   - Solo el apagón es anomalía eléctrica confirmada; el resto son coincidencias
#     meteorológicas.
#   - Comparabilidad: MVCAPA y CAPA (paquete anomaly) sobre los mismos z, con la
#     penalización escalada (κ) y calibrada con el MISMO bootstrap sincronizado
#     (bloques de 7 días) hasta 12 episodios/año; segmentos fusionados en
#     episodios con la misma regla (huecos <= 1 h). El detector individual ya está
#     calibrado igual en la fase 3.
#   - Perturbaciones inyectadas: 1, 2, 4 y 6 series; 2, 4 y 6 escalas (MAD);
#     3, 6 y 24 h; patrones simultáneo y escalonado (1–2 h entre series);
#     100 réplicas por combinación, en días de 2025 antes del apagón.
#
# Entradas: resultados_02_fase3/02_objetos_para_validacion.rds,
#           catalogo_eventos_2024_2025_v3.csv,
#           resultados_03_validacion/03a_controles_negativos_2024_2025.csv
# Salidas:  resultados_03_validacion/03b_*.csv, figuras y resumen
# =============================================================================
for (pq in c('data.table', 'ggplot2', 'anomaly', 'changepoint')) {
  if (!requireNamespace(pq, quietly = TRUE)) stop('Instale el paquete ', pq)
}
suppressPackageStartupMessages({
  library(data.table); library(ggplot2); library(anomaly); library(changepoint)
})

CFGV <- list(
  objetos   = 'resultados_02_fase3/02_objetos_para_validacion.rds',
  catalogo  = 'catalogo_eventos_2024_2025_v3.csv',
  controles = 'resultados_03_validacion/03a_controles_negativos_2024_2025.csv',
  salida    = 'resultados_03_validacion',
  holgura_sens_h = 12,
  apagon_utc = as.POSIXct('2025-04-28 10:33:00', tz = 'UTC'),
  ventana_apagon = as.Date(c('2025-04-28', '2025-05-10')),
  # Benchmarks (anomaly): cambios de media en z, segmentos de 2 a 48 h.
  capa_min_seg = 2L, capa_max_seg = 48L,
  B_capa = 200L, kappa_rango = c(0.25, 64), iter_biseccion = 12L,
  # Perturbaciones inyectadas.
  iny_series = c(1L, 2L, 4L, 6L), iny_delta = c(2, 4, 6), iny_dur = c(3L, 6L, 24L),
  iny_patrones = c('simultaneo', 'escalonado'), iny_reps = 100L, iny_margen_h = 72L,
  iny_periodo = as.Date(c('2025-01-01', '2025-04-27')),
  semilla = 20261202L
)
V <- CFGV
dir.create(file.path(V$salida, 'figuras'), showWarnings = FALSE, recursive = TRUE)
LOG <- file.path(V$salida, '03b_log.txt')
if (file.exists(LOG)) invisible(file.remove(LOG))
registrar <- function(...) {
  m <- paste0(format(Sys.time(), '%Y-%m-%d %H:%M:%S'), ' | ', paste0(...))
  cat(m, '\n'); cat(m, '\n', file = LOG, append = TRUE)
}
guardar <- function(x, nombre) fwrite(x, file.path(V$salida, nombre), bom = TRUE)
set.seed(V$semilla)
registrar('Inicio de la validación 3b')

# =============================================================================
# 1. OBJETOS DE LA FASE 3 (mismo detector, mismas réplicas)
# =============================================================================
O <- readRDS(V$objetos)
C <- O$C
invisible(list2env(O[c('t_h', 'fechas_h', 'E_obs', 'Z_obs', 'COL_obs', 'VIG_obs', 'filas_por_dia',
             'Nd', 'rejilla', 'colas', 'rejilla_ind', 'colas_ind')], envir = environment()))
source(file.path('R', '02_funciones_episodios_ESIOS.R'), encoding = 'UTF-8')
lp_col <- O$cal[lambda_nominal == C$lambda_nominal, lambda_prima]
lp_ind <- O$cal_ind[lambda_nominal == C$lambda_nominal, lambda_prima]
n_h <- nrow(E_obs); S <- C$series; p_ser <- length(S)
registrar('Horas: ', n_h, '; λ\' colectivo = ', lp_col, '; individual = ', lp_ind)

signos_de <- function(Z, COL, VIG) {
  # Para qué: misma regla que la fase 3 (|z| >= umbral o colapso) para matrices nuevas.
  E <- ifelse(VIG & is.finite(Z) & abs(Z) >= C$umbral_z, sign(Z), 0)
  E[VIG & COL] <- -1
  storage.mode(E) <- 'integer'; E
}
COL_obs[is.na(COL_obs)] <- FALSE; VIG_obs[is.na(VIG_obs)] <- FALSE
# Control de coherencia: la regla reproduce exactamente las desviaciones de la fase 3.
stopifnot(all(signos_de(Z_obs, COL_obs, VIG_obs) == E_obs))

# =============================================================================
# 2. DETECTORES (todos devuelven episodios: ini, fin en índices horarios)
# =============================================================================
det_colectivo <- function(E) union_alarmas(asignar_r(episodios_todas(E, rejilla), colas), lp_col)
det_individual <- function(E) union_alarmas(asignar_r(episodios_todas(E, rejilla_ind), colas_ind), lp_ind)

fusionar <- function(ini, fin, g = C$fusion_hueco_h) {
  # Para qué: misma regla de episodio para todos los métodos (huecos <= g h).
  if (!length(ini)) return(data.table(ini = integer(), fin = integer()))
  d <- data.table(ini = as.integer(ini), fin = as.integer(fin))[order(ini)]
  d[, grupo := cumsum(ini > shift(cummax(as.numeric(fin)), fill = -Inf) + g + 1L)]
  d[, .(ini = min(ini), fin = max(fin)), by = grupo][, grupo := NULL][]
}
# Penalizaciones por defecto de anomaly para n = 1 año de horas (como en las réplicas).
n_pen <- C$dias_replica * 24L
beta_mv  <- anomaly:::compute_beta(NULL, 'mean', n_pen, p_ser, 0L, V$capa_max_seg, V$capa_min_seg)
btil_mv  <- 3 * log(n_pen * p_ser)
beta_uni <- anomaly:::compute_beta(NULL, 'mean', n_pen, 1L, 0L, V$capa_max_seg, V$capa_min_seg)[1]  # escalar (constante en la longitud)
btil_uni <- 3 * log(n_pen)
z_capa <- function(Z) { Z[!is.finite(Z)] <- 0; Z }   # horas no vigilables: neutras
det_mvcapa <- function(Z, kappa) {
  r <- capa(z_capa(Z), beta = kappa * beta_mv, beta_tilde = kappa * btil_mv, type = 'mean',
            min_seg_len = V$capa_min_seg, max_seg_len = V$capa_max_seg)
  ca <- collective_anomalies(r); pa <- point_anomalies(r)
  fusionar(c(ca$start, pa$location), c(ca$end, pa$location))
}
det_capa <- function(Z, kappa) {
  Z <- z_capa(Z); ini <- integer(); fin <- integer()
  for (j in seq_len(ncol(Z))) {
    r <- capa(Z[, j], beta = kappa * beta_uni, beta_tilde = kappa * btil_uni, type = 'mean',
              min_seg_len = V$capa_min_seg, max_seg_len = V$capa_max_seg)
    ca <- collective_anomalies(r); pa <- point_anomalies(r)
    ini <- c(ini, ca$start, pa$location); fin <- c(fin, ca$end, pa$location)
  }
  fusionar(ini, fin)
}

# =============================================================================
# 3. CALIBRACIÓN DE MVCAPA Y CAPA CON EL MISMO BOOTSTRAP (12 episodios/año)
# =============================================================================
# Para qué: comparar todos los métodos con el mismo presupuesto nominal.
registrar('Calibración de κ para MVCAPA y CAPA (', V$B_capa, ' réplicas, L = ',
          C$bloque_dias_principal, ' días)')
reps_idx <- lapply(seq_len(V$B_capa), function(b) replica(C$bloque_dias_principal))
tasa_metodo <- function(f, kappa) {
  n_ep <- vapply(reps_idx, function(ix) nrow(f(Z_obs[ix, , drop = FALSE], kappa)), 1L)
  sum(n_ep) / (V$B_capa * C$dias_replica / 365)
}
calibrar_kappa <- function(f, etiqueta) {
  lo <- log(V$kappa_rango[1]); hi <- log(V$kappa_rango[2])
  for (it in seq_len(V$iter_biseccion)) {
    mid <- (lo + hi) / 2
    if (tasa_metodo(f, exp(mid)) > C$lambda_nominal) lo <- mid else hi <- mid
  }
  k <- exp(hi); tz <- tasa_metodo(f, k)
  registrar(sprintf('  %s: κ = %.3f; tasa nula = %.2f episodios/año', etiqueta, k, tz))
  data.table(metodo = etiqueta, kappa = k, tasa_nula = tz)
}
KAP <- rbind(calibrar_kappa(det_mvcapa, 'MVCAPA'), calibrar_kappa(det_capa, 'CAPA'))
# Comprobación con réplicas independientes.
reps_idx <- lapply(seq_len(V$B_capa), function(b) replica(C$bloque_dias_principal))
KAP[, tasa_nula_independiente := c(tasa_metodo(det_mvcapa, kappa[1]), tasa_metodo(det_capa, kappa[2]))]
guardar(KAP, '03b_1_calibracion_kappa_mvcapa_capa.csv')
k_mv <- KAP[metodo == 'MVCAPA', kappa]; k_ca <- KAP[metodo == 'CAPA', kappa]

# =============================================================================
# 4. EPISODIOS OBSERVADOS POR MÉTODO Y VARIANTE DE ESCALA
# =============================================================================
E_mov <- O$E_mov; Z_mov <- O$Z_mov
metodos <- list(
  list(metodo = 'colectivo', escala = 'fija', f = function() det_colectivo(E_obs)),
  list(metodo = 'individual', escala = 'fija', f = function() det_individual(E_obs)),
  list(metodo = 'MVCAPA', escala = 'fija', f = function() det_mvcapa(Z_obs, k_mv)),
  list(metodo = 'CAPA', escala = 'fija', f = function() det_capa(Z_obs, k_ca)))
if (!is.null(E_mov)) metodos <- c(metodos, list(
  list(metodo = 'colectivo', escala = 'movil', f = function() det_colectivo(E_mov)),
  list(metodo = 'individual', escala = 'movil', f = function() det_individual(E_mov)),
  list(metodo = 'MVCAPA', escala = 'movil', f = function() det_mvcapa(Z_mov, k_mv)),
  list(metodo = 'CAPA', escala = 'movil', f = function() det_capa(Z_mov, k_ca))))
EPS <- rbindlist(lapply(metodos, function(m) {
  e <- m$f()
  if (!nrow(e)) return(NULL)
  e <- e[, .(ini, fin)]
  E_use <- if (m$escala == 'fija') E_obs else E_mov
  e[, `:=`(metodo = m$metodo, escala = m$escala,
           inicio_utc = t_h[ini], fin_utc = t_h[fin] + 3600,
           duracion_h = fin - ini + 1L,
           series = vapply(seq_len(.N), function(i) {
             s <- colSums(E_use[ini[i]:fin[i], , drop = FALSE] != 0L)
             paste(S[s > 0], collapse = ';') }, ''),
           K_max = vapply(seq_len(.N), function(i)
             max(rowSums(E_use[ini[i]:fin[i], , drop = FALSE] != 0L)), numeric(1)))]
}))
registrar('Episodios observados: ', paste(EPS[, .N, by = .(metodo, escala)][, sprintf('%s/%s=%d', metodo, escala, N)], collapse = '; '))

# =============================================================================
# 5. EVENTOS, CONTROLES Y CLASIFICACIÓN DE EPISODIOS
# =============================================================================
ev <- fread(V$catalogo, encoding = 'UTF-8')
ev <- ev[!grepl('^excluido', uso_validacion)]
a_utc <- function(d, h) { x <- as.POSIXct(paste(d, h), tz = C$zona_local); attr(x, 'tzone') <- 'UTC'; x }
ev[, `:=`(w_ini = a_utc(inicio_local, '00:00:00'), w_fin = a_utc(fin_local, '23:59:59'))]
ct <- fread(V$controles, encoding = 'UTF-8')
ct[, `:=`(c_ini = a_utc(fecha, '00:00:00'), c_fin = a_utc(fecha, '23:59:59'))]
# Para qué: marcar los eventos que coinciden con algún control (se informan aparte).
wi <- ev$w_ini; wf <- ev$w_fin
ev[, con_control := vapply(seq_along(wi), function(i)
  ct[c_ini <= wf[i] & c_fin >= wi[i], .N] > 0, logical(1))]
hip <- function(x) {
  # Para qué: nombres de las series de la hipótesis («eolica(+); solar(-)» → eolica, solar).
  if (grepl('todas', x)) return(S)
  y <- trimws(sub('\\(.*', '', strsplit(x, ';')[[1]])); y[y %in% S]
}

coincide <- function(EPx, h) {
  # Para qué: para cada evento y método, ¿algún episodio se solapa con la ventana?
  rbindlist(lapply(seq_len(nrow(ev)), function(i) {
    w0 <- ev$w_ini[i] - h * 3600; w1 <- ev$w_fin[i] + h * 3600
    EPx[, {
      d <- .SD[inicio_utc <= w1 & fin_utc >= w0]
      ser <- unique(unlist(strsplit(d$series, ';')))
      hs <- hip(ev$hipotesis_series[i])
      .(detectado = nrow(d) > 0, n_episodios = nrow(d),
        K_max = if (nrow(d)) max(d$K_max) else NA_real_,
        series_participantes = paste(ser, collapse = ';'),
        concordancia_hipotesis = if (nrow(d) && length(hs)) round(mean(hs %in% ser), 2) else NA_real_,
        primer_inicio_utc = if (nrow(d)) min(d$inicio_utc) else as.POSIXct(NA))
    }, by = .(metodo, escala)][, `:=`(evento_id = ev$evento_id[i], nombre_evento = ev$nombre_evento[i],
                                       uso_validacion = ev$uso_validacion[i],
                                       con_control = ev$con_control[i], criterio = ifelse(h == 0, 'principal', sprintf('+-%dh', h)))]
  }))
}
EVD <- rbind(coincide(EPS, 0), coincide(EPS, V$holgura_sens_h))
guardar(EVD, '03b_3_eventos_detectados_por_metodo.csv')

# Clasificación de cada episodio (criterio principal).
periodo_de <- function(f) {
  out <- rep(NA_character_, length(f))
  for (nm in names(C$periodos)) { rg <- C$periodos[[nm]]; out[f >= rg[1] & f <= rg[2]] <- nm }
  out
}
EPS[, periodo := periodo_de(as.Date(format(inicio_utc, tz = C$zona_local)))]
clase_ep <- function(i0, i1) {
  ap <- a_utc(V$ventana_apagon[1], '00:00:00'); ap1 <- a_utc(V$ventana_apagon[2], '23:59:59')
  if (i0 <= ap1 && i1 >= ap) return('apagon')
  e <- ev[w_ini <= i1 & w_fin >= i0]
  if (nrow(e)) {
    if (any(e$uso_validacion == 'candidato_sistema')) return('evento_sistema')
    if (any(e$uso_validacion == 'candidato_regional')) return('evento_regional')
    return('evento_contexto_2024')
  }
  if (ct[c_ini <= i1 & c_fin >= i0, .N] > 0) return('alarma_en_control')
  'no_explicado'
}
EPS[, clase := vapply(seq_len(.N), function(i) clase_ep(inicio_utc[i], fin_utc[i]), '')]
guardar(EPS[, .(metodo, escala, periodo, clase,
                inicio_local = format(inicio_utc, '%Y-%m-%d %H:%M', tz = C$zona_local),
                fin_local = format(fin_utc - 3600, '%Y-%m-%d %H:%M', tz = C$zona_local),
                duracion_h, K_max, series)], '03b_2_episodios_por_metodo_clasificados.csv')

dias_per <- sapply(C$periodos, function(rg) length(intersect(seq(rg[1], rg[2], by = 'day'), unique(fechas_h))))
CLS <- EPS[, .N, by = .(metodo, escala, periodo, clase)]
CLS <- dcast(CLS, metodo + escala + periodo ~ clase, value.var = 'N', fill = 0)
for (cc in c('apagon', 'evento_sistema', 'evento_regional', 'evento_contexto_2024',
             'alarma_en_control', 'no_explicado')) if (!cc %in% names(CLS)) CLS[, (cc) := 0L]
CLS[, dias := dias_per[periodo]]
CLS[, total := apagon + evento_sistema + evento_regional + evento_contexto_2024 + alarma_en_control + no_explicado]
CLS[, `:=`(tasa_total_anual = round(total / (dias / 365), 1),
           cota_sup_falsas_anual = round(no_explicado / (dias / 365), 1))]
setcolorder(CLS, c('metodo', 'escala', 'periodo', 'dias', 'total'))
guardar(CLS[order(escala, periodo, metodo)], '03b_5_clasificacion_episodios.csv')

# Métricas resumen por método (criterio principal y sensibilidad).
cp_ic <- function(x, n) if (n == 0) c(NA, NA) else round(binom.test(x, n)$conf.int, 2)
RES <- EVD[, {
  ap <- .SD[uso_validacion == 'positivo_confirmado']
  sis <- .SD[uso_validacion == 'candidato_sistema' & !con_control]
  sis_c <- .SD[uso_validacion == 'candidato_sistema' & con_control]
  reg <- .SD[uso_validacion == 'candidato_regional']
  ic <- cp_ic(sum(sis$detectado), nrow(sis))
  .(apagon_detectado = ap$detectado[1],
    apagon_retraso_h = if (isTRUE(ap$detectado[1]))
      round(as.numeric(difftime(ap$primer_inicio_utc[1], trunc(V$apagon_utc, 'hours'), units = 'hours')), 1) else NA_real_,
    apagon_K_max = ap$K_max[1],
    sistema_detectados = sprintf('%d/%d', sum(sis$detectado), nrow(sis)),
    sistema_IC95 = sprintf('%.2f-%.2f', ic[1], ic[2]),
    sistema_con_control_detectados = sprintf('%d/%d', sum(sis_c$detectado), nrow(sis_c)),
    regionales_detectados = sprintf('%d/%d', sum(reg$detectado), nrow(reg)),
    concordancia_media_hipotesis = round(mean(.SD[detectado == TRUE & uso_validacion != 'contexto_calibracion',
                                                   concordancia_hipotesis], na.rm = TRUE), 2))
}, by = .(criterio, metodo, escala)]
# Añadir duración del episodio del apagón y clasificación (principal).
dur_ap <- EPS[clase == 'apagon', .(apagon_duracion_h = max(duracion_h), episodios_ventana_apagon = .N), by = .(metodo, escala)]
RES <- merge(RES, dur_ap, by = c('metodo', 'escala'), all.x = TRUE)
fp <- CLS[periodo == 'preapagon_2025', .(metodo, escala, preapagon_total = total,
                                         preapagon_en_control = alarma_en_control,
                                         preapagon_no_explicados = no_explicado,
                                         preapagon_cota_sup_anual = cota_sup_falsas_anual)]
RES <- merge(RES, fp, by = c('metodo', 'escala'), all.x = TRUE)
guardar(RES[order(criterio, escala, metodo)], '03b_4_resumen_metricas.csv')
print(RES[criterio == 'principal'])

# =============================================================================
# 6. PERTURBACIONES INYECTADAS (escalas fijas; colectivo, individual, MVCAPA, CAPA)
# =============================================================================
registrar('Perturbaciones inyectadas')
cand <- which(fechas_h >= V$iny_periodo[1] & fechas_h <= V$iny_periodo[2])
celdas <- CJ(k = V$iny_series, delta = V$iny_delta, D = V$iny_dur, patron = V$iny_patrones)
celdas <- celdas[!(k == 1L & patron == 'escalonado')]
solapa <- function(e, a, b) nrow(e) > 0 && any(e$ini <= b & e$fin >= a)
correr <- function(Eseg, Zseg, a, b) c(
  colectivo = solapa(det_colectivo(Eseg), a, b),
  individual = solapa(det_individual(Eseg), a, b),
  MVCAPA = solapa(det_mvcapa(Zseg, k_mv), a, b),
  CAPA = solapa(det_capa(Zseg, k_ca), a, b))
t0 <- Sys.time()
INY <- rbindlist(lapply(seq_len(nrow(celdas)), function(ci) {
  ce <- celdas[ci]
  rbindlist(lapply(seq_len(V$iny_reps), function(r) {
    ser <- sample(p_ser, ce$k); sg <- sample(c(-1, 1), ce$k, replace = TRUE)
    off <- if (ce$patron == 'escalonado') c(0L, cumsum(sample(1:2, ce$k - 1L, replace = TRUE))) else rep(0L, ce$k)
    largo <- max(off) + ce$D
    s0 <- sample(cand[cand > V$iny_margen_h & cand + largo + V$iny_margen_h <= n_h], 1)
    seg <- (s0 - V$iny_margen_h):(s0 + largo - 1L + V$iny_margen_h)
    a <- V$iny_margen_h + 1L; b <- a + largo - 1L          # ventana inyectada (en el segmento)
    Zs <- Z_obs[seg, , drop = FALSE]; Zi <- Zs
    for (j in seq_along(ser)) {
      fil <- (a + off[j]):(a + off[j] + ce$D - 1L)
      Zi[fil, ser[j]] <- Zi[fil, ser[j]] + sg[j] * ce$delta
    }
    Eb <- E_obs[seg, , drop = FALSE]
    Ei <- signos_de(Zi, COL_obs[seg, , drop = FALSE], VIG_obs[seg, , drop = FALSE])
    base <- correr(Eb, Zs, a, b); iny <- correr(Ei, Zi, a, b)
    data.table(ce, rep = r, metodo = names(iny), detectado = iny, detectado_sin_inyeccion = base)
  }))
}))
registrar(sprintf('  %d simulaciones en %.1f min', nrow(INY) / 4,
                  as.numeric(difftime(Sys.time(), t0, units = 'mins'))))
POT <- INY[, .(potencia = mean(detectado), deteccion_base = mean(detectado_sin_inyeccion),
               potencia_neta = mean(detectado) - mean(detectado_sin_inyeccion)),
           by = .(k, delta, D, patron, metodo)]
guardar(POT[order(patron, k, D, delta, metodo)], '03b_6_potencia_inyecciones.csv')
POT[, duracion := factor(paste('duración', D, 'h'), levels = paste('duración', sort(unique(D)), 'h'))]
POT[, nser := factor(paste(k, ifelse(k == 1, 'serie', 'series')), levels = paste(sort(unique(k)), ifelse(sort(unique(k)) == 1, 'serie', 'series')))]
g <- ggplot(POT, aes(delta, potencia, colour = metodo, linetype = patron)) +
  geom_line() + geom_point(size = 1.2) +
  facet_grid(duracion ~ nser) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = 'Magnitud inyectada (escalas MAD)', y = 'Proporción detectada',
       colour = 'Método', linetype = 'Patrón',
       title = 'Potencia frente a perturbaciones inyectadas (2025 antes del apagón)',
       subtitle = 'Todos los métodos calibrados a 12 episodios falsos/año con el mismo bootstrap sincronizado') +
  theme_minimal(base_size = 10) + theme(legend.position = 'bottom')
ggsave(file.path(V$salida, 'figuras', '03b_potencia_inyecciones.png'), g, width = 11, height = 7, dpi = 150)

# =============================================================================
# 7. SUPLEMENTARIO: CAMBIOS DE RÉGIMEN (PELT) EN LA MEDIA DIARIA DE z
# =============================================================================
# Para qué: localizar cambios persistentes (p. ej., ciclo combinado tras el
# apagón), que el detector de episodios no pretende describir.
zd <- data.table(fecha = fechas_h, Z_obs)[, lapply(.SD, function(x) mean(x, na.rm = TRUE)), by = fecha, .SDcols = S]
PELT <- rbindlist(lapply(S, function(s) {
  x <- zd[[s]]; ok <- is.finite(x)
  # Para qué: PELT con varianza conocida; se estandariza con la MAD de 2024.
  x <- x / mad(x[ok & zd$fecha <= as.Date('2024-12-31')])
  cp <- cpt.mean(x[ok], method = 'PELT', penalty = 'MBIC', minseglen = 14)
  pts <- cpts(cp)
  if (!length(pts)) return(data.table(serie = s, fecha_cambio = as.Date(NA), media_antes = NA_real_, media_despues = NA_real_))
  f <- zd$fecha[ok]; m <- param.est(cp)$mean
  data.table(serie = s, fecha_cambio = f[pts + 1L], media_antes = round(m[seq_along(pts)], 2),
             media_despues = round(m[seq_along(pts) + 1L], 2))
}))
guardar(PELT, '03b_7_pelt_cambios_regimen_suplementario.csv')

# =============================================================================
# 8. RESUMEN
# =============================================================================
R0 <- RES[criterio == 'principal']
lin <- c('# Validación (etapa 6): resumen', '',
  'Protocolo cerrado el 1-dic-2026. Todos los métodos calibrados a 12 episodios falsos/año (nominal)',
  'con el mismo bootstrap sincronizado de bloques de 7 días.', '',
  sprintf('- κ MVCAPA = %.3f (tasa nula indep. %.1f/año); κ CAPA = %.3f (%.1f/año)',
          k_mv, KAP[metodo == 'MVCAPA', tasa_nula_independiente], k_ca, KAP[metodo == 'CAPA', tasa_nula_independiente]), '',
  '| Método | Escala | Apagón | Retraso (h) | K máx | Sistema (sin control) | IC95 | Regionales | Pre-apagón: total / en control / no explicados |',
  '|---|---|---|---|---|---|---|---|---|')
for (i in seq_len(nrow(R0))) with(R0[i], lin <<- c(lin, sprintf('| %s | %s | %s | %s | %s | %s | %s | %s | %s / %s / %s |',
  metodo, escala, ifelse(apagon_detectado, 'sí', 'no'), apagon_retraso_h, apagon_K_max,
  sistema_detectados, sistema_IC95, regionales_detectados, preapagon_total, preapagon_en_control, preapagon_no_explicados)))
lin <- c(lin, '', 'Interpretación: «no explicados» es una cota superior de las falsas alarmas; las coincidencias',
         'con eventos meteorológicos no son anomalías eléctricas confirmadas (solo el apagón lo es).')
writeLines(lin, file.path(V$salida, '03b_resumen.md'))
writeLines(capture.output(sessionInfo()), file.path(V$salida, '03b_sesion_R.txt'))
registrar('Fin de la validación 3b')
