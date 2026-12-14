# =============================================================================
# PROYECTO ESIOS | ETAPA 7: CARACTERIZACIÓN DE LOS EPISODIOS
# =============================================================================
# Ejecutar desde la raíz del proyecto, después de 01d, 02 (fase 3) y 03b:
#   source('04_caracterizacion_ESIOS.R', encoding = 'UTF-8')
#
# Para qué: describir CÓMO son los episodios que la fase 3 declara excepcionales
# (la validación ya respondió SI lo son). Cuatro bloques:
#   1. Anatomía del apagón (28-abr-2025): profundidad por serie, orden de entrada
#      (datos de 5 min), recuperación (t50, t90, vuelta a |z| < 3) y energía no
#      suministrada estimada.
#   2. Régimen posterior (mayo–diciembre 2025): residuos y z mensuales por serie,
#      con escalas fijas y móviles, y comparación interanual con 2024.
#   3. Atlas de episodios 2024–2025 del detector colectivo (escalas fijas, con la
#      marca de si también aparece con escalas móviles).
#   4. Perfiles: combinaciones de series (con signo) y coparticipación por pares.
# No se recalibra nada: se usan los umbrales y episodios ya fijados.
#
# Entradas:
#   resultados_01d_6series_v41_sin1sep/01d_predicciones_seleccionadas.rds
#   resultados_02_fase3/02_objetos_para_validacion.rds
#   resultados_02_fase3/02_3_episodios_detectados_colectivo.csv
#   resultados_03_validacion/03b_2_episodios_por_metodo_clasificados.csv
#   catalogo_eventos_2024_2025_v3.csv
#   panel_horario_peninsular_2024_2025.csv          (nuclear, descriptiva)
#   carpeta de CSV de 5 min de abril de 2025 (opcional, orden de entrada)
# Salidas: resultados_04_caracterizacion/
# =============================================================================
for (pq in c('data.table', 'ggplot2')) if (!requireNamespace(pq, quietly = TRUE)) stop('Instale ', pq)
suppressPackageStartupMessages({ library(data.table); library(ggplot2) })

CFG4 <- list(
  predicciones = 'resultados_01d_6series_v41_sin1sep/01d_predicciones_seleccionadas.rds',
  objetos      = 'resultados_02_fase3/02_objetos_para_validacion.rds',
  episodios_f3 = 'resultados_02_fase3/02_3_episodios_detectados_colectivo.csv',
  episodios_mv = 'resultados_02_fase3/02_6_episodios_colectivo_escalas_moviles.csv',
  clasificados = 'resultados_03_validacion/03b_2_episodios_por_metodo_clasificados.csv',
  catalogo     = 'catalogo_eventos_2024_2025_v3.csv',
  panel_horario = 'panel_horario_peninsular_2024_2025.csv',
  # Para qué: carpeta con los CSV mensuales de 5 min (1293, 2038, 2039, 2041,
  # 2042, 2044 de abril de 2025). Si no existe, se omite el orden de entrada.
  carpeta_5min = 'ESIOS_2024_2025',
  salida = 'resultados_04_caracterizacion',
  zona_local = 'Europe/Madrid',
  apagon_utc = as.POSIXct('2025-04-28 10:33:00', tz = 'UTC'),
  horizonte_recuperacion_h = 72L,
  horas_estables = 2L,      # t50/t90: la condición debe mantenerse 2 h seguidas
  horas_normal = 3L,        # vuelta a la normalidad: |z| < umbral 3 h seguidas
  regimen_desde = as.Date('2025-05-11')
)
G <- CFG4
dir.create(file.path(G$salida, 'figuras'), recursive = TRUE, showWarnings = FALSE)
LOG <- file.path(G$salida, '04_log.txt'); if (file.exists(LOG)) invisible(file.remove(LOG))
registrar <- function(...) {
  m <- paste0(format(Sys.time(), '%Y-%m-%d %H:%M:%S'), ' | ', paste0(...))
  cat(m, '\n'); cat(m, '\n', file = LOG, append = TRUE)
}
guardar <- function(x, n) fwrite(x, file.path(G$salida, n), bom = TRUE)
loc <- function(t) format(t, '%Y-%m-%d %H:%M', tz = G$zona_local)
# Para qué: leer una hora local y expresarla en UTC (comparaciones sin avisos de zona).
a_loc <- function(x) { y <- as.POSIXct(x, tz = G$zona_local); attr(y, 'tzone') <- 'UTC'; y }
registrar('Inicio de la etapa 7')

pr <- as.data.table(readRDS(G$predicciones))[, .(variable, t_utc, fecha_local_modelo, observado, esperado, residuo)]
O <- readRDS(G$objetos); C <- O$C; S <- C$series
etiq <- c(demanda_real = 'Demanda', eolica = 'Eólica', solar_fotovoltaica = 'Fotovoltaica',
          ciclo_combinado = 'Ciclo combinado', hidraulica_convencional = 'Hidráulica conv.',
          saldo_bombeo = 'Saldo de bombeo')
Zl <- data.table(t_utc = O$t_h, O$Z_obs)
Zl <- melt(Zl, id.vars = 't_utc', variable.name = 'variable', value.name = 'z')
Zl[, variable := as.character(variable)]
pr <- merge(pr, Zl, by = c('variable', 't_utc'), all.x = TRUE)
if (!is.null(O$Z_mov)) {
  Zm <- melt(data.table(t_utc = O$t_h, O$Z_mov), id.vars = 't_utc', variable.name = 'variable', value.name = 'z_mov')
  Zm[, variable := as.character(variable)]
  pr <- merge(pr, Zm, by = c('variable', 't_utc'), all.x = TRUE)
}

# =============================================================================
# 1. ANATOMÍA DEL APAGÓN
# =============================================================================
registrar('Bloque 1: anatomía del apagón')
h0 <- as.POSIXct(trunc(G$apagon_utc, 'hours'))
ven <- pr[t_utc >= h0 - 6 * 3600 & t_utc <= h0 + G$horizonte_recuperacion_h * 3600]
ven[, horas_desde := as.numeric(difftime(t_utc, h0, units = 'hours'))]
guardar(ven[, .(variable, hora_local = loc(t_utc), horas_desde, observado = round(observado),
                esperado = round(esperado), desviacion = round(observado - esperado), z = round(z, 1))],
        '04_1_apagon_horario.csv')

primera_estable <- function(cond, k) {
  # Para qué: primera posición desde la que la condición se cumple k horas seguidas.
  r <- rle(cond); fin <- cumsum(r$lengths); ini <- fin - r$lengths + 1L
  i <- which(r$values & r$lengths >= k)
  if (length(i)) ini[i[1]] else NA_integer_
}
met <- ven[horas_desde >= 0, {
  d <- observado - esperado
  i12 <- which(horas_desde <= 12)
  ip <- i12[which.max(abs(d[i12]))]
  prof <- d[ip]
  post <- ip:.N
  t50 <- primera_estable(abs(d[post]) <= 0.5 * abs(prof), G$horas_estables)
  t90 <- primera_estable(abs(d[post]) <= 0.1 * abs(prof), G$horas_estables)
  tn  <- primera_estable(is.finite(z[post]) & abs(z[post]) < C$umbral_z, G$horas_normal)
  .(signo = ifelse(prof < 0, 'defecto', 'exceso'),
    esperado_en_pico_MW = round(esperado[ip]), observado_en_pico_MW = round(observado[ip]),
    profundidad_MW = round(prof), profundidad_pct_esperado = round(100 * prof / abs(esperado[ip]), 1),
    z_en_pico = round(z[ip], 1), hora_pico_local = loc(t_utc[ip]),
    horas_hasta_pico = horas_desde[ip],
    t50_h = if (is.na(t50)) NA_real_ else horas_desde[post][t50],
    t90_h = if (is.na(t90)) NA_real_ else horas_desde[post][t90],
    vuelta_normal_h = if (is.na(tn)) NA_real_ else horas_desde[post][tn],
    vuelta_normal_local = if (is.na(tn)) NA_character_ else loc(t_utc[post][tn]))
}, by = variable]
met[, serie := etiq[variable]]
guardar(met, '04_1_apagon_metricas_por_serie.csv'); print(met)

# Energía no suministrada estimada: déficit de demanda frente a lo esperado
# durante el episodio colectivo del apagón (y en los días 28 y 29 completos).
epc <- fread(G$episodios_f3, encoding = 'UTF-8')[periodo == 'apagon_ventana']
ep_ap <- epc[which.max(duracion_h)]
ini_ap <- as.POSIXct(ep_ap$inicio_local, tz = G$zona_local); fin_ap <- as.POSIXct(ep_ap$fin_local, tz = G$zona_local)
attr(ini_ap, 'tzone') <- 'UTC'; attr(fin_ap, 'tzone') <- 'UTC'
dem <- pr[variable == 'demanda_real']
ens <- data.table(
  tramo = c('episodio colectivo', 'días 28 y 29 de abril completos'),
  desde_local = c(loc(ini_ap), '2025-04-28 00:00'), hasta_local = c(loc(fin_ap), '2025-04-29 23:00'),
  ENS_MWh = round(c(dem[t_utc >= ini_ap & t_utc <= fin_ap, sum(pmax(esperado - observado, 0))],
                    dem[fecha_local_modelo %in% as.Date(c('2025-04-28', '2025-04-29')),
                        sum(pmax(esperado - observado, 0))])),
  demanda_esperada_MWh = round(c(dem[t_utc >= ini_ap & t_utc <= fin_ap, sum(esperado)],
                                 dem[fecha_local_modelo %in% as.Date(c('2025-04-28', '2025-04-29')), sum(esperado)])))
ens[, ENS_pct := round(100 * ENS_MWh / demanda_esperada_MWh, 1)]
guardar(ens, '04_1_apagon_energia_no_suministrada.csv'); print(ens)

# Orden de entrada con datos de 5 min (si están disponibles).
ids5 <- c('1293' = 'demanda (peninsular)', '2038' = 'eólica (nacional)', '2039' = 'nuclear (nacional)',
          '2041' = 'ciclo combinado (nacional)', '2042' = 'hidráulica neta (nacional)', '2044' = 'fotovoltaica (nacional)')
f5 <- if (dir.exists(G$carpeta_5min)) list.files(G$carpeta_5min, pattern = '_2025_04\\.csv$', full.names = TRUE) else character()
if (length(f5)) {
  m5 <- rbindlist(lapply(f5, function(f) {
    x <- fread(f, sep = ';', dec = '.', encoding = 'UTF-8')
    # Para qué: leer la hora UTC igual en cualquier zona horaria del equipo.
    tu <- if (inherits(x$datetime_utc, 'POSIXct')) { y <- x$datetime_utc; attr(y, 'tzone') <- 'UTC'; y } else
      as.POSIXct(substr(as.character(x$datetime_utc), 1, 19), tz = 'UTC')
    x[, .(id = as.character(indicator_id), t_utc = tu, valor = as.numeric(value))]
  }))[id %in% names(ids5)]
  m5 <- m5[t_utc >= G$apagon_utc - 3600 & t_utc <= G$apagon_utc + 3 * 3600]
  if (!nrow(m5)) stop('Los CSV de 5 min no cubren el 28-abr-2025')
  ord <- m5[order(t_utc), {
    base <- median(valor[t_utc >= G$apagon_utc - 1800 & t_utc < G$apagon_utc - 300])
    i <- which(t_utc >= G$apagon_utc - 900 & valor <= 0.5 * base)
    .(nivel_previo_MW = round(base),
      primer_registro_bajo_50pct_utc = if (length(i)) format(t_utc[i[1]], '%H:%M') else NA_character_,
      minimo_MW = round(min(valor[t_utc >= G$apagon_utc])),
      minimo_utc = format(t_utc[t_utc >= G$apagon_utc][which.min(valor[t_utc >= G$apagon_utc])], '%H:%M'))
  }, by = id][, serie := ids5[id]]
  guardar(ord, '04_1_apagon_inicio_5min.csv'); print(ord)
  g5 <- ggplot(m5[, serie := ids5[id]], aes(t_utc, valor)) + geom_line() +
    geom_vline(xintercept = G$apagon_utc, linetype = 2, colour = 'red') +
    facet_wrap(~ serie, scales = 'free_y', ncol = 2) +
    labs(x = 'UTC', y = 'MW', title = 'Inicio del apagón con datos de 5 minutos (28-abr-2025)',
         subtitle = 'Línea roja: 10:33 UTC (12:33 hora local)') + theme_minimal(base_size = 10)
  ggsave(file.path(G$salida, 'figuras', '04_1_apagon_5min.png'), g5, width = 10, height = 7, dpi = 150)
} else registrar('  Sin carpeta de 5 min: se omite el orden de entrada')

# Nuclear (descriptiva: no está en K_t).
if (file.exists(G$panel_horario)) {
  ph <- fread(G$panel_horario)
  if (!inherits(ph$fecha_utc, 'POSIXct')) ph[, fecha_utc := as.POSIXct(substr(fecha_utc, 1, 19), tz = 'UTC')]
  nuc <- ph[fecha_utc >= h0 - 6 * 3600 & fecha_utc <= as.POSIXct('2025-05-20', tz = 'UTC'), .(t_utc = fecha_utc, nuclear)]
  nuc_d <- nuc[, .(nuclear_media_MW = round(mean(nuclear))), by = .(fecha = as.Date(format(t_utc, tz = G$zona_local)))]
  guardar(nuc_d, '04_1_nuclear_diaria_tras_apagon.csv')
}

# Figura: observado frente a esperado alrededor del apagón.
gA <- ggplot(ven[horas_desde <= 60], aes(t_utc)) +
  geom_line(aes(y = esperado / 1000, colour = 'Esperado (referencia)'), linetype = 2) +
  geom_line(aes(y = observado / 1000, colour = 'Observado')) +
  annotate('rect', xmin = ini_ap, xmax = fin_ap + 3600, ymin = -Inf, ymax = Inf, alpha = 0.12, fill = '#d95f02') +
  geom_vline(xintercept = G$apagon_utc, colour = 'red', linetype = 3) +
  facet_wrap(~ factor(etiq[variable], levels = etiq), scales = 'free_y', ncol = 2) +
  scale_colour_manual(values = c('Esperado (referencia)' = 'grey40', 'Observado' = '#1b9e77')) +
  labs(x = NULL, y = 'GW', colour = NULL, title = 'Anatomía del apagón: observado frente a esperado',
       subtitle = 'Sombreado: episodio colectivo detectado; línea roja: 12:33 hora local') +
  theme_minimal(base_size = 10) + theme(legend.position = 'bottom')
ggsave(file.path(G$salida, 'figuras', '04_1_apagon_observado_esperado.png'), gA, width = 10, height = 8, dpi = 150)
gZ <- ggplot(ven[horas_desde <= 60], aes(t_utc, factor(etiq[variable], levels = rev(etiq)), fill = pmax(pmin(z, 15), -15))) +
  geom_tile() + scale_fill_gradient2(low = '#2166ac', mid = 'white', high = '#b2182b', name = 'z (recortado ±15)') +
  geom_vline(xintercept = G$apagon_utc, linetype = 3) +
  labs(x = NULL, y = NULL, title = 'Desviaciones estandarizadas alrededor del apagón') + theme_minimal(base_size = 10)
ggsave(file.path(G$salida, 'figuras', '04_1_apagon_z.png'), gZ, width = 10, height = 3.5, dpi = 150)

# =============================================================================
# 2. RÉGIMEN POSTERIOR (mayo–diciembre 2025)
# =============================================================================
registrar('Bloque 2: régimen posterior')
pr[, mes := as.Date(format(fecha_local_modelo, '%Y-%m-01'))]
men <- pr[is.finite(residuo), .(observado_MW = round(mean(observado)), esperado_MW = round(mean(esperado)),
                                residuo_medio_MW = round(mean(residuo)), z_medio = round(mean(z, na.rm = TRUE), 2),
                                z_medio_movil = if ('z_mov' %in% names(.SD)) round(mean(z_mov, na.rm = TRUE), 2) else NA_real_,
                                pct_horas_desviadas = round(100 * mean(abs(z) >= C$umbral_z, na.rm = TRUE), 1)),
          by = .(variable, mes)]
men[, mes_n := format(mes, '%m')]
ant <- men[year(mes) == 2024, .(variable, mes_n, observado_2024_MW = observado_MW)]
men <- merge(men, ant, by = c('variable', 'mes_n'), all.x = TRUE)
men[year(mes) == 2025, variacion_interanual_pct := round(100 * (observado_MW - observado_2024_MW) / abs(observado_2024_MW), 1)]
setorder(men, variable, mes); men[, mes_n := NULL]
guardar(men, '04_2_regimen_mensual_por_serie.csv')
# Resumen antes/después (2025): media de z y de residuo.
pr[, tramo := fifelse(fecha_local_modelo >= as.Date('2025-01-01') & fecha_local_modelo <= as.Date('2025-04-27'), 'ene-abr 2025 (pre)',
              fifelse(fecha_local_modelo >= G$regimen_desde, 'may-dic 2025 (posterior)',
              fifelse(fecha_local_modelo <= as.Date('2024-12-31'), 'mar-dic 2024', NA_character_)))]
reg <- pr[!is.na(tramo) & is.finite(residuo), .(residuo_medio_MW = round(mean(residuo)), z_medio = round(mean(z, na.rm = TRUE), 2),
                                                pct_horas_desviadas = round(100 * mean(abs(z) >= C$umbral_z, na.rm = TRUE), 1),
                                                pct_exceso = round(100 * mean(z >= C$umbral_z, na.rm = TRUE), 1),
                                                pct_defecto = round(100 * mean(z <= -C$umbral_z, na.rm = TRUE), 1)),
          by = .(variable, tramo)][order(variable, tramo)]
guardar(reg, '04_2_regimen_resumen_tramos.csv'); print(reg)
gR <- ggplot(men[mes >= as.Date('2024-04-01')], aes(mes, residuo_medio_MW / 1000)) +
  geom_hline(yintercept = 0, colour = 'grey50') + geom_col(fill = '#7570b3') +
  geom_vline(xintercept = as.Date('2025-04-28'), colour = 'red', linetype = 2) +
  facet_wrap(~ factor(etiq[variable], levels = etiq), scales = 'free_y', ncol = 2) +
  labs(x = NULL, y = 'Residuo medio (GW)', title = 'Residuo mensual (observado − esperado) por serie',
       subtitle = 'Línea roja: apagón. La referencia M2R se adapta; un residuo sostenido indica cambio no absorbido') +
  theme_minimal(base_size = 10)
ggsave(file.path(G$salida, 'figuras', '04_2_regimen_residuo_mensual.png'), gR, width = 10, height = 8, dpi = 150)
gO <- ggplot(men[year(mes) == 2025 & !is.na(observado_2024_MW)], aes(mes)) +
  geom_line(aes(y = observado_MW / 1000, colour = '2025')) + geom_line(aes(y = observado_2024_MW / 1000, colour = '2024 (mismo mes)')) +
  geom_vline(xintercept = as.Date('2025-04-28'), colour = 'red', linetype = 2) +
  facet_wrap(~ factor(etiq[variable], levels = etiq), scales = 'free_y', ncol = 2) +
  labs(x = NULL, y = 'Media mensual observada (GW)', colour = NULL, title = 'Comparación interanual 2025 frente a 2024') +
  theme_minimal(base_size = 10) + theme(legend.position = 'bottom')
ggsave(file.path(G$salida, 'figuras', '04_2_regimen_interanual.png'), gO, width = 10, height = 8, dpi = 150)

# =============================================================================
# 3. ATLAS DE EPISODIOS (detector colectivo, escalas fijas)
# =============================================================================
registrar('Bloque 3: atlas de episodios')
ep <- fread(G$episodios_f3, encoding = 'UTF-8')
cl <- fread(G$clasificados, encoding = 'UTF-8')[metodo == 'colectivo']
ep <- merge(ep, cl[escala == 'fija', .(inicio_local, clase)], by = 'inicio_local', all.x = TRUE)
if (file.exists(G$episodios_mv)) {
  mv <- fread(G$episodios_mv, encoding = 'UTF-8')
  ini_mv <- a_loc(mv$inicio_local); fin_mv <- a_loc(mv$fin_local)
  ep[, tambien_escalas_moviles := vapply(seq_len(.N), function(i) {
    a <- a_loc(inicio_local[i]); b <- a_loc(fin_local[i])
    any(ini_mv <= b & fin_mv >= a) }, logical(1))]
}
ev <- fread(G$catalogo, encoding = 'UTF-8')[!grepl('^excluido', uso_validacion)]
ev_ini <- a_loc(paste(ev$inicio_local, '00:00'))
ev_fin <- a_loc(paste(ev$fin_local, '23:59'))
ep[, eventos := vapply(seq_len(.N), function(i) {
  a <- a_loc(inicio_local[i]); b <- a_loc(fin_local[i])
  paste(ev$nombre_evento[ev_ini <= b & ev_fin >= a], collapse = '; ') }, '')]
# Intensidad: suma de |z| de las series desviadas (|z| >= umbral) en el episodio.
t_h <- O$t_h; Zo <- O$Z_obs; Eo <- O$E_obs
idx <- function(tl) which(t_h == a_loc(tl))
ep[, `:=`(i0 = vapply(inicio_local, idx, 1L), i1 = vapply(fin_local, idx, 1L))]
ep[, `:=`(masa_K = vapply(seq_len(.N), function(i) sum(rowSums(Eo[i0[i]:i1[i], , drop = FALSE] != 0L)), numeric(1)),
          intensidad_z = round(vapply(seq_len(.N), function(i) {
            zz <- abs(Zo[i0[i]:i1[i], , drop = FALSE]); sum(zz[Eo[i0[i]:i1[i], , drop = FALSE] != 0L], na.rm = TRUE) }, numeric(1)), 1))]
ep[, id_episodio := sprintf('E%02d', seq_len(.N))]
atlas <- ep[, .(id_episodio, periodo, inicio_local, fin_local, duracion_h, K_max, masa_K, intensidad_z,
                tasa_nula_cola, clase, eventos, tambien_escalas_moviles = if ('tambien_escalas_moviles' %in% names(ep)) tambien_escalas_moviles else NA,
                series)]
guardar(atlas, '04_3_atlas_episodios_colectivo.csv')
gT <- ggplot(ep, aes(as.POSIXct(inicio_local, tz = G$zona_local), K_max, size = duracion_h, colour = clase)) +
  geom_point(alpha = 0.8) + geom_vline(xintercept = G$apagon_utc, linetype = 2, colour = 'red') +
  scale_y_continuous(breaks = 2:6, limits = c(1.5, 6.5)) +
  labs(x = NULL, y = 'Series desviadas a la vez (máximo)', size = 'Duración (h)', colour = 'Clase',
       title = 'Atlas de episodios colectivos 2024–2025 (escalas fijas)') + theme_minimal(base_size = 10)
ggsave(file.path(G$salida, 'figuras', '04_3_atlas_linea_tiempo.png'), gT, width = 11, height = 4.5, dpi = 150)

# =============================================================================
# 4. PERFILES: COMBINACIONES Y COPARTICIPACIÓN
# =============================================================================
registrar('Bloque 4: perfiles')
firma <- function(s) {
  # Para qué: "solar_fotovoltaica(-4 h); ciclo_combinado(+7 h)" → "ciclo_combinado+ | solar_fotovoltaica-".
  x <- trimws(strsplit(s, ';')[[1]])
  nm <- sub('\\(.*', '', x); sg <- ifelse(grepl('\\(\\+', x), '+', '-')
  o <- order(nm); paste(paste0(nm[o], sg[o]), collapse = ' | ')
}
ep[, firma := vapply(series, firma, '')]
perf <- ep[clase != 'apagon' | is.na(clase), .(episodios = .N, duracion_media_h = round(mean(duracion_h), 1),
                                                ejemplos = paste(head(inicio_local, 3), collapse = '; ')), by = firma][order(-episodios)]
guardar(perf, '04_4_perfiles_combinaciones.csv')
pares <- CJ(a = S, b = S)[a < b]
pares[, episodios_juntos := vapply(seq_len(.N), function(i) ep[grepl(a[i], series) & grepl(b[i], series), .N], 1L)]
guardar(pares[order(-episodios_juntos)], '04_4_coparticipacion_pares.csv')
part <- data.table(variable = S, episodios_con_participacion = vapply(S, function(s) ep[grepl(s, series), .N], 1L))
guardar(part, '04_4_participacion_por_serie.csv')
M <- rbind(pares, pares[, .(a = b, b = a, episodios_juntos)])
gP <- ggplot(M, aes(factor(etiq[a], levels = etiq), factor(etiq[b], levels = etiq), fill = episodios_juntos)) +
  geom_tile() + geom_text(aes(label = episodios_juntos), size = 3) +
  scale_fill_gradient(low = 'white', high = '#1b9e77') +
  labs(x = NULL, y = NULL, fill = 'Episodios', title = 'Coparticipación de series en episodios colectivos') +
  theme_minimal(base_size = 10) + theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave(file.path(G$salida, 'figuras', '04_4_coparticipacion.png'), gP, width = 7, height = 5.5, dpi = 150)
writeLines(capture.output(sessionInfo()), file.path(G$salida, '04_sesion_R.txt'))
registrar('Fin de la etapa 7')
