# =============================================================================
# PROYECTO ESIOS | VALIDACIÓN, PASO 3a: CONTROLES NEGATIVOS Y SOLAPES (v2, 1-dic-2026)
# =============================================================================
# Ejecutar desde la raíz del proyecto:
#   source('03a_controles_negativos_ESIOS.R', encoding = 'UTF-8')
#
# Para qué: fijar ANTES de la validación los días de calendario especial
# (festivos, puentes, Navidad, cambios de hora) en los que una alarma no indica
# por sí sola una anomalía eléctrica, y marcar qué eventos del catálogo
# coinciden con ellos (efectos meteorológicos y de calendario confundidos).
#
# Cambios v2 (decisión del autor, 1-dic-2026):
#   - Una alarma en un control NO se considera automáticamente falsa: se clasifica
#     como «alarma en control» (posible fallo de la referencia de calendario).
#   - La incidencia de datos (1-sep-2024) y la ventana del apagón (28-abr a
#     10-may-2025) NO son controles: se excluyen de la lista.
#   - Los valores faltantes del calendario NO se sustituyen por 0: los días sin
#     calendario se excluyen explícitamente y se informa cuántos son.
#   - Solapes con el intervalo documentado (criterio principal) y con ±12 h
#     (sensibilidad).
#
# Entradas: resultados_01c/01_panel_modelado_calendario_6series.rds,
#           catalogo_eventos_2024_2025_v3.csv
# Salidas (resultados_03_validacion/): 03a_controles_negativos_2024_2025.csv,
#           03a_solapes_eventos_controles.csv
# =============================================================================
suppressPackageStartupMessages(library(data.table))
CFG3A <- list(
  panel = 'resultados_01c/01_panel_modelado_calendario_6series.rds',
  catalogo = 'catalogo_eventos_2024_2025_v3.csv',
  salida = 'resultados_03_validacion',
  zona_local = 'Europe/Madrid',
  inicio_vigilancia = as.Date('2024-03-25'),
  fin_vigilancia = as.Date('2025-12-31'),
  ventana_apagon = as.Date(c('2025-04-28', '2025-05-10')),
  umbral_festivo = 0.5,
  umbral_puente = 0.5,
  holgura_sens_h = 12
)
dir.create(CFG3A$salida, showWarnings = FALSE, recursive = TRUE)

# 1. Calendario diario (una fila por día local) -------------------------------
P <- readRDS(CFG3A$panel)
cal <- P[variable == 'demanda_real',
         .(dia_semana = dia_semana[1],
           frac_fest = if (all(is.na(fraccion_poblacion_festivo))) NA_real_ else
             max(fraccion_poblacion_festivo, na.rm = TRUE),
           frac_puente = if (all(is.na(frac_poblacion_puente))) NA_real_ else
             max(frac_poblacion_puente, na.rm = TRUE),
           festivo_nacional = any(festivo_nacional %in% TRUE),
           periodo_navidad = any(periodo_navidad %in% TRUE),
           cambio_hora = any(cambio_hora %in% TRUE),
           incidencia = any(revision_1sep2024 %in% TRUE)),
         by = .(fecha = fecha_local_modelo)]
cal <- cal[fecha >= CFG3A$inicio_vigilancia & fecha <= CFG3A$fin_vigilancia]
# Para qué: no inventar ceros; un día sin calendario no puede ser control.
sin_cal <- cal[is.na(frac_fest) | is.na(frac_puente)]
cat('Días sin dato de calendario (excluidos):', nrow(sin_cal), '\n')
cal <- cal[!is.na(frac_fest) & !is.na(frac_puente)]

# 2. Controles negativos ------------------------------------------------------
partes <- cal[, .(
  a = fifelse(festivo_nacional | frac_fest >= CFG3A$umbral_festivo,
              sprintf('festivo (%.0f %% poblacion)', 100 * frac_fest), NA_character_),
  b = fifelse(!festivo_nacional & frac_fest > 0 & frac_fest < CFG3A$umbral_festivo,
              sprintf('festivo_parcial (%.0f %%)', 100 * frac_fest), NA_character_),
  c = fifelse(frac_puente >= CFG3A$umbral_puente, sprintf('puente (%.0f %%)', 100 * frac_puente), NA_character_),
  d = fifelse(periodo_navidad, 'navidad', NA_character_),
  e = fifelse(cambio_hora, 'cambio_hora', NA_character_))]
cal[, razones := apply(partes, 1, function(x) paste(x[!is.na(x)], collapse = '; '))]
ctrl <- cal[festivo_nacional | frac_fest >= CFG3A$umbral_festivo |
              frac_puente >= CFG3A$umbral_puente | periodo_navidad | cambio_hora]
# Para qué: la incidencia de datos y la ventana del apagón no son controles.
excl <- ctrl[incidencia | (fecha >= CFG3A$ventana_apagon[1] & fecha <= CFG3A$ventana_apagon[2])]
if (nrow(excl)) cat('Excluidos de los controles (incidencia o ventana del apagón):',
                    paste(format(excl$fecha), collapse = ', '), '\n')
ctrl <- ctrl[!incidencia & !(fecha >= CFG3A$ventana_apagon[1] & fecha <= CFG3A$ventana_apagon[2])]
ctrl[, tipo_control := fifelse(cambio_hora, 'cambio_hora',
                        fifelse(periodo_navidad, 'navidad',
                        fifelse(frac_puente >= CFG3A$umbral_puente & frac_fest < CFG3A$umbral_festivo,
                                'puente', 'festivo')))]
ctrl[, interpretacion := 'una alarma aquí se clasifica como «alarma en control» (posible fallo de la referencia de calendario), no como falsa alarma confirmada']
fwrite(ctrl[, .(fecha, dia_semana, tipo_control, razones, frac_fest = round(frac_fest, 3),
                frac_puente = round(frac_puente, 3), interpretacion)],
       file.path(CFG3A$salida, '03a_controles_negativos_2024_2025.csv'), bom = TRUE)
cat('Controles negativos:', nrow(ctrl), 'días\n'); print(ctrl[, .N, by = tipo_control])

# 3. Solapes evento–control (intervalo documentado y ±12 h) -----------------------
ev <- fread(CFG3A$catalogo, encoding = 'UTF-8')
a_utc <- function(d, h) as.POSIXct(paste(d, h), tz = CFG3A$zona_local)
ev[, `:=`(ini = a_utc(inicio_local, '00:00:00'), fin = a_utc(fin_local, '23:59:59'))]
ctrl[, `:=`(c_ini = a_utc(fecha, '00:00:00'), c_fin = a_utc(fecha, '23:59:59'))]
solapes <- function(h) ev[, {
  d <- ctrl[c_ini <= fin + h * 3600 & c_fin >= ini - h * 3600]
  .(dias_control = paste(format(d$fecha), collapse = ', '),
    tipos = paste(unique(d$tipo_control), collapse = ', '))
}, by = .(evento_id, nombre_evento, uso_validacion)]
sol <- merge(solapes(0)[, .(evento_id, nombre_evento, uso_validacion,
                            dias_control_principal = dias_control, tipos_principal = tipos)],
             solapes(CFG3A$holgura_sens_h)[, .(evento_id, dias_control_12h = dias_control)],
             by = 'evento_id')
sol <- sol[dias_control_principal != '' | dias_control_12h != '']
fwrite(sol, file.path(CFG3A$salida, '03a_solapes_eventos_controles.csv'), bom = TRUE)
cat('Eventos con solape (principal o ±12 h):', nrow(sol), '\n')
print(sol[, .(evento_id, nombre_evento, dias_control_principal, dias_control_12h)])
