# =============================================================================
# PROYECTO ESIOS | FASE 2, PASO 1c-2: HIDRÁULICA CONVENCIONAL Y SALDO DE BOMBEO
# =============================================================================
# Ejecutar desde la raíz del proyecto (después de 01c y antes de 01d):
#   source('01c2_agregar_hidraulica_bombeo_ESIOS.R', encoding = 'UTF-8')
#
# Para qué: añadir al panel de modelado las dos series acordadas el 30-nov-2026
# para el conteo colectivo K_t, sin tocar las cuatro series existentes:
#   * hidraulica_convencional = hidráulica neta + consumo de bombeo − turbinación
#   * saldo_bombeo            = turbinación − consumo de bombeo
# Ambas suman exactamente la hidráulica neta (equivalente al indicador 2042,
# verificado con el script 05), así que no hay doble conteo de la turbinación.
#
# Entradas:
#   resultados_01c/01_panel_modelado_calendario.rds   (panel de 01c, 4 series)
#   panel_horario_peninsular_2024_2025.csv            (panel horario peninsular)
# Salidas (resultados_01c/):
#   01_panel_modelado_calendario_6series.rds          (entrada de 01d v4)
#   01c2_sensibilidad_hidraulica_sin_truncar.csv      (versión sin truncar)
#   01c2_control_calidad.csv, 01c2_log.txt
#
# Reglas de depuración (decisión del 30-nov-2026, ver bitácora):
#   R1. Consumo de bombeo negativo (bombas paradas, hasta −77 MW) -> 0.
#   R2. Turbinación negativa (hasta −3,5 MW) -> 0.
#   R3. Hidráulica convencional negativa (1,4 % de las horas; mediodías de bombeo
#       intenso) -> 0, y la diferencia pasa al saldo de bombeo, para conservar
#       la suma convencional + saldo = hidráulica neta.
#   R4. Horas con algún componente recuperado o interpolado -> calidad
#       'intervenido' (no elegibles), igual que en las otras series.
#   R5. [v2, 30-nov-2026] Incidencia de datos del 1-sep-2024: salto simultáneo
#       de +2,7 GW en demanda y +2,5 GW en fotovoltaica a las 11:45 UTC, en un
#       único intervalo de 5 min (cambio de contabilidad, no evento físico; causa
#       sin confirmar por REE). Decisión del autor: el día local completo
#       (columna revision_1sep2024, 24 h) de demanda_real y solar_fotovoltaica
#       pasa a calidad 'incidencia_datos': no se usa para entrenar, en rezagos,
#       en la evaluación ni en la calibración. El valor observado NO se modifica.
# =============================================================================

suppressPackageStartupMessages(library(data.table))

# 0. Configuración ------------------------------------------------------------
CFG01C2 <- list(
  panel_01c   = 'resultados_01c/01_panel_modelado_calendario.rds',
  # Para qué: ruta local del panel horario peninsular (ajústala si está en otra carpeta).
  panel_horario = 'panel_horario_peninsular_2024_2025.csv',
  salida_rds  = 'resultados_01c/01_panel_modelado_calendario_6series.rds',
  carpeta     = 'resultados_01c',
  # Para qué: aplicar R3 (TRUE) o dejar la convencional sin truncar (FALSE, sensibilidad).
  truncar_convencional = TRUE,
  # Para qué (R5): excluir la incidencia del 1-sep-2024 (FALSE = sensibilidad).
  excluir_incidencia_1sep2024 = TRUE,
  series_incidencia_1sep2024 = c('demanda_real', 'solar_fotovoltaica'),
  # Para qué: tolerancia (MW) para comprobar que las identidades del panel se cumplen.
  tolerancia_identidad_mw = 0.01
)
C2 <- CFG01C2
dir.create(C2$carpeta, showWarnings = FALSE, recursive = TRUE)
LOG <- file.path(C2$carpeta, '01c2_log.txt')
registrar <- function(...) {
  # Para qué: dejar constancia fechada de cada paso y de cada conteo.
  m <- paste0(format(Sys.time(), '%Y-%m-%d %H:%M:%S'), ' | ', paste0(...))
  cat(m, '\n'); cat(m, '\n', file = LOG, append = TRUE)
}
registrar('Inicio de 01c2 (hidráulica convencional y saldo de bombeo)')

# 1. Lectura de las entradas --------------------------------------------------
if (!file.exists(C2$panel_01c)) stop('Falta el panel de 01c: ', C2$panel_01c)
if (!file.exists(C2$panel_horario)) stop('Falta el panel horario: ', C2$panel_horario)
P <- as.data.table(readRDS(C2$panel_01c))
invisible(setalloccol(P))   # Para qué: poder añadir columnas por referencia tras readRDS.
if (!setequal(unique(P$variable),
              c('demanda_real', 'eolica', 'solar_fotovoltaica', 'ciclo_combinado'))) {
  stop('El panel de 01c no tiene las 4 series esperadas (¿ya se ejecutó 01c2?)')
}
n_horas <- uniqueN(P$t_utc)
registrar('Panel 01c: ', nrow(P), ' filas, ', n_horas, ' horas UTC')

H <- fread(C2$panel_horario)
# Para qué: leer la fecha UTC igual en cualquier sistema (con o sin '+00:00').
if (!inherits(H$fecha_utc, 'POSIXct')) {
  H[, fecha_utc := as.POSIXct(substr(as.character(fecha_utc), 1, 19),
                              format = '%Y-%m-%d %H:%M:%S', tz = 'UTC')]
}
attr(H$fecha_utc, 'tzone') <- 'UTC'
necesarias <- c('fecha_utc', 'hidraulica_neta', 'consumo_bombeo', 'turbinacion_bombeo',
                'hidraulica_convencional', 'traza_hidraulica',
                'traza_consumo_bombeo', 'traza_turbinacion_bombeo')
faltan <- setdiff(necesarias, names(H))
if (length(faltan)) stop('Faltan columnas en el panel horario: ', paste(faltan, collapse = ', '))
if (anyDuplicated(H$fecha_utc)) stop('Horas UTC duplicadas en el panel horario')
registrar('Panel horario: ', nrow(H), ' horas (',
          format(min(H$fecha_utc)), ' a ', format(max(H$fecha_utc)), ' UTC)')

# 2. Comprobación de las identidades del panel original -----------------------
# Para qué: confirmar que la convención de signos es la esperada antes de depurar
# (consumo en positivo; convencional = neta + consumo − turbinación).
dif_id <- H[, max(abs(hidraulica_convencional -
                     (hidraulica_neta + consumo_bombeo - turbinacion_bombeo)), na.rm = TRUE)]
if (dif_id > C2$tolerancia_identidad_mw) {
  stop('La identidad convencional = neta + consumo − turbinación no se cumple (', dif_id, ' MW)')
}
registrar('Identidad de partida verificada (máx. diferencia ', signif(dif_id, 3), ' MW)')

# 3. Depuración (R1–R3) -------------------------------------------------------
qc <- list()
qc$consumo_negativo_horas  <- H[consumo_bombeo < 0, .N]
qc$consumo_negativo_min_mw <- H[, min(consumo_bombeo, na.rm = TRUE)]
qc$turbinacion_negativa_horas  <- H[turbinacion_bombeo < 0, .N]
qc$turbinacion_negativa_min_mw <- H[, min(turbinacion_bombeo, na.rm = TRUE)]
H[, consumo_dep := pmax(0, consumo_bombeo)]          # R1
H[, turbinacion_dep := pmax(0, turbinacion_bombeo)]  # R2
# Para qué: convencional y saldo sin truncar (base de la sensibilidad).
H[, conv_sin_truncar  := hidraulica_neta + consumo_dep - turbinacion_dep]
H[, saldo_sin_truncar := turbinacion_dep - consumo_dep]
qc$convencional_negativa_horas  <- H[conv_sin_truncar < 0, .N]
qc$convencional_negativa_pct    <- round(100 * H[, mean(conv_sin_truncar < 0, na.rm = TRUE)], 2)
qc$convencional_negativa_min_mw <- H[, min(conv_sin_truncar, na.rm = TRUE)]
if (isTRUE(C2$truncar_convencional)) {                # R3
  H[, hidraulica_convencional_mod := pmax(0, conv_sin_truncar)]
} else {
  H[, hidraulica_convencional_mod := conv_sin_truncar]
}
# Para qué: el saldo absorbe lo truncado, así la suma sigue siendo la neta.
H[, saldo_bombeo_mod := hidraulica_neta - hidraulica_convencional_mod]
dif_suma <- H[, max(abs(hidraulica_convencional_mod + saldo_bombeo_mod - hidraulica_neta),
                    na.rm = TRUE)]
if (dif_suma > 1e-6) stop('Convencional + saldo no reproduce la hidráulica neta')
qc$horas_saldo_modificado <- H[abs(saldo_bombeo_mod - saldo_sin_truncar) > 1e-9, .N]
registrar('Depuración: consumo<0 ', qc$consumo_negativo_horas, ' h; turbinación<0 ',
          qc$turbinacion_negativa_horas, ' h; convencional<0 ', qc$convencional_negativa_horas,
          ' h (', qc$convencional_negativa_pct, ' %), truncada = ', C2$truncar_convencional)

# 4. Calidad y trazabilidad (R4) ---------------------------------------------
# Para qué: una hora es 'observado' solo si sus tres componentes fueron observados.
H[, todo_observado := traza_hidraulica == 'observado' &
                      traza_consumo_bombeo == 'observado' &
                      traza_turbinacion_bombeo == 'observado']
H[, estado_nuevo := fifelse(todo_observado, 'observado',
     paste0('hid:', traza_hidraulica, '|cons:', traza_consumo_bombeo,
            '|turb:', traza_turbinacion_bombeo))]
qc$horas_intervenidas <- H[todo_observado == FALSE, .N]

# 5. Construcción de las filas nuevas con el calendario de 01c ------------------
# Para qué: las columnas de calendario y de periodo son comunes a todas las
# series de una misma hora; se copian de 'demanda_real', que usa la hora LOCAL.
# La hora local es la adecuada para hidráulica y bombeo (despacho y mercado
# siguen el reloj local y el tipo de día).
plantilla <- P[variable == 'demanda_real']
nueva <- function(nombre, valor) {
  z <- copy(plantilla)
  z[, variable := nombre]
  m <- H[, .(t_utc = fecha_utc, valor = get(valor), estado_nuevo, todo_observado)]
  z <- merge(z, m, by = 't_utc', all.x = TRUE, sort = FALSE)
  z[, `:=`(
    observado = valor,
    estado_origen = fifelse(is.na(estado_nuevo), 'sin_dato', estado_nuevo),
    calidad_propia = fifelse(!is.finite(valor), 'faltante',
                       fifelse(todo_observado %in% TRUE, 'observado', 'intervenido')),
    n_puntos_5min = NA_integer_, n_validos_5min = NA_integer_)]
  # Mismas reglas que 01c (comprobadas en el panel original):
  # elegible_valor = observado y dentro de 2024–2025 local;
  # elegible_reajuste = elegible_valor y fuera de la cuarentena del apagón.
  z[, elegible_valor := calidad_propia == 'observado' & dentro_2024_2025_local %in% TRUE]
  z[, elegible_reajuste := elegible_valor & !(cuarentena_apagon_para_futuros_ajustes %in% TRUE)]
  z[, c('valor', 'estado_nuevo', 'todo_observado') := NULL]
  setcolorder(z, names(P))
  z
}
# Para qué: comprobar que las reglas de elegibilidad replican las de 01c.
reglas_ok <- P[, all(elegible_valor == (calidad_propia == 'observado' & dentro_2024_2025_local)) &&
                 all(elegible_reajuste == (elegible_valor & !cuarentena_apagon_para_futuros_ajustes))]
if (!reglas_ok) warning('Las reglas de elegibilidad de 01c no coinciden con las supuestas; revisar')

P6 <- rbindlist(list(P,
                     nueva('hidraulica_convencional', 'hidraulica_convencional_mod'),
                     nueva('saldo_bombeo', 'saldo_bombeo_mod')), use.names = TRUE)
# Para qué: trazas de los componentes como columnas por hora (comunes a todas las filas).
trazas <- H[, .(t_utc = fecha_utc, traza_hidraulica, traza_consumo_bombeo, traza_turbinacion_bombeo)]
P6 <- merge(P6, trazas, by = 't_utc', all.x = TRUE, sort = FALSE)
setorder(P6, variable, t_utc)

# 6. Controles finales --------------------------------------------------------
if (nrow(P6) != 6L * n_horas) stop('Se esperaban ', 6L * n_horas, ' filas')
if (anyDuplicated(P6[, .(variable, t_utc)])) stop('Claves duplicadas variable × t_utc')
# Para qué: las cuatro series originales no deben cambiar en nada.
orig <- P6[variable %in% unique(P$variable), names(P), with = FALSE]
setorder(orig, variable, t_utc); P_ord <- copy(P); setorder(P_ord, variable, t_utc)
if (!isTRUE(all.equal(orig, P_ord, check.attributes = FALSE))) {
  stop('Las cuatro series originales cambiaron al añadir las nuevas')
}
# 6b. Incidencia del 1-sep-2024 (R5) ------------------------------------------
# Para qué: aplicar la exclusión DESPUÉS del control anterior, para que ese
# control siga garantizando que el panel de 01c se copió sin cambios.
if (isTRUE(C2$excluir_incidencia_1sep2024)) {
  marca <- P6[, variable %in% C2$series_incidencia_1sep2024 & revision_1sep2024 %in% TRUE]
  if (sum(marca) != 24L * length(C2$series_incidencia_1sep2024)) {
    stop('Se esperaban 24 horas marcadas por serie en revision_1sep2024')
  }
  P6[marca, `:=`(calidad_propia = 'incidencia_datos',
                 elegible_valor = FALSE, elegible_reajuste = FALSE)]
  registrar('R5: incidencia del 1-sep-2024 excluida en ',
            paste(C2$series_incidencia_1sep2024, collapse = ', '), ' (', sum(marca), ' filas; ',
            format(min(P6$t_utc[marca])), ' a ', format(max(P6$t_utc[marca])), ' UTC)')
  qc$filas_excluidas_1sep2024 <- sum(marca)
}
resumen <- P6[variable %in% c('hidraulica_convencional', 'saldo_bombeo'), .(
  horas = .N, observadas = sum(calidad_propia == 'observado'),
  intervenidas = sum(calidad_propia == 'intervenido'), faltantes = sum(calidad_propia == 'faltante'),
  elegibles_reajuste = sum(elegible_reajuste), min_mw = min(observado, na.rm = TRUE),
  mediana_mw = median(observado, na.rm = TRUE), max_mw = max(observado, na.rm = TRUE),
  pct_negativo = round(100 * mean(observado < 0, na.rm = TRUE), 2)), by = variable]
print(resumen)

# 7. Guardar ------------------------------------------------------------------
saveRDS(P6, C2$salida_rds)
fwrite(H[, .(fecha_utc, hidraulica_neta, consumo_dep, turbinacion_dep,
             hidraulica_convencional_sin_truncar = conv_sin_truncar,
             saldo_bombeo_sin_truncar = saldo_sin_truncar,
             hidraulica_convencional_usada = hidraulica_convencional_mod,
             saldo_bombeo_usado = saldo_bombeo_mod)],
       file.path(C2$carpeta, '01c2_sensibilidad_hidraulica_sin_truncar.csv'),
       bom = TRUE, dateTimeAs = 'ISO')
fwrite(cbind(data.table(indicador = names(qc), valor = unlist(qc))),
       file.path(C2$carpeta, '01c2_control_calidad.csv'), bom = TRUE)
fwrite(resumen, file.path(C2$carpeta, '01c2_resumen_series_nuevas.csv'), bom = TRUE)
registrar('Panel de 6 series guardado: ', C2$salida_rds, ' (', nrow(P6), ' filas; md5 ',
          unname(tools::md5sum(C2$salida_rds)), ')')
registrar('Fin de 01c2')
