# =============================================================================
# PROYECTO ESIOS | FASE 2, PASO 1d: M1 CALENDARIO, M2 GAM Y M2R GAM CON REZAGOS (v4.1)
# =============================================================================
# Ejecutar desde la raiz del proyecto:
#   source('01d_estimar_referencias_ESIOS.R', encoding = 'UTF-8')
# Entrada: resultados_01c/01_panel_modelado_calendario_6series.rds (de 01c2)
# Salidas: resultados_01d_6series/ [pronosticos, residuos, MAE, RMSE, seleccion]
#
# REGLAS DE NO FUGA:
# - Cada dia local es pronosticado a las 00:00 Europe/Madrid (corte_utc).
# - Los modelos se ajustan solo con FECHAS LOCALES ANTERIORES al objetivo.
# - M1 = 56 dias, M2 = 84 dias. Cobertura >= 80% de la ventana.
# - Entrenamiento respeta elegible_reajuste de 01a/01c (exclusiones incidentes).
# - Rezago de demanda residual = 168 horas UTC: siempre previo al corte diario.
# - Persistencia eolica = ultimo dato disponible ANTES de cada corte.
# - Modelo por serie se elige SOLO con marzo-octubre 2024.
# - Bandas empiricas son EXPLORATORIAS y se calibran con noviembre-diciembre 2024.
# - No se alteran valores originales, no se imputan y no se ajusta a eventos.
# REVISION 12-nov-2026 (marcada con [REV]):
#  [REV-1] factor de dia de semana con niveles fijos (error de contrastes al predecir).
#  [REV-2] columnas usadas en crear_salida() anadidas a la verificacion inicial.
#  [REV-3] la reanudacion comprueba tambien la huella (md5) del panel de entrada.
#  [REV-4] la seleccion distingue 'GAM sin predicciones' de 'escasez de dias especiales'.
# VERSION 3, 17-nov-2026 (marcada con [V3]):
#  [V3-1] Nuevo modelo M2R: GAM con rezagos de la propia serie (dia anterior y
#         semana anterior), en la linea de Fan y Hyndman (2012).
#  [V3-2] En demanda y ciclo combinado, la forma horaria del dia varia segun el
#         tipo de dia (laborable / sabado / domingo o festivo).
#  [V3-3] Ciclo combinado en M2R: demanda residual del dia anterior (24 h) en vez
#         de 168 h.
#  [V3-4] Los rezagos solo toman valores ELEGIBLES (fuera de cuarentena e
#         incidencias): el apagon nunca entra como "valor de ayer".
#  [V3-5] Seleccion en dos pasos fijados de antemano: (a) version del GAM con menor
#         MAE en seleccion_2024; (b) regla M1 frente a GAM de siempre.
#  [V3-6] Los avisos de no convergencia de bam() quedan registrados en incidencias.
# VERSION 4, 30-nov-2026 (marcada con [V4]):
#  [V4-1] Seis series: se anaden hidraulica_convencional y saldo_bombeo (01c2).
#         Juntas suman la hidraulica neta (2042) sin contar dos veces la turbinacion.
#  [V4-2] Los grupos de series dejan de estar escritos en el codigo y se leen de la
#         configuracion: series_calendario (calendario completo y forma diaria por
#         tipo de dia), series_respuesta (demanda residual rezagada) y
#         series_con_signo (sin truncar en 0).
#  [V4-3] Las dos series nuevas usan hora local, calendario completo y demanda
#         residual rezagada, igual que el ciclo combinado: responden al despacho.
#  [V4-4] saldo_bombeo admite valores negativos (bombeo): ni el pronostico ni el
#         limite inferior de la banda se truncan en 0.
#  [V4-5] Las cuatro series originales se modelan exactamente igual que en v3.
# VERSION 4.1, 30-nov-2026 (marcada con [V4.1]):
#  [V4.1-1] La ventana de M1 se cuenta en DIAS ELEGIBLES: los 56 dias elegibles
#           mas recientes, retrocediendo hasta 112 dias de calendario. Antes eran
#           56 dias de calendario, y tras la cuarentena del apagon la cobertura
#           caia por debajo del 80 % y M1 no predecia del 10-may al 24-jun-2025.
#           Solo cambia M1; M2 y M2R no se tocan. La regla de seleccion tampoco.
#  [V4.1-2] Se guarda el primer dia de la ventana usada (inicio_ventana) y el
#           numero de dias elegibles (n_dias_ventana) para trazabilidad.
# =============================================================================

if (!requireNamespace('data.table', quietly = TRUE)) {
  stop("Instale data.table: install.packages('data.table')")
}
if (!requireNamespace('mgcv', quietly = TRUE)) {
  stop("Instale mgcv: install.packages('mgcv')")
}
suppressPackageStartupMessages(library(data.table))
if (!file.exists('configuracion_01d_ESIOS.R')) {
  stop('No se encuentra configuracion_01d_ESIOS.R en el directorio actual')
}
source(file.path('R', 'configuracion_01d_ESIOS.R'), encoding = 'UTF-8')
C <- CFG01D
set.seed(C$semilla)
if (!file.exists(C$entrada)) stop('Falta el panel integrado: ', C$entrada)
if (!is.null(C$dias_prueba)) {
  warning('MODO PRUEBA: resultados incompletos; NO son aptos para seleccionar modelos')
}
dir.create(C$salida, showWarnings = FALSE, recursive = TRUE)
dir_bloques <- file.path(C$salida, 'bloques')
dir.create(dir_bloques, showWarnings = FALSE, recursive = TRUE)

# Seguridad de reanudacion: si cambia cualquier parametro metodologico, detener
# la reutilizacion de fragmentos antiguos. El usuario puede borrar resultados_01d
# para recomenzar con otra configuracion.
archivo_cfg <- file.path(C$salida, '01d_configuracion_ejecucion.rds')
# [REV-3] Si se regenera el panel de 01c sin cambiar parametros, los bloques
# antiguos no deben reutilizarse: se guarda la huella del archivo de entrada.
C$md5_entrada <- unname(tools::md5sum(C$entrada))
if (file.exists(archivo_cfg) && length(list.files(dir_bloques, pattern = '^bloque_[0-9]+\\.rds$')) > 0L) {
  if (!identical(readRDS(archivo_cfg), C)) {
    stop('Configuracion diferente de los bloques existentes. ',
         'Conserve la corrida anterior o cambie la carpeta de salida.')
  }
}
saveRDS(C, archivo_cfg)

# 1. Lectura y controles del panel congelado -----------------------------------
p <- as.data.table(readRDS(C$entrada))
obligatorias <- c('t_utc', 'fecha_local_modelo', 'corte_utc', 'variable',
  'observado', 'periodo', 'elegible_reajuste', 'elegible_valor',
  'calidad_propia', 'estado_origen', 'hora_modelo', 'dow_local',
  'tipo_dia', 'fraccion_poblacion_festivo', 'frac_poblacion_puente',
  'periodo_navidad', 'cambio_hora', 'calendario_cubierto',
  'festivo_fuente_pendiente', 'puente_potencialmente_afectado')  # [REV-2]
if (length(setdiff(obligatorias, names(p)))) {
  stop('Faltan columnas: ', paste(setdiff(obligatorias, names(p)), collapse = ', '))
}
if (!inherits(p$t_utc, 'POSIXct') || !inherits(p$corte_utc, 'POSIXct') ||
    !inherits(p$fecha_local_modelo, 'Date')) {
  stop('Clases de fecha incorrectas. Vuelva a ejecutar 01c con el panel RDS.')
}
if (!setequal(unique(p$variable), C$variables)) stop('Lista de series inesperada')
if (anyDuplicated(p[, .(variable, t_utc)])) stop('Claves UTC duplicadas')
# [V4-1] 17.544 horas por serie.
if (nrow(p) != 17544L * length(C$variables)) {
  stop('Se esperaban ', 17544L * length(C$variables), ' registros')
}
if (!all(c(C$series_calendario, C$series_respuesta, C$series_con_signo) %in% C$variables)) {
  stop('Los grupos de series de la configuracion no coinciden con C$variables')
}
if (any(p$t_utc < p$corte_utc, na.rm = TRUE)) {
  stop('Hay instantes anteriores al corte del propio dia')
}
p <- p[fecha_local_modelo >= as.Date('2024-01-01') &
         fecha_local_modelo <= as.Date('2025-12-31')]
if (anyNA(p$fecha_local_modelo) || anyNA(p$corte_utc)) stop('Fechas ausentes')
if (any(!p$calendario_cubierto)) stop('Existen horas sin calendario dentro del periodo')
setorder(p, variable, t_utc)
p[, `:=`(
  observado = as.numeric(observado),
  hora_modelo = as.numeric(hora_modelo),
  dow_local = as.integer(dow_local),
  festivo_peso = as.numeric(fraccion_poblacion_festivo),
  puente_peso = as.numeric(frac_poblacion_puente),
  navidad_ind = as.integer(periodo_navidad %in% TRUE),
  cambio_hora_ind = as.integer(cambio_hora %in% TRUE)
)]
if (anyNA(p$festivo_peso) || anyNA(p$puente_peso)) {
  stop('Calendario incompleto: faltan pesos de festivos o puentes')
}
if (any(!p$hora_modelo %in% 0:23)) stop('Horas fuera de 0..23')

# 2. Variables explicativas con origen estrictamente anterior -----------------
# Demanda residual del mismo instante (solo se usa tras aplicar rezago de 168h).
w <- dcast(p[, .(t_utc, variable, observado)], t_utc ~ variable,
           value.var = 'observado')
setorder(w, t_utc)
if (any(as.numeric(diff(w$t_utc), units = 'hours') != 1)) {
  stop('El panel ancho no es estrictamente horario UTC')
}
w[, demanda_residual := demanda_real - eolica - solar_fotovoltaica]
w[, residual_semana_gw := shift(demanda_residual,
    n = C$rezago_residual_horas, type = 'lag') / 1000]
# El valor de una semana antes es conocido al comienzo de cada dia local.
feat <- w[, .(t_utc, residual_semana_gw)]
p <- merge(p, feat, by = 't_utc', all.x = TRUE, sort = FALSE)
# Guardar una asercion formal: todo rezago contable debe preceder el corte.
if (p[variable %in% C$series_respuesta & is.finite(residual_semana_gw),
      any(t_utc - C$rezago_residual_horas * 3600 >= corte_utc)]) {
  stop('Fuga temporal detectada en demanda residual rezagada')
}

# Valor eolico mas reciente disponible en el instante de corte de cada dia.
# Se utiliza para todo el dia objetivo, nunca se actualiza con horas de ese dia.
dias_cortes <- unique(p[, .(fecha_local_modelo, corte_utc)])
if (anyDuplicated(dias_cortes$fecha_local_modelo)) {
  stop('Mas de un corte UTC en una misma fecha local')
}
setorder(dias_cortes, fecha_local_modelo)
viento <- p[variable == 'eolica' & elegible_valor %in% TRUE &
              is.finite(observado), .(t_utc, observado)]
setorder(viento, t_utc)
indices <- findInterval(as.numeric(dias_cortes$corte_utc) - 0.001,
                        as.numeric(viento$t_utc))
ultimo <- rep(NA_real_, nrow(dias_cortes))
edad <- rep(NA_real_, nrow(dias_cortes))
validos <- which(indices > 0L)
if (length(validos)) {
  ultimo[validos] <- viento$observado[indices[validos]] / 1000
  edad[validos] <- (as.numeric(dias_cortes$corte_utc[validos]) -
     as.numeric(viento$t_utc[indices[validos]])) / 3600
}
ultimo[is.na(edad) | edad > C$max_edad_persistencia_horas] <- NA_real_
dias_cortes[, viento_ultimo_gw := ultimo]
p <- merge(p, dias_cortes[, .(fecha_local_modelo, viento_ultimo_gw)],
           by = 'fecha_local_modelo', all.x = TRUE, sort = FALSE)
# [V3-1/V3-4] Rezagos de la propia serie para M2R ------------------------------
# Idea: el GAM recibe como covariable el valor de la misma hora UTC del dia
# anterior y de la semana anterior. Ambos son conocidos a las 00:00 locales del
# dia pronosticado. Reglas:
#  * Solo se usan valores ELEGIBLES (elegible_reajuste == TRUE). Si el valor de
#    ayer esta en cuarentena (apagon) o es una incidencia, se busca el de antes
#    de ayer, y asi hasta rezago_dia_max dias; en la semanal, 1..rezago_semanas_max
#    semanas. Asi el apagon nunca se convierte en "lo normal" del dia siguiente.
#  * El instante de origen debe ser estrictamente anterior al corte del dia
#    objetivo (en el dia de 25 horas, la hora 25 no puede usar t-24h).
#  * Se guarda el rezago efectivamente usado (en dias) para trazabilidad.
setorder(p, variable, t_utc)
p[, obs_elegible := fifelse(elegible_reajuste %in% TRUE & is.finite(observado),
                            observado, NA_real_)]
rezago_elegible <- function(x, t, corte, pasos_dias) {
  val <- rep(NA_real_, length(x)); usado <- rep(NA_integer_, length(x))
  for (k in pasos_dias) {
    cand <- shift(x, 24L * k)
    origen_ok <- (as.numeric(t) - 24 * 3600 * k) < as.numeric(corte)
    llenar <- is.na(val) & is.finite(cand) & origen_ok
    val[llenar] <- cand[llenar]; usado[llenar] <- k
  }
  list(val, usado)
}
# El panel es horario UTC completo por serie: shift(24*k) = misma hora UTC k dias antes.
p[, c('rez_dia', 'rez_dia_k') := rezago_elegible(obs_elegible, t_utc, corte_utc,
      seq_len(C$rezago_dia_max)), by = variable]
p[, c('rez_sem', 'rez_sem_k') := rezago_elegible(obs_elegible, t_utc, corte_utc,
      7L * seq_len(C$rezago_semanas_max)), by = variable]
# [V3-3] Demanda residual elegible del dia anterior para el ciclo combinado.
w_el <- dcast(p[, .(t_utc, variable, obs_elegible)], t_utc ~ variable,
              value.var = 'obs_elegible')
setorder(w_el, t_utc)
w_el[, res_el := demanda_real - eolica - solar_fotovoltaica]
cortes_t <- unique(p[, .(t_utc, corte_utc)])
w_el <- merge(w_el, cortes_t, by = 't_utc', sort = TRUE)
w_el[, c('residual_dia_mw', 'residual_dia_k') := rezago_elegible(res_el, t_utc,
       corte_utc, seq_len(C$rezago_dia_max))]
p <- merge(p, w_el[, .(t_utc, residual_dia_mw, residual_dia_k)], by = 't_utc',
           all.x = TRUE, sort = FALSE)
# Asercion formal de no fuga para todos los rezagos de M2R.
setorder(p, variable, t_utc)
if (p[is.finite(rez_dia), any(as.numeric(t_utc) - 86400 * rez_dia_k >= as.numeric(corte_utc))] ||
    p[is.finite(rez_sem), any(as.numeric(t_utc) - 86400 * rez_sem_k >= as.numeric(corte_utc))] ||
    p[is.finite(residual_dia_mw), any(as.numeric(t_utc) - 86400 * residual_dia_k >= as.numeric(corte_utc))]) {
  stop('Fuga temporal detectada en los rezagos de M2R')
}
# [V3-2] Dia de la semana efectivo y grupo de forma diaria: un festivo (tipo_dia
# domingo_o_festivo) se trata como domingo; puente se mantiene como laborable
# y su efecto lo recoge puente_peso.
p[, dow_efectivo := fifelse(tipo_dia == 'domingo_o_festivo', 7L, dow_local)]
p[, grupo_dia := fifelse(dow_efectivo == 7L, 'domingo_festivo',
                   fifelse(dow_efectivo == 6L, 'sabado', 'laborable'))]

# Referencia ingenua: mismo instante UTC 168 horas antes, NO misma hora local
# en la semana de un cambio horario.
setorder(p, variable, t_utc)
p[, naive_168h := shift(observado, 168L), by = variable]

# 3. Funciones de estimacion ---------------------------------------------------
predecir_m1 <- function(entreno, objetivo, variable, n_min) {
  pred <- rep(NA_real_, nrow(objetivo))
  num <- integer(nrow(objetivo))
  regla <- rep('sin_analogos', nrow(objetivo))
  if (nrow(entreno) == 0L) return(list(y = pred, n = num, regla = regla))
  # Eolica y solar: calendario UTC horario; no se presupone efecto de festivos.
  for (j in seq_len(nrow(objetivo))) {
    hora <- objetivo$hora_modelo[j]
    elegibles <- entreno[hora_modelo == hora]
    nivel <- 'hora_sola'
    if (variable %in% C$series_calendario) {  # [V4-2]
      tipo <- objetivo$tipo_dia[j]
      same <- elegibles[tipo_dia == tipo]
      if (nrow(same) >= n_min) {
        elegibles <- same
        nivel <- 'hora_y_tipo_dia'
      } else if (tipo %in% c('domingo_o_festivo', 'puente')) {
        # Festivo o puente sin analogos: domingo/festivo es fallback predefinido.
        base <- elegibles[tipo_dia == 'domingo_o_festivo']
        if (nrow(base) >= n_min) {
          elegibles <- base
          nivel <- 'domingo_festivo_fallback'
        }
      }
    }
    num[j] <- sum(is.finite(elegibles$observado))
    if (num[j] >= n_min) {
      pred[j] <- median(elegibles$observado, na.rm = TRUE)
      regla[j] <- nivel
    }
  }
  list(y = pred, n = num, regla = regla)
}

formula_gam <- function(v, entreno, objetivo, version = 'M2') {
  if (version == 'M2R') return(formula_gam_rezagos(v, entreno, objetivo))
  opcional <- function(nombre) {
    x <- entreno[[nombre]]
    all(is.finite(x)) && length(unique(x)) > 1L
  }
  if (v == 'solar_fotovoltaica') {
    # Hora UTC x tendencia local (sin ciclo anual, por falta de 2023).
    terminos <- c("te(hora_modelo, dia_indice, bs = c('cc','cr'), k = c(10,6))")
  } else {
    terminos <- c("s(hora_modelo, bs = 'cc', k = 10)",
                  "s(dia_indice, bs = 'cr', k = 6)")
  }
  if (v %in% C$series_calendario) {  # [V4-2]
    terminos <- c(terminos, 'dow_f')
    for (x in c('festivo_peso', 'puente_peso', 'navidad_ind', 'cambio_hora_ind')) {
      if (opcional(x)) terminos <- c(terminos, x)
    }
  }
  if (v == 'eolica' && isTRUE(C$usar_persistencia_eolica) &&
      opcional('viento_ultimo_gw') &&
      all(is.finite(objetivo$viento_ultimo_gw))) {
    terminos <- c(terminos, 'viento_ultimo_gw')
  }
  if (v %in% C$series_respuesta && opcional('residual_semana_gw') &&  # [V4-2]
      all(is.finite(objetivo$residual_semana_gw))) {
    terminos <- c(terminos, 'residual_semana_gw')
  }
  as.formula(paste('y_modelo ~', paste(terminos, collapse = ' + ')))
}

# [V3-1/V3-2/V3-3] Formula de M2R. Los rezagos entran como terminos suaves con
# pocos grados de libertad (k_rezagos), en la escala de la respuesta del modelo.
formula_gam_rezagos <- function(v, entreno, objetivo) {
  opcional <- function(nombre) {
    x <- entreno[[nombre]]
    all(is.finite(x)) && length(unique(x)) > 1L && all(is.finite(objetivo[[nombre]]))
  }
  k <- C$k_rezagos
  if (v == 'solar_fotovoltaica') {
    terminos <- c("te(hora_modelo, dia_indice, bs = c('cc','cr'), k = c(10,6))")
  } else if (v %in% C$series_calendario) {  # [V4-2]
    # Forma del dia distinta para laborable, sabado y domingo/festivo; el nivel de
    # cada dia de la semana lo da dow_ef_f (festivo = domingo).
    terminos <- c("s(hora_modelo, by = grupo_f, bs = 'cc', k = 10)",
                  "s(dia_indice, bs = 'cr', k = 6)", 'dow_ef_f')
    for (x in c('festivo_peso', 'puente_peso', 'navidad_ind', 'cambio_hora_ind')) {
      if (opcional(x)) terminos <- c(terminos, x)
    }
  } else {
    terminos <- c("s(hora_modelo, bs = 'cc', k = 10)", "s(dia_indice, bs = 'cr', k = 6)")
    if (v == 'eolica' && isTRUE(C$usar_persistencia_eolica) && opcional('viento_ultimo_gw')) {
      terminos <- c(terminos, 'viento_ultimo_gw')
    }
  }
  if (opcional('rez_dia_m')) terminos <- c(terminos, sprintf("s(rez_dia_m, k = %d)", k))
  if (opcional('rez_sem_m')) terminos <- c(terminos, sprintf("s(rez_sem_m, k = %d)", k))
  if (v %in% C$series_respuesta && opcional('residual_dia_gw')) {  # [V4-2]
    terminos <- c(terminos, sprintf("s(residual_dia_gw, k = %d)", k))
  }
  as.formula(paste('y_modelo ~', paste(terminos, collapse = ' + ')))
}

# [V3-6] Ajuste de bam() que registra avisos (p. ej. no convergencia) sin detener.
ajustar_bam <- function(f, datos, pesos = NULL) {
  avisos <- character()
  fit <- withCallingHandlers(
    tryCatch(
      if (is.null(pesos)) mgcv::bam(f, data = datos, method = 'fREML', discrete = TRUE,
                                    select = TRUE, nthreads = 1L,
                                    knots = list(hora_modelo = c(0, 24)))
      else mgcv::bam(f, data = datos, weights = pesos, method = 'fREML', discrete = TRUE,
                     select = TRUE, nthreads = 1L, knots = list(hora_modelo = c(0, 24))),
      error = function(e) e),
    warning = function(w) { avisos <<- c(avisos, conditionMessage(w)); invokeRestart('muffleWarning') })
  attr(fit, 'avisos') <- unique(avisos)
  fit
}

predecir_gam <- function(entreno, objetivo, v, cfg, version = 'M2') {
  pred <- rep(NA_real_, nrow(objetivo))
  if (nrow(entreno) < cfg$observaciones_minimas_gam) {
    return(list(y = pred, estado = 'muestra_insuficiente', formula = NA_character_, fit = NULL))
  }
  # Anclar tendencia al primer dia del ENTRENAMIENTO, sin fechas futuras.
  origen <- min(entreno$fecha_local_modelo)
  entreno[, dia_indice := as.numeric(fecha_local_modelo - origen)]
  objetivo[, dia_indice := as.numeric(fecha_local_modelo - origen)]
  # [REV-1] Factor con niveles fijos 1..7. Con factor(dow_local) en la formula,
  # predict() falla al recibir un solo dia ('contrasts not defined for 0 degrees
  # of freedom') y el GAM de demanda y ciclo combinado no producia ninguna prediccion.
  entreno[, dow_f := factor(dow_local, levels = 1:7)]
  objetivo[, dow_f := factor(dow_local, levels = 1:7)]
  es_log <- isTRUE(cfg$transformar_renovables) &&
            v %in% c('eolica', 'solar_fotovoltaica')
  if (version == 'M2R') {
    # [V3-2] factores con niveles fijos (mismo motivo que REV-1)
    preparar_m2r <- function(d) {
      d[, dow_ef_f := factor(dow_efectivo, levels = 1:7)]
      d[, grupo_f := factor(grupo_dia, levels = c('laborable', 'sabado', 'domingo_festivo'))]
      # Rezagos en la misma escala que la respuesta: log1p(MW) en renovables, GW en el resto.
      d[, rez_dia_m := if (es_log) log1p(pmax(0, rez_dia)) else rez_dia / 1000]
      d[, rez_sem_m := if (es_log) log1p(pmax(0, rez_sem)) else rez_sem / 1000]
      d[, residual_dia_gw := residual_dia_mw / 1000]
      d
    }
    entreno <- preparar_m2r(entreno)
    objetivo <- preparar_m2r(objetivo)
  }
  # La formula se define solo por atributos observables del entrenamiento y
  # covariables disponibles antes del corte (no usa el resultado pronosticado).
  f <- formula_gam(v, entreno, objetivo, version)
  vars <- all.vars(f)
  vars <- setdiff(vars, 'y_modelo')
  entreno <- entreno[complete.cases(entreno[, ..vars])]
  if (nrow(entreno) < cfg$observaciones_minimas_gam) {
    return(list(y = pred, estado = 'covariables_incompletas', formula = deparse1(f), fit = NULL))
  }
  entreno[, y_modelo := if (es_log) log1p(pmax(0, observado)) else observado]
  fit <- ajustar_bam(f, entreno)
  avisos <- attr(fit, 'avisos')
  if (inherits(fit, 'error')) {
    return(list(y = pred, estado = paste('error_ajuste:', conditionMessage(fit)),
                formula = deparse1(f), fit = NULL))
  }
  if (isTRUE(cfg$segunda_pasada_robusta)) {
    residuo_interno <- entreno$y_modelo - as.numeric(stats::predict(fit, type = 'response'))
    escala <- stats::mad(residuo_interno, na.rm = TRUE)
    if (is.finite(escala) && escala > 1e-8) {
      pesos <- pmin(1, cfg$umbral_huber_mad * escala /
                    pmax(abs(residuo_interno), 1e-8))
      ajustado <- ajustar_bam(f, entreno, pesos)
      if (!inherits(ajustado, 'error')) { fit <- ajustado; avisos <- c(avisos, attr(ajustado, 'avisos')) }
    }
  }
  pred_modelo <- tryCatch(
    as.numeric(stats::predict(fit, newdata = objetivo, type = 'response')),
    error = function(e) e
  )
  if (inherits(pred_modelo, 'error')) {
    return(list(y = pred, estado = paste('error_pronostico:', conditionMessage(pred_modelo)),
                formula = deparse1(f), fit = fit))
  }
  if (es_log) pred_modelo <- expm1(pmin(20, pred_modelo))
  # [V4-4] Solo las series no negativas se truncan en 0.
  pred <- if (v %in% cfg$series_con_signo) pred_modelo else pmax(0, pred_modelo)
  list(y = pred, estado = 'ok', formula = deparse1(f), fit = fit,
       aviso = if (length(avisos)) paste(unique(avisos), collapse = ' | ') else NA_character_)
}

crear_salida <- function(objetivo, v, modelo, pred, n_entreno, cobertura,
                         estado, n_analogos = NA_integer_, regla = NA_character_,
                         inicio_ventana = as.Date(NA), n_dias = NA_integer_) {
  z <- copy(objetivo[, .(t_utc, fecha_local_modelo, corte_utc, periodo,
           observado, naive_168h, calidad_propia, estado_origen,
           hora_modelo, tipo_dia, periodo_navidad, cambio_hora,
           festivo_peso, puente_peso, festivo_fuente_pendiente,
           puente_potencialmente_afectado)])
  z[, `:=`(variable = v, modelo = modelo, esperado = as.numeric(pred),
           n_entrenamiento = as.integer(n_entreno), cobertura_ventana = cobertura,
           estado_ajuste = as.character(estado), n_analogos_m1 = as.integer(n_analogos),
           regla_m1 = as.character(regla),
           inicio_ventana = as.Date(inicio_ventana),  # [V4.1-2]
           n_dias_ventana = as.integer(n_dias))]
  z[, residuo := observado - esperado]
  setcolorder(z, c('t_utc', 'fecha_local_modelo', 'corte_utc', 'periodo',
                   'variable', 'modelo', 'observado', 'esperado', 'residuo',
                   setdiff(names(z), c('t_utc','fecha_local_modelo','corte_utc',
                    'periodo','variable','modelo','observado','esperado','residuo'))))
  z
}

# 4. Reajuste diario y checkpoints --------------------------------------------
fechas <- sort(unique(p$fecha_local_modelo))
fechas <- fechas[fechas >= C$inicio_prediccion & fechas <= C$fin_prediccion]
if (!is.null(C$dias_prueba)) fechas <- head(fechas, C$dias_prueba)
bloques <- split(seq_along(fechas), ceiling(seq_along(fechas) / C$dias_por_bloque))
rutas_bloque <- file.path(dir_bloques, sprintf('bloque_%03d.rds', seq_along(bloques)))

cat('\nFASE 2 / 01d (v4.1, 6 series): M1 + M2 + M2R diario\n')
cat('Dias:', length(fechas), '; series:', length(C$variables),
    '; bloques:', length(bloques), '\n')
for (bb in seq_along(bloques)) {
  if (C$reanudar_bloques && file.exists(rutas_bloque[bb])) {
    cat(sprintf('[%d/%d] Bloque existente, se reutiliza: %s\n',
                bb, length(bloques), basename(rutas_bloque[bb])))
    next
  }
  salidas <- list()
  incidencias <- list()
  n_salida <- 0L
  n_inc <- 0L
  modelos_ultimos <- list()
  for (ii in bloques[[bb]]) {
    dia <- fechas[ii]
    objetivo_dia <- p[fecha_local_modelo == dia]
    corte <- unique(objetivo_dia$corte_utc)
    if (length(corte) != 1L) stop('Fecha de corte ambigua: ', dia)
    for (v in C$variables) {
      objetivo <- objetivo_dia[variable == v]
      if (!nrow(objetivo)) next
      for (modelo in C$modelos) {
        ventana <- if (modelo == 'M1') C$ventana_m1_dias else C$ventana_gam_dias
        inicio <- dia - ventana
        # La condicion de historia no cambia: el primer dia pronosticable es el mismo.
        historia <- inicio >= as.Date('2024-01-01')
        if (modelo == 'M1' && isTRUE(C$ventana_m1_por_dias_elegibles)) {
          # [V4.1-1] Ventana de M1 por dias elegibles.
          # Para que: tomar los 56 dias elegibles mas recientes anteriores al dia
          # objetivo, sin pasar de 112 dias atras. Un dia es elegible si al menos
          # el 80 % de sus horas son elegibles para reajuste.
          previo <- p[variable == v & fecha_local_modelo < dia &
                        fecha_local_modelo >= dia - C$ventana_m1_max_dias]
          dias_ok <- previo[, .(frac = mean(elegible_reajuste %in% TRUE & is.finite(observado))),
                            by = fecha_local_modelo][frac >= C$cobertura_minima_dia]
          setorder(dias_ok, -fecha_local_modelo)
          usados <- head(dias_ok$fecha_local_modelo, C$ventana_m1_dias)
          total <- previo[fecha_local_modelo %in% usados]
          entreno <- total[elegible_reajuste %in% TRUE & is.finite(observado) & t_utc < corte]
          # Cobertura = dias elegibles encontrados / dias pedidos (56).
          fraccion <- length(usados) / C$ventana_m1_dias
          if (length(usados)) inicio <- min(usados)
          n_dias <- length(usados)
        } else {
          total <- p[variable == v & fecha_local_modelo >= inicio &
                       fecha_local_modelo < dia]
          entreno <- total[elegible_reajuste %in% TRUE & is.finite(observado) &
                             t_utc < corte]
          fraccion <- if (nrow(total)) nrow(entreno) / nrow(total) else 0
          n_dias <- uniqueN(total$fecha_local_modelo)
        }
        if (any(entreno$t_utc >= corte)) stop('FUGA temporal en ', v, ', ', dia)
        apta <- historia && fraccion >= C$cobertura_minima
        pred <- rep(NA_real_, nrow(objetivo))
        estado <- 'ventana_insuficiente'
        regla <- rep(NA_character_, nrow(objetivo))
        analogos <- rep(NA_integer_, nrow(objetivo))
        form <- NA_character_
        aviso <- NA_character_
        if (apta) {
          if (modelo == 'M1') {
            res <- predecir_m1(entreno, objetivo, v, C$analogos_minimos_m1)
            pred <- res$y
            analogos <- res$n
            regla <- res$regla
            estado <- if (all(is.na(pred))) 'sin_analogos' else 'ok'
          } else {
            res <- predecir_gam(copy(entreno), copy(objetivo), v, C, version = modelo)
            pred <- res$y
            estado <- res$estado
            form <- res$formula
            if (!is.null(res$aviso)) aviso <- res$aviso
            if (ii == length(fechas) && !is.null(res$fit)) {
              modelos_ultimos[[paste(v, modelo, sep = '_')]] <- res$fit
            }
          }
        }
        n_salida <- n_salida + 1L
        salidas[[n_salida]] <- crear_salida(
          objetivo, v, modelo, pred, nrow(entreno), fraccion,
          estado, analogos, regla, inicio, n_dias)
        if (estado != 'ok' || !is.na(aviso)) {
          n_inc <- n_inc + 1L
          incidencias[[n_inc]] <- data.table(
            fecha_local_modelo = dia, variable = v, modelo = modelo,
            estado = if (estado == 'ok') paste('ok_con_aviso:', aviso) else estado,
            n_entrenamiento = nrow(entreno),
            cobertura_ventana = fraccion, formula = form)
        }
      }
    }
  }
  bloque_actual <- list(
    predicciones = rbindlist(salidas, fill = TRUE),
    incidencias = if (length(incidencias)) rbindlist(incidencias, fill = TRUE)
      else data.table(fecha_local_modelo = as.Date(character()),
                      variable = character(), modelo = character(), estado = character(),
                      n_entrenamiento = integer(), cobertura_ventana = numeric(),
                      formula = character()),
    modelos_ultimos = modelos_ultimos
  )
  saveRDS(bloque_actual, rutas_bloque[bb])
  cat(sprintf('[%d/%d] %s a %s, pronosticos guardados\n', bb, length(bloques),
              as.character(fechas[min(bloques[[bb]])]),
              as.character(fechas[max(bloques[[bb]])])))
}

fragmentos <- lapply(rutas_bloque, readRDS)
pr <- rbindlist(lapply(fragmentos, `[[`, 'predicciones'), use.names = TRUE, fill = TRUE)
inc <- rbindlist(lapply(fragmentos, `[[`, 'incidencias'), use.names = TRUE, fill = TRUE)
setorder(pr, t_utc, variable, modelo)
if (anyDuplicated(pr[, .(variable, t_utc, modelo)])) {
  stop('Predicciones duplicadas por variable, UTC y modelo')
}

# 5. Metricas, comparacion pareada y seleccion SOLO EN 2024 --------------------
pr[, evaluable := is.finite(observado) & is.finite(esperado) &
       calidad_propia == 'observado' &
       periodo != 'evento_cuarentena_provisional']
pr[, dia_especial := tipo_dia != 'laborable' | periodo_navidad %in% TRUE]

metricas_por_grupo <- function(d, grupos) {
  z <- d[evaluable == TRUE]
  if (!nrow(z)) return(data.table())
  z[, {
    ee <- observado - esperado
    pares <- is.finite(naive_168h)
    den <- if (any(pares)) mean(abs(observado[pares] - naive_168h[pares])) else NA_real_
    numer <- if (any(pares)) mean(abs(ee[pares])) else NA_real_
    list(n = .N, MAE_MW = mean(abs(ee)), RMSE_MW = sqrt(mean(ee^2)),
         sesgo_MW = mean(ee), MAE_ingenua_MW = den,
         habilidad_frente_semana = if (is.finite(den) && den > 0)
           1 - numer / den else NA_real_)
  }, by = grupos]
}
met <- metricas_por_grupo(pr, c('variable', 'modelo', 'periodo'))
met_tipo <- metricas_por_grupo(pr, c('variable', 'modelo', 'periodo', 'tipo_dia'))
met_hora <- metricas_por_grupo(pr, c('variable', 'modelo', 'periodo', 'hora_modelo'))

# [V3-5] Seleccion en dos pasos, con reglas fijadas antes de ejecutar.
# Emparejamiento: mismo instante y misma serie, con los TRES modelos disponibles,
# para que todas las comparaciones usen exactamente las mismas horas.
ancho <- dcast(pr[, .(variable, t_utc, modelo, esperado)], variable + t_utc ~ modelo,
               value.var = 'esperado')
base <- unique(pr[, .(variable, t_utc, periodo, calidad_propia, observado, tipo_dia,
                       periodo_navidad)])
pares <- merge(base, ancho, by = c('variable', 't_utc'))
pares <- pares[is.finite(observado) & calidad_propia == 'observado']
for (m in C$modelos) pares <- pares[is.finite(get(m))]
mae <- function(o, e) if (length(o)) mean(abs(o - e)) else NA_real_
seleccion <- rbindlist(lapply(C$variables, function(v) {
  x <- pares[variable == v & periodo == C$periodo_seleccion]
  s <- x[tipo_dia != 'laborable' | periodo_navidad %in% TRUE]
  mae1 <- mae(x$observado, x$M1)
  mae_base <- mae(x$observado, x$M2)
  mae_rez <- if ('M2R' %in% C$modelos) mae(x$observado, x$M2R) else NA_real_
  # Paso (a): version del GAM con menor MAE en seleccion_2024.
  gam <- if (is.finite(mae_rez) && mae_rez <= mae_base) 'M2R' else 'M2'
  mae2 <- if (gam == 'M2R') mae_rez else mae_base
  me1 <- mae(s$observado, s$M1)
  me2 <- mae(s$observado, s[[gam]])
  # Paso (b): regla M1 frente a GAM (sin cambios respecto a la version anterior).
  especiales_suf <- nrow(s) >= C$minimo_horas_especiales
  mejora <- is.finite(mae1) && is.finite(mae2) &&
    mae2 <= (1 - C$mejora_minima_mae_gam) * mae1
  sin_deterioro <- especiales_suf && is.finite(me1) && is.finite(me2) &&
    me2 <= (1 + C$deterioro_max_dias_especiales) * me1
  elegido <- if (mejora && sin_deterioro) gam else 'M1'
  sin_gam <- nrow(x) == 0L
  data.table(variable = v, n_pareadas = nrow(x),
    MAE_M1_MW = mae1, MAE_M2_MW = mae_base, MAE_M2R_MW = mae_rez,
    mejora_M2R_sobre_M2_pct = if (is.finite(mae_base) && mae_base > 0) 100 * (1 - mae_rez / mae_base) else NA_real_,
    version_gam = gam,
    mejora_GAM_pct = if (is.finite(mae1) && mae1 > 0) 100 * (1 - mae2 / mae1) else NA_real_,
    n_horas_especiales = nrow(s),
    MAE_especial_M1_MW = me1, MAE_especial_GAM_MW = me2,
    criterio_mejora = mejora, criterio_dias_especiales = sin_deterioro,
    modelo_elegido = elegido,
    razon = if (sin_gam) 'M1_porque_GAM_no_produjo_predicciones_revisar_incidencias'
      else if (!especiales_suf) 'M1_por_escasez_de_dias_especiales'
      else if (elegido != 'M1') paste0(gam, '_supera_criterios_2024')
      else 'M1_por_parsimonia')
}), fill = TRUE)
if (any(seleccion$n_pareadas < 100L)) {
  warning('Alguna variable tiene menos de 100 horas pareadas en 2024; ',
          'NO se debe considerar definitiva su seleccion')
}
pr <- merge(pr, seleccion[, .(variable, modelo_elegido)],
            by = 'variable', all.x = TRUE, sort = FALSE)
pr[, seleccionado := modelo == modelo_elegido]
pr_sel <- pr[seleccionado == TRUE]

# 6. Bandas empiricas exploratorias, usando SOLO nov-dic 2024 ---------------
# Estos cuantiles son globales por serie/modelo y NO equivalen a intervalos
# condicionales correctos para todas las estaciones o horas. Su cobertura
# posterior se diagnostica, no se garantiza.
calibracion <- pr[periodo == C$periodo_calibracion & evaluable == TRUE]
if (nrow(calibracion)) {
  q <- calibracion[, .(n_calibracion = .N,
      q_inferior = as.numeric(quantile(residuo, C$alpha_banda_empirica/2,
                                     na.rm = TRUE)),
      q_superior = as.numeric(quantile(residuo, 1-C$alpha_banda_empirica/2,
                                     na.rm = TRUE))),
    by = .(variable, modelo)]
} else {
  q <- data.table(variable = character(), modelo = character(),
                  n_calibracion = integer(), q_inferior = numeric(),
                  q_superior = numeric())
}
pr <- merge(pr, q, by = c('variable','modelo'), all.x = TRUE, sort = FALSE)
# [V4-4] El limite inferior se trunca en 0 solo en series no negativas.
pr[, `:=`(limite_inferior = fifelse(variable %in% C$series_con_signo,
                                    esperado + q_inferior, pmax(0, esperado + q_inferior)),
          limite_superior = esperado + q_superior)]
pr[, cubierto_banda := is.finite(observado) & is.finite(limite_inferior) &
        is.finite(limite_superior) & observado >= limite_inferior &
        observado <= limite_superior]
pr[!is.finite(esperado) | !is.finite(observado), cubierto_banda := NA]
cobertura_bandas <- pr[evaluable == TRUE & !is.na(cubierto_banda),
  .(n = .N, cobertura_empirica = mean(cubierto_banda)),
  by = .(variable, modelo, periodo)]
pr_sel <- pr[seleccionado == TRUE]

# 7. Guardar entregables -------------------------------------------------------
saveRDS(pr, file.path(C$salida, '01d_predicciones_ambos_modelos.rds'))
saveRDS(pr_sel, file.path(C$salida, '01d_predicciones_seleccionadas.rds'))
if (isTRUE(C$guardar_csv)) {
  fwrite(pr, file.path(C$salida, '01d_predicciones_ambos_modelos.csv'),
         bom = TRUE, dateTimeAs = 'ISO')
  fwrite(pr_sel, file.path(C$salida, '01d_predicciones_seleccionadas.csv'),
         bom = TRUE, dateTimeAs = 'ISO')
}
fwrite(met, file.path(C$salida, '01d_metricas_generales.csv'), bom = TRUE)
fwrite(met_tipo, file.path(C$salida, '01d_metricas_por_tipo_dia.csv'), bom = TRUE)
fwrite(met_hora, file.path(C$salida, '01d_metricas_por_hora.csv'), bom = TRUE)
fwrite(seleccion, file.path(C$salida, '01d_seleccion_modelos_2024.csv'), bom = TRUE)
fwrite(q, file.path(C$salida, '01d_cuantiles_bandas_calibracion.csv'), bom = TRUE)
fwrite(cobertura_bandas, file.path(C$salida, '01d_cobertura_bandas.csv'), bom = TRUE)
fwrite(inc, file.path(C$salida, '01d_incidencias_modelado.csv'), bom = TRUE)
ultima_corrida <- fragmentos[[length(fragmentos)]]$modelos_ultimos
if (length(ultima_corrida)) {
  saveRDS(ultima_corrida, file.path(C$salida, '01d_gam_ultimo_ajuste_por_serie.rds'))
}
# Figuras opcionales; si ggplot2 no esta instalado, el modelado sigue igual.
if (requireNamespace('ggplot2', quietly = TRUE)) {
  dir_fig <- file.path(C$salida, 'figuras')
  dir.create(dir_fig, showWarnings = FALSE, recursive = TRUE)
  for (v in C$variables) {
    vista <- pr[variable == v, .(t_utc, modelo, observado, esperado)]
    vista <- dcast(vista, t_utc + observado ~ modelo, value.var = 'esperado')
    for (momento in c('2024-10-01', '2025-04-26')) {
      inicio_g <- as.POSIXct(paste(momento, '00:00:00'), tz = 'UTC')
      vista_g <- vista[t_utc >= inicio_g & t_utc < inicio_g + 7 * 86400]
      if (!nrow(vista_g)) next
      grafico_largo <- melt(vista_g, id.vars = 't_utc',
                            measure.vars = intersect(c('observado', C$modelos),
                                                     names(vista_g)),
                            variable.name = 'serie', value.name = 'MW')
      gg <- ggplot2::ggplot(grafico_largo,
                            ggplot2::aes(x = t_utc, y = MW, linetype = serie)) +
        ggplot2::geom_line(na.rm = TRUE, linewidth = 0.5) +
        ggplot2::labs(title = paste(v, '|', momento), x = 'Instante UTC',
                      y = 'Potencia (MW)', linetype = 'Serie') +
        ggplot2::theme_bw()
      ggplot2::ggsave(file.path(dir_fig, paste0('referencias_', v, '_',
                     momento, '.png')), plot = gg, width = 10, height = 4,
                     units = 'in', dpi = 160)
    }
  }
}
writeLines(capture.output(sessionInfo()), file.path(C$salida, '01d_sesion_R.txt'))
bitacora <- c(
  'FASE 2 - PASO 01d (v4.1) | ESIOS | REFERENCIAS M1 + GAM | 6 SERIES',
  paste('Fecha de ejecucion:', Sys.time()),
  paste('Entrada:', C$entrada),
  paste('Predicciones:', nrow(pr)),
  paste('Dias procesados:', length(fechas)),
  paste('Corte: medianoche local Europe/Madrid, convertido a UTC'),
  paste('Ventanas M1/M2 (dias):', C$ventana_m1_dias, '/', C$ventana_gam_dias),
  paste('M1 por dias elegibles:', isTRUE(C$ventana_m1_por_dias_elegibles),
        '| retroceso maximo (dias):', C$ventana_m1_max_dias,
        '| cobertura minima por dia:', C$cobertura_minima_dia),
  paste('Cobertura minima:', C$cobertura_minima),
  paste('Segunda pasada robusta:', C$segunda_pasada_robusta),
  'Seleccion: solo seleccion_2024; 2025 nunca decide el modelo.',
  'Entrenamiento: excluye horas no elegibles y cuarentena provisional.',
  paste('Series con calendario completo:', paste(C$series_calendario, collapse = ', ')),
  paste('Series de respuesta (demanda residual rezagada 168 h en M2; dia anterior elegible en M2R):',
        paste(C$series_respuesta, collapse = ', ')),
  paste('Series con signo (sin truncar en 0):', paste(C$series_con_signo, collapse = ', ')),
  'M2R: rezagos elegibles de la propia serie (dia anterior y semana anterior) y forma diaria por tipo de dia.',
  'Seleccion en dos pasos: version del GAM con menor MAE en seleccion_2024; luego M1 frente a GAM.',
  'Eolica: ultimo valor anterior al corte, maximo 30 horas.',
  'Bandas empiricas globales exploratorias calibradas con noviembre-diciembre 2024.',
  'PRECAUCION: bandas, pesos poblacionales y fin de cuarentena son provisionales.'
)
writeLines(bitacora, file.path(C$salida, '01d_bitacora.txt'))
cat('\n=== FASE 2 / PASO 1d FINALIZADO ===\n')
print(seleccion[, .(variable, n_pareadas, MAE_M1_MW, MAE_M2_MW, MAE_M2R_MW, version_gam,
                    modelo_elegido, razon)])
cat('\nResultados:', C$salida, '\n')
cat('Predicciones con valores esperados disponibles:', sum(is.finite(pr$esperado)),
    'de', nrow(pr), '\n')
cat('Incidencias no OK:', nrow(inc), '\n')
