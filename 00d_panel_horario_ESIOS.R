# =============================================================================
# PROYECTO ESIOS | ETAPA 00d: PANEL HORARIO PENINSULAR
# =============================================================================
# Ejecutar desde la raíz del proyecto, después de 00:
#   source('R/00d_panel_horario_ESIOS.R', encoding = 'UTF-8')
#
# Para qué: construir panel_horario_peninsular_2024_2025.csv, que usan
#   01c2 (hidráulica neta, consumo y turbinación de bombeo, y su trazabilidad)
#   y 04 (nuclear horaria tras el apagón).
#
# Entrada: resultados_00/panel_integrado_exploratorio.rds (de 00)
# Salida:  panel_horario_peninsular_2024_2025.csv (en la raíz del proyecto)
#
# Reemplaza a la versión original del panel horario, que dependía de scripts
# auxiliares no conservados. Se verificó que reproduce el archivo usado en el
# análisis: las columnas que leen 01c2 y 04 coinciden exactamente.
# No imputa ni modifica valores observados: solo cambia el signo del consumo de
# bombeo, calcula identidades contables y redondea a 3 decimales (MW).
# =============================================================================

suppressPackageStartupMessages(library(data.table))

CFG00D <- list(
  entrada    = 'resultados_00/panel_integrado_exploratorio.rds',
  salida     = 'panel_horario_peninsular_2024_2025.csv',
  # Para qué: ventana común de demanda (5 min) y generación horaria.
  inicio_utc = as.POSIXct('2024-01-01 00:00:00', tz = 'UTC'),
  fin_utc    = as.POSIXct('2025-12-31 22:00:00', tz = 'UTC'),
  decimales  = 3L
)

if (!file.exists(CFG00D$entrada)) stop('Falta ', CFG00D$entrada, ': ejecutar antes 00.')
p <- as.data.table(readRDS(CFG00D$entrada))
p[, fecha_utc := as.POSIXct(fecha_utc, tz = 'UTC')]

# --- 1. Recorte a la ventana común -------------------------------------------
# Para qué: la demanda de 5 min termina el 31-dic-2025 a las 22:55 UTC.
P <- p[fecha_utc >= CFG00D$inicio_utc & fecha_utc <= CFG00D$fin_utc]
setorder(P, fecha_utc)
stopifnot(nrow(P) == 17543L, !anyDuplicated(P$fecha_utc))

# --- 2. Series y variables derivadas -------------------------------------------
# Para qué:
#   consumo_bombeo          -> magnitud positiva (ESIOS lo publica negativo); los
#                              valores originales positivos se marcan.
#   hidraulica_bruta        -> el indicador hidráulico es neto del consumo de bombeo.
#   hidraulica_convencional -> bruta menos turbinación de bombeo.
#   demanda_residual        -> demanda menos eólica y fotovoltaica.
r <- function(x) round(x, CFG00D$decimales)
H <- P[, .(
  fecha_utc,
  demanda             = r(demanda_real),
  hidraulica_neta     = r(hidraulica),
  nuclear             = r(nuclear),
  ciclo_combinado     = r(ciclo_combinado),
  eolica              = r(eolica),
  fotovoltaica        = r(solar_fotovoltaica),
  consumo_bombeo      = r(-consumo_bombeo),
  turbinacion_bombeo  = r(turbinacion_bombeo),
  consumo_bombeo_neg_original = as.integer(-consumo_bombeo < 0),
  hidraulica_bruta    = r(hidraulica - consumo_bombeo),
  hidraulica_convencional = r(hidraulica - consumo_bombeo - turbinacion_bombeo),
  demanda_residual    = r(demanda_real - eolica - solar_fotovoltaica),
  n_registros_5min_demanda = n_puntos_5min,
  traza_hidraulica, traza_nuclear, traza_ciclo_combinado, traza_eolica,
  traza_solar_fotovoltaica, traza_consumo_bombeo, traza_turbinacion_bombeo
)]

# --- 3. Controles ----------------------------------------------------------------
# Para qué: comprobar las identidades contables antes de guardar.
stopifnot(H[, max(abs(hidraulica_bruta - (hidraulica_neta + consumo_bombeo)))] < 0.01,
          H[, max(abs(hidraulica_convencional - (hidraulica_bruta - turbinacion_bombeo)))] < 0.01,
          !anyNA(H$hidraulica_neta), !anyNA(H$consumo_bombeo), !anyNA(H$turbinacion_bombeo))

# --- 4. Guardar ----------------------------------------------------------------------
H[, fecha_utc := format(fecha_utc, '%Y-%m-%d %H:%M:%S+00:00', tz = 'UTC')]
fwrite(H, CFG00D$salida)
message('00d completado: ', nrow(H), ' horas en ', CFG00D$salida,
        ' (md5 ', tools::md5sum(CFG00D$salida), ')')
