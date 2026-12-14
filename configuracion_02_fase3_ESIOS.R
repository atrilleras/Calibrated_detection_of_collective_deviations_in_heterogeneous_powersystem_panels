# ================================================================
# ESIOS | FASE 3: PARÁMETROS PREDEFINIDOS (fijados el 1-dic-2026,
# antes de mirar los resultados de 2025)
# Se carga con source('configuracion_02_fase3_ESIOS.R')
# NO modificar a partir de los resultados de 2025. Cualquier cambio posterior
# se declara como desviación del protocolo en la bitácora.
# ================================================================
CFG3 <- list(
  entrada = 'resultados_01d_6series_v41_sin1sep/01d_predicciones_seleccionadas.rds',
  salida  = 'resultados_02_fase3',
  series  = c('demanda_real', 'eolica', 'solar_fotovoltaica', 'ciclo_combinado',
              'hidraulica_convencional', 'saldo_bombeo'),
  zona_local = 'Europe/Madrid',

  # ---- Periodos -------------------------------------------------------------
  # Calibración: residuos fuera de muestra de 2024 (todo lo disponible).
  calibracion = as.Date(c('2024-03-25', '2024-12-31')),
  # Evaluación empírica fuera de muestra y aplicación.
  periodos = list(
    calibracion_2024  = as.Date(c('2024-03-25', '2024-12-31')),
    preapagon_2025    = as.Date(c('2025-01-01', '2025-04-27')),
    apagon_ventana    = as.Date(c('2025-04-28', '2025-05-10')),
    posterior_2025    = as.Date(c('2025-05-11', '2025-12-31'))),

  # ---- Etapa 3: desviaciones individuales -----------------------------------
  # z = (residuo − mediana) / escala, por serie × hora del modelo × estación,
  # estimadas SOLO con el periodo de calibración (fijas después).
  meses_calidos = 4:9,            # estación cálida abr–sep; fría oct–mar
  piso_escala_rel = 0.25,         # escala mínima = 25 % de la mediana de escalas de la serie
  umbral_z = 3,                   # |z| >= 3 marca desviación individual
  # Criterio relativo de colapso (series no negativas): observado < 10 % del
  # esperado cuando lo esperado es relevante (>= 25 % del p95 observado en calibración).
  colapso_fraccion = 0.10,
  colapso_min_esperado_rel = 0.25,
  series_colapso = c('demanda_real', 'eolica', 'solar_fotovoltaica', 'ciclo_combinado',
                     'hidraulica_convencional'),

  # ---- Etapas 4–5: rejilla evaluada CONJUNTAMENTE ---------------------------
  # m: persistencia (horas consecutivas con desviación del mismo signo).
  # k: mínimo de series activas a la vez para abrir un episodio.
  rejilla_m = 1:3,
  rejilla_k = 2:4,
  fusion_hueco_h = 1,             # episodios separados por <= 1 h se fusionan
  # Estadístico de episodio: masa S = suma de K_t en el episodio
  # (combina duración y participación). D y P se informan aparte.

  # ---- Calibración a nivel de episodio --------------------------------------
  # Tasa nominal de episodios falsos por año (detector principal) y sensibilidades.
  lambda_nominal = 12,
  lambda_sensibilidad = c(4, 24),
  # Bootstrap por bloques móviles circulares de días, sincronizado en las 6 series.
  bloque_dias_principal = 7L,
  bloques_sensibilidad = c(1L, 3L, 14L),
  dias_replica = 365L,
  B_tasas = 1000L,       # réplicas para la distribución nula de S por configuración
  B_conjunto = 1000L,    # réplicas INDEPENDIENTES para calibrar el detector conjunto
  B_sensibilidad = 500L, # réplicas (cada conjunto) en la sensibilidad a la longitud de bloque
  # Detector de comparación: detección individual (k = 1), calibrado igual.
  comparar_individual = TRUE,
  # ---- Sensibilidad (añadida el 1-dic-2026, tras la primera corrida) ---------
  # Escalas móviles: desde 2025, centro y escala se reestiman cada mes con los
  # 12 meses anteriores (horas evaluables). Prevista en la línea de acción del
  # 7-nov-2026 como recalibración móvil; NO sustituye al detector principal.
  escalas_moviles = list(activar = TRUE, meses_ventana = 12L,
                         desde = as.Date('2025-01-01')),
  semilla = 20261201L
)
