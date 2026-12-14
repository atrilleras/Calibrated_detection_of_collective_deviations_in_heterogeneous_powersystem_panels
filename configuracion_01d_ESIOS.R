# ================================================================
# ESIOS | FASE 2, PASO 1d: PARAMETROS PREDEFINIDOS DE M1, M2 Y M2R (v4.1, 6 series)
# Se carga con source('configuracion_01d_ESIOS.R')
# NO modificar basandose en los resultados de 2025.
# ================================================================
CFG01D <- list(
  # [V4] Panel de 6 series construido por 01c2 (30-nov-2026).
  entrada = 'resultados_01c/01_panel_modelado_calendario_6series.rds',
  # [V4] Carpeta nueva para conservar la corrida v3 de 4 series.
  # [V4.1] Panel de 01c2 v2 (1-sep-2024 excluido en demanda y fotovoltaica).
  salida = 'resultados_01d_6series_v41_sin1sep',
  zona_local = 'Europe/Madrid',
  variables = c('demanda_real', 'eolica', 'solar_fotovoltaica', 'ciclo_combinado',
                'hidraulica_convencional', 'saldo_bombeo'),
  # [V4] Series con calendario completo (hora local, tipo de dia, festivos, puentes,
  # Navidad, cambio de hora; forma diaria por tipo de dia en M2R y M1 por tipo de dia).
  series_calendario = c('demanda_real', 'ciclo_combinado',
                        'hidraulica_convencional', 'saldo_bombeo'),
  # [V4] Series de respuesta del sistema: reciben la demanda residual rezagada
  # (168 h en M2; dia anterior elegible en M2R).
  series_respuesta = c('ciclo_combinado', 'hidraulica_convencional', 'saldo_bombeo'),
  # [V4] Series que pueden ser negativas: su pronostico y su banda no se truncan en 0.
  series_con_signo = c('saldo_bombeo'),
  inicio_prediccion = as.Date('2024-03-25'),
  fin_prediccion = as.Date('2025-12-31'),
  # El pronostico de cada dia se emite a las 00:00 hora local.
  ventana_m1_dias = 56L,
  # [V4.1] Ventana de M1 por DIAS ELEGIBLES (decision del autor, 30-nov-2026):
  # M1 usa los ventana_m1_dias dias elegibles mas recientes, retrocediendo como
  # maximo ventana_m1_max_dias dias de calendario. Un dia es elegible si al menos
  # cobertura_minima_dia de sus horas son elegibles para reajuste. Evita que la
  # cuarentena del apagon deje a M1 sin prediccion durante semanas.
  ventana_m1_por_dias_elegibles = TRUE,
  ventana_m1_max_dias = 112L,
  cobertura_minima_dia = 0.80,
  ventana_gam_dias = 84L,
  cobertura_minima = 0.80,
  analogos_minimos_m1 = 3L,
  observaciones_minimas_gam = 500L,
  # Regla de seleccion SOLO con pronosticos marzo-octubre 2024.
  mejora_minima_mae_gam = 0.05,
  deterioro_max_dias_especiales = 0.10,
  minimo_horas_especiales = 24L,
  periodo_seleccion = 'seleccion_2024',
  periodo_calibracion = 'calibracion_2024',
  alpha_banda_empirica = 0.10,
  # M2: respuesta log1p para renovables, inversion con expm1.
  transformar_renovables = TRUE,
  # La ponderacion robusta es opcional; no cambia el protocolo de exclusion.
  segunda_pasada_robusta = FALSE,
  umbral_huber_mad = 2.5,
  usar_persistencia_eolica = TRUE,
  max_edad_persistencia_horas = 30,
  # Ciclo: residual de demanda conocido 168 h antes, no contemporaneo.
  rezago_residual_horas = 168L,
  # ---- [V3] GAM con rezagos (M2R), 17-nov-2026 -------------------------------
  # Modelos estimados en cada dia: M1 (calendario), M2 (GAM base), M2R (GAM con
  # rezagos y forma del dia por tipo de dia; Fan y Hyndman 2012).
  modelos = c('M1', 'M2', 'M2R'),
  # Rezago diario: valor ELEGIBLE mas reciente de la misma hora UTC, buscando
  # hacia atras 1, 2, ..., rezago_dia_max dias.
  rezago_dia_max = 7L,
  # Rezago semanal: valor ELEGIBLE de la misma hora UTC hace 1, 2, ..., semanas_max
  # semanas (mismo dia de la semana).
  rezago_semanas_max = 4L,
  # Grados de libertad maximos de los terminos suaves de rezagos.
  k_rezagos = 5L,
  # Regla de version del GAM (fijada antes de ejecutar): en seleccion_2024 se
  # conserva la version con menor MAE (M2 o M2R) y despues se aplica la regla
  # M1 frente a GAM de siempre.
  regla_version_gam = 'menor_MAE_seleccion_2024',
  # Reajuste diario; bloques son solo checkpoints de computacion.
  dias_por_bloque = 14L,
  reanudar_bloques = TRUE,
  # NULL = ejecutar todos los dias; para prueba usar 3L, sin publicar esas salidas.
  dias_prueba = NULL,
  guardar_csv = TRUE,
  semilla = 20261112L
)
