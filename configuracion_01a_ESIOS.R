# =============================================================================
# configuracion_01a_ESIOS.R
# Para qué: fijar los parámetros de la etapa 01a (periodos, ventanas, variables).
# Reconstruido a partir de resultados_01a/01_configuracion_congelada.rds, que
# guarda la configuración usada en la corrida original (verificado con identical()).
# =============================================================================
CFG01 <- list(
  zona_local            = "Europe/Madrid",
  inicio_local          = as.Date("2024-01-01"),
  fin_local             = as.Date("2025-12-31"),
  primer_pronostico     = as.Date("2024-03-25"),   # fin del arranque de 84 días
  fin_seleccion         = as.Date("2024-10-31"),   # periodo de selección de modelos
  fin_calibracion       = as.Date("2024-12-31"),
  inicio_evento         = as.Date("2025-04-28"),   # apagón
  fin_cuarentena_apagon = as.Date("2025-05-10"),
  ventana_m1_semanas    = 8L,
  ventana_gam_semanas   = 12L,
  horizonte_pronostico  = "dia_local_siguiente",
  reajuste              = "diario",
  variables_modelado    = c("demanda_real", "eolica", "solar_fotovoltaica", "ciclo_combinado"),
  horas_referencia      = c(demanda_real = "local", eolica = "UTC",
                            solar_fotovoltaica = "UTC", ciclo_combinado = "local"),
  quitar_1sep2024_sin_confirmacion = FALSE,
  tabla_calendario      = "datos_originales/calendario_festivos_puentes_2024_2025.csv",
  directorio_salida     = "resultados_01a"
)
