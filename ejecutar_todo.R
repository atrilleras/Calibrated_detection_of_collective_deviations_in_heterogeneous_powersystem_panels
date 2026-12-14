# =============================================================================
# ejecutar_todo.R
# Para qué: reproducir, en el orden correcto, todos los resultados del artículo
# a partir de los datos originales. Ejecutar desde la raíz del repositorio:
#   source("ejecutar_todo.R", encoding = "UTF-8")
# Requisito previo: los datos de ESIOS en datos_originales/ (ver LEEME_datos.md).
# Cada script deja sus salidas en una carpeta resultados_*/ y su sesión de R.
# Tiempo aproximado: varias horas (01d y 03b son las etapas más costosas).
# =============================================================================

# Para qué: encontrar una entrada en datos_originales/ o en la raíz, o detener
# la ejecución con un mensaje claro si falta.
buscar <- function(nombre) {
  for (ruta in c(file.path("datos_originales", nombre), nombre))
    if (file.exists(ruta)) return(ruta)
  stop("Falta la entrada: ", nombre, " (ver datos_originales/LEEME_datos.md)", call. = FALSE)
}

# Para qué: ejecutar un script de R/ en un entorno limpio e informar el avance.
correr <- function(script) {
  ruta <- file.path("R", script)
  if (!file.exists(ruta)) stop("Falta el script: ", ruta, call. = FALSE)
  message("\n==== ", format(Sys.time(), "%H:%M:%S"), "  ", script, " ====")
  source(ruta, encoding = "UTF-8", local = new.env())
}

# --- 0. Entradas que no genera ningún script ---------------------------------
zip_5min <- buscar("ESIOS_2024_2025.zip")
invisible(lapply(c("ESIOS_generacion_2024_2025_ENTREGA.zip",
                   "ESIOS_bombeo_2024_2025_FINAL.zip",
                   "catalogo_eventos_2024_2025_completo.csv",
                   "festivos_ccaa_peninsulares_2024_2025.csv",
                   "poblacion_ccaa_peninsulares.csv"), buscar))
# Para qué: 03a, 03b y 04 leen el catálogo v3 desde la raíz.
file.copy(buscar("catalogo_eventos_2024_2025_v3.csv"),
          "catalogo_eventos_2024_2025_v3.csv", overwrite = TRUE)

# --- 1. Preparación de los datos ----------------------------------------------
correr("00_auditoria_exploracion_ESIOS.R")    # integración y auditoría inicial
correr("00b_cierre_auditoria_ESIOS.R")        # verificación del panel
correr("00c_calendario_ESIOS.R")              # calendario peninsular
correr("00d_panel_horario_ESIOS.R")           # panel horario (hidráulica, bombeo, nuclear)
correr("01a_preparar_panel_modelado_ESIOS.R") # panel de modelado (4 series)
correr("01c_integrar_calendario_ESIOS.R")     # panel + calendario

# Para qué: 05 verifica la definición de las series hidráulicas consultando la
# API; solo se ejecuta si existe la variable de entorno ESIOS_TOKEN.
if (nzchar(Sys.getenv("ESIOS_TOKEN"))) correr("05_verificacion_hidraulica_bombeo.R")

correr("01c2_agregar_hidraulica_bombeo_ESIOS.R") # panel de 6 series

# --- 2. Referencias, episodios y calibración ------------------------------------
correr("01d_estimar_referencias_ESIOS.R")     # M1, M2 y M2R; selección por serie
correr("02_fase3_episodios_ESIOS.R")          # desviaciones, episodios y umbral
correr("02b_verificaciones_revision_ESIOS.R") # verificaciones de la calibración

# --- 3. Validación y caracterización ----------------------------------------------
correr("03a_controles_negativos_ESIOS.R")     # ventanas de control
correr("03b_validacion_ESIOS.R")              # tasas, eventos, comparadores, inyecciones
# Para qué: 04 lee los CSV de 5 min de abril de 2025 desde ESIOS_2024_2025/.
unzip(zip_5min, exdir = "ESIOS_2024_2025")
correr("04_caracterizacion_ESIOS.R")          # apagón, régimen posterior, inventario

message("\nFlujo completo. Resultados en las carpetas resultados_*/")
