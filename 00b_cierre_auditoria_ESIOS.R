# ============================================================================
# ESIOS | ETAPA 00b: VERIFICACION FINAL DEL PANEL (sin alterar valores)
# Fecha: 2026-11-11
# Entrada: resultados_00/panel_integrado_exploratorio.csv
# Objetivo: verificar integridad, preservar trazabilidad y preparar un panel
#           CANDIDATO para la estimacion de referencias en la etapa 01.
# No imputa, corrige signos, ajusta modelos ni utiliza eventos como predictoras.
# ============================================================================

if (!requireNamespace("data.table", quietly = TRUE)) {
  stop("Instale el paquete: install.packages('data.table')")
}
library(data.table)

# Priorizar la salida RDS original: conserva las clases POSIXct y Date.
rutas_entrada <- c(
  "resultados_primera_revision/panel_integrado_exploratorio.rds",
  "resultados_00/panel_integrado_exploratorio.rds",
  "resultados_primera_revision/panel_integrado_exploratorio.csv",
  "resultados_00/panel_integrado_exploratorio.csv"
)
disponibles <- rutas_entrada[file.exists(rutas_entrada)]
if (!length(disponibles)) {
  stop("No se encontro el panel. Directorio actual: ", getwd(),
       ". Revise la carpeta resultados_primera_revision/ o resultados_00/.")
}
entrada <- disponibles[1L]
cat("Entrada utilizada: ", normalizePath(entrada), "\n", sep = "")
salida <- "resultados_00b"
dir.create(salida, showWarnings = FALSE, recursive = TRUE)

if (grepl("\\.rds$", entrada, ignore.case = TRUE)) {
  panel <- as.data.table(readRDS(entrada))
} else {
  panel <- fread(entrada, na.strings = c("", "NA", "NaN"),
                 showProgress = FALSE)
}
requeridas <- c(
  "fecha_utc", "fecha_local", "demanda_real", "eolica",
  "solar_fotovoltaica", "hidraulica", "nuclear", "ciclo_combinado",
  "consumo_bombeo", "turbinacion_bombeo", "n_puntos_5min",
  "n_validos_5min", "hay_dato_no_original", "revisar_fecha_1sep2024",
  "hidraulica_convencional_candidata", "n_eventos"
)
faltan_columnas <- setdiff(requeridas, names(panel))
if (length(faltan_columnas)) {
  stop("Faltan columnas requeridas: ", paste(faltan_columnas, collapse = ", "))
}

# La clave de integración es UTC. Si el objeto ya contiene POSIXct,
# conservar sus instantes: NO transformar fechas POSIXct a texto y viceversa.
if (inherits(panel[["fecha_utc"]], "POSIXt")) {
  panel[, instante_utc := as.POSIXct(fecha_utc, tz = "UTC")]
} else {
  texto_fecha <- as.character(panel[["fecha_utc"]])
  texto_fecha <- gsub("T", " ", texto_fecha, fixed = TRUE)
  texto_fecha <- sub("(Z|\\+00:00)$", "", texto_fecha)
  panel[, instante_utc := as.POSIXct(
    texto_fecha, format = "%Y-%m-%d %H:%M:%S", tz = "UTC"
  )]
}

cat("Clase original fecha_utc: ", paste(class(panel$fecha_utc), collapse = "/"), "\n", sep = "")
cat("Instantes UTC no interpretables: ", sum(is.na(panel$instante_utc)), "\n", sep = "")
if (anyNA(panel$instante_utc)) {
  print(head(panel[is.na(instante_utc), .(fecha_utc)], 5L))
  stop("Existen fechas UTC no interpretables: revise el formato mostrado.")
}
setorder(panel, instante_utc)
repetidas <- anyDuplicated(panel$instante_utc)
if (repetidas) {
  print(head(panel[duplicated(instante_utc) | duplicated(instante_utc, fromLast = TRUE),
                   .(fecha_utc, instante_utc)], 10L))
  stop("Hay instantes UTC repetidos.")
}
if (nrow(panel) != 17544L) {
  warning("El panel no tiene 17.544 horas: ", nrow(panel))
}
intervalos <- as.numeric(diff(panel$instante_utc), units = "hours")
if (anyNA(intervalos) || any(abs(intervalos - 1) > 1e-8)) {
  stop("Hay interrupciones o frecuencias distintas de una hora en UTC")
}
cat("Validación temporal correcta: ", nrow(panel),
    " horas, sin nulos, sin duplicados y con paso de 1 hora.\n", sep = "")

# Recalcular fecha local exclusivamente para verificar limites; NO desplazar
# las observaciones ni eliminar la hora repetida del cambio de horario.
panel[, fecha_local_calculada := as.Date(format(
  instante_utc, "%Y-%m-%d", tz = "Europe/Madrid"
))]
panel[, fecha_local_original := as.Date(fecha_local)]
if (any(panel$fecha_local_calculada != panel$fecha_local_original)) {
  warning("La fecha local no coincide con la conversion UTC en algunas filas")
}

# Marcadores: la ausencia de marca no demuestra normalidad estadistica.
panel[, dentro_periodo_local := fecha_local_calculada >= as.Date("2024-01-01") &
                            fecha_local_calculada <= as.Date("2025-12-31")]
panel[, demanda_hora_completa := !is.na(demanda_real) &
                                 !is.na(n_puntos_5min) & n_puntos_5min == 12 &
                                 !is.na(n_validos_5min) & n_validos_5min == 12]
panel[, dato_intervenido := hay_dato_no_original %in% TRUE]
panel[, revisar_hidraulica_derivada :=
        !is.na(hidraulica_convencional_candidata) &
        hidraulica_convencional_candidata < 0]
panel[, revisar_convencion_bombeo := !is.na(consumo_bombeo) & consumo_bombeo > 0]
panel[, revisar_1sep2024 := revisar_fecha_1sep2024 %in% TRUE]

# Periodo comun: las horas con problema de trazabilidad se MARCAN, no se
# eliminan del panel. La primera hora local de 2024 no esta en los archivos
# horarios aportados y se documenta; no se inventa.
panel_candidato <- panel[dentro_periodo_local & demanda_hora_completa]
panel_candidato[, elegible_estimacion_conservadora := !dato_intervenido]

resumen <- data.table(
  comprobacion = c(
    "Horas del panel UTC", "Saltos UTC distintos de una hora",
    "Horas fuera del intervalo local 2024-2025",
    "Horas sin demanda de 12 muestras validas",
    "Horas comunes en el panel candidato",
    "Horas con dato recuperado o interpolado (panel total)",
    "Horas del 1-sep-2024 marcadas para revision",
    "Valores negativos de hidraulica convencional candidata",
    "Valores positivos de consumo de bombeo",
    "Horas del candidato elegibles con exclusion conservadora"
  ),
  valor = c(
    nrow(panel),
    sum(as.numeric(diff(panel$instante_utc), units = "hours") != 1),
    sum(!panel$dentro_periodo_local),
    sum(!panel$demanda_hora_completa),
    nrow(panel_candidato),
    sum(panel$dato_intervenido),
    sum(panel$revisar_1sep2024),
    sum(panel$revisar_hidraulica_derivada),
    sum(panel$revisar_convencion_bombeo),
    sum(panel_candidato$elegible_estimacion_conservadora)
  )
)

# No combinar calendarios de eventos con variables predictoras: los eventos
# documentados se reservan para el estudio contextual y la validacion.
incidencias <- panel[
  !dentro_periodo_local | !demanda_hora_completa | dato_intervenido |
    revisar_hidraulica_derivada | revisar_convencion_bombeo | revisar_1sep2024,
  .(fecha_utc, fecha_local, demanda_hora_completa, dato_intervenido,
    revisar_hidraulica_derivada, revisar_convencion_bombeo, revisar_1sep2024)
]

fwrite(resumen, file.path(salida, "01_verificaciones.csv"))
fwrite(incidencias, file.path(salida, "02_horas_marcadas.csv"))
saveRDS(panel, file.path(salida, "panel_integro_con_marcadores.rds"))
saveRDS(panel_candidato, file.path(salida, "panel_candidato_2024_2025.rds"))

cat("\n=== REVISION 00b FINALIZADA ===\n")
print(resumen)
cat("\nPanel candidato:", nrow(panel_candidato), "horas\n")
cat("No se han imputado valores ni realizado correcciones contables.\n")
cat("La reconstruccion hidraulica y la convencion del bombeo\n")
cat("deben verificarse antes de definir el panel estadistico definitivo.\n")
