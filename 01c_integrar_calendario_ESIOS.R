# ==============================================================================
# PROYECTO ESIOS | FASE 2, PASO 1c
# Integracion del calendario peninsular 2024-2025 con el panel de modelado
# ------------------------------------------------------------------------------
# Requiere: data.table
# Entrada:  resultados_01a/01_panel_modelado_largo.rds
#           calendario_ESIOS.zip (en la raiz del proyecto), O BIEN
#           resultados_00c/calendario_diario_2024_2025.csv
# Salidas:  resultados_01c/ (panel RDS/CSV, calendario, controles, bitacora)
# NO reajusta modelos, NO imputa series, NO verifica documentalmente los festivos.
# Los festivos dudosos y los pesos poblacionales redondeados permanecen provisionales.
# ==============================================================================

if (!requireNamespace("data.table", quietly = TRUE)) {
  stop("Falta data.table. Instale con install.packages('data.table')")
}
suppressPackageStartupMessages(library(data.table))

DIR_ENTRADA <- "resultados_01a"
DIR_SALIDA  <- "resultados_01c"
RDS_PANEL   <- file.path(DIR_ENTRADA, "01_panel_modelado_largo.rds")
RDS_CFG     <- file.path(DIR_ENTRADA, "01_configuracion_congelada.rds")
ZIP_CAL     <- "calendario_ESIOS.zip"

dir.create(DIR_SALIDA, showWarnings = FALSE, recursive = TRUE)
if (!file.exists(RDS_PANEL)) stop("No se encuentra: ", RDS_PANEL)
if (!file.exists(RDS_CFG)) stop("No se encuentra: ", RDS_CFG)

# 1. Localizar la fuente; si se proporciona ZIP, extraer una copia para trazabilidad.
if (file.exists(ZIP_CAL)) {
  ruta_extraccion <- file.path(DIR_SALIDA, "fuente_calendario")
  dir.create(ruta_extraccion, showWarnings = FALSE, recursive = TRUE)
  utils::unzip(ZIP_CAL, exdir = ruta_extraccion)
}

candidatos_cal <- c(
  file.path(DIR_SALIDA, "fuente_calendario", "calendario_ESIOS",
            "resultados_00c", "calendario_diario_2024_2025.csv"),
  "resultados_00c/calendario_diario_2024_2025.csv",
  "calendario_ESIOS/resultados_00c/calendario_diario_2024_2025.csv",
  "datos_originales/calendario_diario_2024_2025.csv"
)
candidatos_fest <- c(
  file.path(DIR_SALIDA, "fuente_calendario", "calendario_ESIOS",
            "datos_originales", "festivos_ccaa_peninsulares_2024_2025.csv"),
  "datos_originales/festivos_ccaa_peninsulares_2024_2025.csv",
  "calendario_ESIOS/datos_originales/festivos_ccaa_peninsulares_2024_2025.csv"
)
existentes <- candidatos_cal[file.exists(candidatos_cal)]
if (length(existentes) == 0L) {
  stop("No encuentro calendario_diario_2024_2025.csv. ",
       "Copie calendario_ESIOS.zip a la raiz del proyecto o extraiga resultados_00c/.")
}
archivo_cal <- existentes[1L]
existentes_fest <- candidatos_fest[file.exists(candidatos_fest)]
archivo_fest <- if (length(existentes_fest)) existentes_fest[1L] else NA_character_

# 2. Verificar la fuente sin redefinir sus festivos, puentes ni ponderaciones.
cal <- fread(archivo_cal, encoding = "UTF-8", na.strings = c("NA", "NaN"))
requeridas_cal <- c(
  "fecha", "anio", "dia_semana", "dow", "tipo_dia",
  "n_ccaa_festivo", "frac_poblacion_festivo", "ccaa_festivo",
  "n_ccaa_puente", "frac_poblacion_puente", "ccaa_puente",
  "festivo_comun_peninsular", "festivo_autonomico_parcial",
  "periodo_navidad", "cambio_hora"
)
faltantes_cal <- setdiff(requeridas_cal, names(cal))
if (length(faltantes_cal)) {
  stop("Faltan columnas del calendario: ", paste(faltantes_cal, collapse = ", "))
}
setnames(cal, "fecha", "fecha_local_modelo")
cal[, fecha_local_modelo := as.Date(fecha_local_modelo)]
cal[, `:=`(
  festivo_comun_peninsular = as.logical(festivo_comun_peninsular),
  festivo_autonomico_parcial = as.logical(festivo_autonomico_parcial),
  periodo_navidad = as.logical(periodo_navidad),
  cambio_hora = as.logical(cambio_hora),
  frac_poblacion_festivo = as.numeric(frac_poblacion_festivo),
  frac_poblacion_puente = as.numeric(frac_poblacion_puente)
)]

fechas_esperadas <- seq(as.Date("2024-01-01"), as.Date("2025-12-31"), by = "day")
if (nrow(cal) != 731L || anyNA(cal$fecha_local_modelo) ||
    anyDuplicated(cal$fecha_local_modelo) ||
    !setequal(cal$fecha_local_modelo, fechas_esperadas)) {
  stop("Calendario: se esperan 731 fechas distintas desde 2024-01-01 hasta 2025-12-31")
}
if (anyNA(cal$frac_poblacion_festivo) || anyNA(cal$frac_poblacion_puente) ||
    any(cal$frac_poblacion_festivo < 0 | cal$frac_poblacion_festivo > 1) ||
    any(cal$frac_poblacion_puente < 0 | cal$frac_poblacion_puente > 1) ||
    anyNA(cal$tipo_dia) || anyNA(cal$periodo_navidad) || anyNA(cal$cambio_hora)) {
  stop("Calendario: existen fracciones fuera de [0,1] o campos esenciales vacios")
}
if (!all(cal$tipo_dia %in% c("laborable", "sabado", "domingo_o_festivo", "puente"))) {
  stop("Calendario: categorias de tipo_dia no previstas")
}
if (sum(cal$cambio_hora) != 4L) stop("Calendario: se esperaban cuatro cambios de hora")

# Alias para compatibilidad con 01a/01b.
# ADVERTENCIA: 'festivo_nacional' significa 'comun en las 15 CCAA peninsulares',
# no una clasificacion juridica independiente de fiesta nacional.
cal[, festivo_nacional := as.integer(festivo_comun_peninsular)]
cal[, fraccion_poblacion_festivo := frac_poblacion_festivo]
# ADVERTENCIA: el nombre heredado 'puente_confirmado' NO significa validacion
# documental. Equivale al puente operacional de la regla, con umbral 50 %.
cal[, puente_confirmado := as.integer(frac_poblacion_puente >= 0.5)]
cal[, puente_operativo := as.integer(frac_poblacion_puente >= 0.5)]
cal[, pesos_poblacion_aproximados := TRUE]
cal[, regla_puente_provisional := TRUE]
cal[, fuente_calendario := "00c_calendario_ESIOS.R / calendario_ESIOS.zip"]

# 3. Registrar los casos pendientes expresamente reconocidos por el insumo,
# pero NO excluirlos ni corregirlos en esta etapa.
pend <- data.table(
  fecha_local_modelo = as.Date(character()),
  ccaa_codigo = character(), festividad = character(), nota = character()
)
if (!is.na(archivo_fest)) {
  fest <- fread(archivo_fest, encoding = "UTF-8", na.strings = c("NA", "NaN"))
  columnas_fest <- c("fecha", "ccaa_codigo", "festividad",
                     "contraste_resumen_boe", "nota")
  if (all(columnas_fest %in% names(fest))) {
    pend <- fest[!is.na(contraste_resumen_boe) &
                   tolower(trimws(contraste_resumen_boe)) == "pendiente",
                 .(fecha_local_modelo = as.Date(fecha),
                   ccaa_codigo, festividad, nota)]
  }
}
cal[, festivo_fuente_pendiente := fecha_local_modelo %in% pend$fecha_local_modelo]
# Algunas reglas de puente dependen del festivo del dia anterior o siguiente.
# Por ello se identifican los dias contiguos que tambien pueden verse afectados.
cal[, puente_potencialmente_afectado :=
      n_ccaa_puente > 0 &
      ((fecha_local_modelo - 1L) %in% pend$fecha_local_modelo |
       (fecha_local_modelo + 1L) %in% pend$fecha_local_modelo)]

# 4. Leer el panel original; conservar los valores, las fechas UTC y las marcas.
p <- as.data.table(readRDS(RDS_PANEL))
cfg <- readRDS(RDS_CFG)
requeridas_panel <- c("variable", "t_utc", "fecha_local_modelo", "periodo",
                      "observado", "navidad", "cambio_horario", "dow_local",
                      "dentro_2024_2025_local")
faltantes_panel <- setdiff(requeridas_panel, names(p))
if (length(faltantes_panel)) {
  stop("Faltan columnas del panel 01a: ", paste(faltantes_panel, collapse = ", "))
}
if (!inherits(p$t_utc, "POSIXct")) stop("El identificador t_utc debe ser POSIXct")
if (!inherits(p$fecha_local_modelo, "Date")) {
  stop("fecha_local_modelo debe estar almacenada como Date")
}
if (anyDuplicated(p[, .(variable, t_utc)])) {
  stop("Hay duplicaciones de clave variable + t_utc en el panel")
}
N_ANTES <- nrow(p)
if (N_ANTES != 70176L) warning("Numero de filas distinto de 70.176: ", N_ANTES)

# Los campos del calendario previo estaban sin completar; se reemplazan
# solo esos tres indicadores, SIN tocar observaciones ni otras marcas.
alias_previos <- intersect(c("festivo_nacional", "fraccion_poblacion_festivo",
                            "puente_confirmado"), names(p))
if (length(alias_previos)) p[, (alias_previos) := NULL]

p <- merge(p, cal, by = "fecha_local_modelo", all.x = TRUE, sort = FALSE)
setorder(p, variable, t_utc)
if (nrow(p) != N_ANTES || anyDuplicated(p[, .(variable, t_utc)])) {
  stop("La integracion produjo perdida o duplicacion de observaciones")
}

# 5. Comprobaciones deterministas: los controles preexistentes no deben cambiar.
p[, calendario_cubierto := !is.na(tipo_dia)]
dentro <- p$dentro_2024_2025_local %in% TRUE
sin_cal_dentro <- sum(dentro & !p$calendario_cubierto)
fuera <- sum(!dentro & !p$calendario_cubierto)
dif_navidad <- p[calendario_cubierto == TRUE,
                 sum(navidad != periodo_navidad, na.rm = TRUE)]
dif_dst <- p[calendario_cubierto == TRUE,
             sum(cambio_horario != cambio_hora, na.rm = TRUE)]
dif_dow <- p[calendario_cubierto == TRUE,
             sum(dow_local != dow, na.rm = TRUE)]
if (sin_cal_dentro > 0L || dif_navidad > 0L || dif_dst > 0L || dif_dow > 0L) {
  stop("Inconsistencia de integracion. Sin calendario: ", sin_cal_dentro,
       "; Navidad: ", dif_navidad, "; horario: ", dif_dst,
       "; dia_semana: ", dif_dow)
}

control <- data.table(
  comprobacion = c("dias_en_calendario", "fechas_repetidas_calendario",
                   "registros_panel_antes", "registros_panel_despues",
                   "registros_fuera_de_2024_2025_local_sin_calendario",
                   "registros_dentro_de_2024_2025_local_sin_calendario",
                   "discrepancias_navidad", "discrepancias_cambio_horario",
                   "discrepancias_dia_semana", "dias_festivo_con_pendiente",
                   "dias_de_cambio_de_hora", "pesos_poblacion_aproximados"),
  valor = as.character(c(nrow(cal), anyDuplicated(cal$fecha_local_modelo),
                         N_ANTES, nrow(p), fuera, sin_cal_dentro,
                         dif_navidad, dif_dst, dif_dow,
                         uniqueN(pend$fecha_local_modelo),
                         sum(cal$cambio_hora), TRUE))
)

resumen_panel <- p[, .(
  registros = .N,
  sin_calendario = sum(!calendario_cubierto),
  horas_festivo_comun = sum(festivo_nacional == 1L, na.rm = TRUE),
  horas_festivo_parcial = sum(festivo_autonomico_parcial == TRUE, na.rm = TRUE),
  horas_puente_operativo = sum(puente_operativo == 1L, na.rm = TRUE),
  horas_navidad = sum(periodo_navidad == TRUE, na.rm = TRUE),
  horas_cambio_horario = sum(cambio_hora == TRUE, na.rm = TRUE),
  horas_festivo_provisional = sum(festivo_fuente_pendiente == TRUE, na.rm = TRUE)
), by = .(variable, periodo)]
setorder(resumen_panel, variable, periodo)

# 6. Salidas: objetos R con clases intactas y archivos de revision.
fwrite(cal, file.path(DIR_SALIDA, "01_calendario_diario_integrado.csv"), bom = TRUE)
saveRDS(p, file.path(DIR_SALIDA, "01_panel_modelado_calendario.rds"))
fwrite(p, file.path(DIR_SALIDA, "01_panel_modelado_calendario.csv"),
       bom = TRUE, dateTimeAs = "ISO")
fwrite(control, file.path(DIR_SALIDA, "01_controles_integracion.csv"), bom = TRUE)
fwrite(resumen_panel, file.path(DIR_SALIDA, "01_resumen_por_variable_y_periodo.csv"), bom = TRUE)
fwrite(pend, file.path(DIR_SALIDA, "01_festivos_pendientes_verificacion.csv"), bom = TRUE)
fwrite(cal[cambio_hora == TRUE | festivo_fuente_pendiente == TRUE |
            puente_potencialmente_afectado == TRUE,
           .(fecha_local_modelo, tipo_dia, cambio_hora,
             festivo_fuente_pendiente, puente_potencialmente_afectado)],
       file.path(DIR_SALIDA, "01_dias_especiales_revision.csv"), bom = TRUE)

cfg_cal <- list(configuracion_original = cfg,
                insumo_calendario = archivo_cal,
                estado = "provisional, sin validacion documental adicional",
                ponderacion_poblacion = "redondeada, entregada por el usuario",
                puente_confirmado = "alias heredado: regla de puente >= 50 % de poblacion",
                panel_recomendado = file.path(DIR_SALIDA,
                                                "01_panel_modelado_calendario.rds"))
saveRDS(cfg_cal, file.path(DIR_SALIDA, "01_configuracion_integracion.rds"))
writeLines(capture.output(sessionInfo()),
           file.path(DIR_SALIDA, "01_sesion_R.txt"))
writeLines(c(
  "Fase 2 - paso 1c: calendario integrado (uso provisional)",
  paste("Fuente:", archivo_cal),
  paste("Panel de entrada:", RDS_PANEL),
  paste("Registros preservados:", nrow(p)),
  paste("Dias del calendario:", nrow(cal)),
  "Se mantiene UTC como clave y Europe/Madrid como fecha de enlace.",
  "La fecha local 2026-01-01 (ultimo instante UTC) queda sin calendario: fuera del alcance.",
  "Festivos: 15 CCAA peninsulares; poblaciones aproximadas.",
  "Puentes: heuristica de dias contiguos no laborables, umbral operativo 0.5.",
  "Tres festivos source pendientes no se corrigen ni excluyen.",
  "Usar resultados_01c/01_panel_modelado_calendario.rds para M1 y GAM.",
  "No volver a usar el panel 01a sin calendario para el modelado posterior."
), file.path(DIR_SALIDA, "LEEME_integracion.txt"))

cat("\n=== CALENDARIO ESIOS INTEGRADO CORRECTAMENTE ===\n")
print(control)
cat("Panel para M1/GAM: ",
    file.path(DIR_SALIDA, "01_panel_modelado_calendario.rds"), "\n", sep = "")
cat("Verificaciones pendientes: ", nrow(pend),
    " registros de festivos (sin excluir).\n", sep = "")
