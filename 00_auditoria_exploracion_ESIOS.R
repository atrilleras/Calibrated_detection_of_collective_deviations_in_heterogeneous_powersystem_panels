# ============================================================
# PROYECTO: ANOMALÍAS COLECTIVAS - SISTEMA ELÉCTRICO ESPAÑOL
# ETAPA 00: auditoría, integración y exploración inicial
# Actualización: 2026-11-11 (catálogo completo de 19 eventos)
# Autoría: protocolo reproducible para el estudio ESIOS
# ============================================================
# INSTRUCCIONES:
# 1) Crear un proyecto de RStudio y colocar los cuatro ZIP en
#    "datos_originales/" (o directamente en la raíz).
# 2) Guardar catalogo_eventos_2024_2025_completo.csv en
#    datos_originales/ (o en la raíz). También se aceptan otros
#    nombres de catálogo completo detallados en la sección 5.
#    El catálogo completo externo tiene prioridad sobre el ZIP antiguo.
#    El catálogo de 19 eventos es información de contexto/validación,
#    NO una lista de 19 incidentes eléctricos confirmados.
# 3) Ejecutar source("00_auditoria_exploracion_ESIOS.R").
# 4) Consultar "resultados_00/" y "figuras_00/".
# No modifica datos de origen. No imputa ni estima anomalías.

options(stringsAsFactors = FALSE)
set.seed(20261107)

paquetes <- c("data.table", "ggplot2")
no_instalados <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(no_instalados)) {
  stop("Instale primero estos paquetes: install.packages(c(",
       paste(sprintf("'%s'", no_instalados), collapse = ", "), "))")
}
suppressPackageStartupMessages(library(data.table))
suppressPackageStartupMessages(library(ggplot2))

DIR_OUT <- "resultados_00"
DIR_FIG <- "figuras_00"
DIR_TMP <- "datos_extraidos_00"
for (d in c(DIR_OUT, DIR_FIG, DIR_TMP)) dir.create(d, showWarnings = FALSE)

buscar_entrada <- function(nombre) {
  for (ruta in c(file.path("datos_originales", nombre), nombre)) {
    if (file.exists(ruta)) return(ruta)
  }
  stop("No se encuentra el archivo: ", nombre,
       ". Colóquelo en la carpeta datos_originales/ o en el directorio de trabajo.")
}

leer_desde_zip <- function(nombre_zip, nombre_csv) {
  zip_path <- buscar_entrada(nombre_zip)
  dest <- file.path(DIR_TMP, sub("\\.zip$", "", basename(zip_path), ignore.case = TRUE))
  dir.create(dest, showWarnings = FALSE, recursive = TRUE)
  ruta <- file.path(dest, nombre_csv)
  if (!file.exists(ruta)) {
    unzip(zip_path, files = nombre_csv, exdir = dest, overwrite = TRUE)
  }
  if (!file.exists(ruta)) stop("No se encontró ", nombre_csv, " dentro de ", nombre_zip)
  fread(ruta, encoding = "UTF-8", na.strings = c("", "NA", "NaN", "null"), showProgress = FALSE)
}

# Formato de los CSV proporcionados: YYYY-mm-dd HH:MM:SS+00:00
# Conservar UTC evita la ambigüedad de las horas repetidas por DST.
parsear_utc <- function(x) {
  if (inherits(x, "POSIXt")) return(as.POSIXct(x, tz = "UTC"))
  x <- as.character(x)
  x <- sub("(\\+00:00|Z)$", "", x)
  as.POSIXct(x, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
}

verificar_clave <- function(dt, etiqueta) {
  if (anyNA(dt$fecha_utc)) stop("Fechas no interpretables en: ", etiqueta)
  if (anyDuplicated(dt$fecha_utc)) stop("Fechas UTC duplicadas en: ", etiqueta)
  message(etiqueta, ": ", format(nrow(dt), big.mark = "."), " instantes únicos")
}

# ------------------------------------------------------------
# 1. INGESTA DE SERIES HORARIAS Y TRAZABILIDAD
# ------------------------------------------------------------
gen <- leer_desde_zip(
  "ESIOS_generacion_2024_2025_ENTREGA.zip",
  "ESIOS_generacion_peninsular_2024_2025_COMPLETA.csv"
)
bom <- leer_desde_zip(
  "ESIOS_bombeo_2024_2025_FINAL.zip",
  "ESIOS_bombeo_2024_2025_COMPLETA.csv"
)
tr_gen <- leer_desde_zip(
  "ESIOS_generacion_2024_2025_ENTREGA.zip",
  "ESIOS_trazabilidad_2024_2025.csv"
)
tr_bom <- leer_desde_zip(
  "ESIOS_bombeo_2024_2025_FINAL.zip",
  "ESIOS_bombeo_trazabilidad.csv"
)

for (nombre in c("gen", "bom", "tr_gen", "tr_bom")) {
  dt <- get(nombre)
  dt[, fecha_utc := parsear_utc(fecha_utc)]
  setorderv(dt, "fecha_utc")
  verificar_clave(dt, nombre)
  assign(nombre, dt)
}

# Variables de generación/bombeo originales conservan sus signos.
vars_tr_gen <- setdiff(names(tr_gen), "fecha_utc")
vars_tr_bom <- setdiff(names(tr_bom), "fecha_utc")
setnames(tr_gen, vars_tr_gen, paste0("traza_", vars_tr_gen))
setnames(tr_bom, vars_tr_bom, paste0("traza_", vars_tr_bom))

# ------------------------------------------------------------
# 2. DEMANDA A 5 MINUTOS: AGREGACIÓN A LA HORA UTC
# ------------------------------------------------------------
original <- leer_desde_zip(
  "ESIOS_2024_2025.zip", "panel_ancho_2024_2025.csv"
)
stopifnot(all(c("datetime_utc", "demanda_real_geo_8741") %in% names(original)))
original[, fecha_utc := parsear_utc(datetime_utc)]
if (anyNA(original$fecha_utc)) stop("Fechas inválidas en demanda de cinco minutos")
if (anyDuplicated(original$fecha_utc)) stop("Instantes repetidos en demanda de cinco minutos")
original[, hora_utc := as.POSIXct(
  floor(as.numeric(fecha_utc) / 3600) * 3600,
  origin = "1970-01-01", tz = "UTC"
)]

demanda <- original[, .(
  demanda_real = if (all(is.na(demanda_real_geo_8741))) NA_real_
                 else mean(demanda_real_geo_8741, na.rm = TRUE),
  n_puntos_5min = .N,
  n_validos_5min = sum(!is.na(demanda_real_geo_8741)),
  n_ceros_5min = sum(demanda_real_geo_8741 == 0, na.rm = TRUE)
), by = .(fecha_utc = hora_utc)]
setorder(demanda, fecha_utc)
verificar_clave(demanda, "demanda_horaria")

# ------------------------------------------------------------
# 3. PANEL HORARIO MAESTRO (UNIÓN POR UTC)
# ------------------------------------------------------------
instantes <- data.table(
  fecha_utc = seq(
    as.POSIXct("2024-01-01 00:00:00", tz = "UTC"),
    as.POSIXct("2025-12-31 23:00:00", tz = "UTC"),
    by = "hour"
  )
)
panel <- merge(instantes, gen, by = "fecha_utc", all.x = TRUE)
panel <- merge(panel, bom, by = "fecha_utc", all.x = TRUE)
panel <- merge(panel, demanda, by = "fecha_utc", all.x = TRUE)
panel <- merge(panel, tr_gen, by = "fecha_utc", all.x = TRUE)
panel <- merge(panel, tr_bom, by = "fecha_utc", all.x = TRUE)
setorder(panel, fecha_utc)
stopifnot(nrow(panel) == 17544L, !anyDuplicated(panel$fecha_utc))

# Las series horarias empiezan en 2024-01-01 UTC; la demanda
# a 5 min original se delimitó por fechas LOCALES. Por tanto
# podrían existir horas fuera del intervalo UTC y faltantes al final.
fuera_de_ventana <- demanda[!fecha_utc %in% instantes$fecha_utc]
missing_demanda <- instantes[!demanda, on = "fecha_utc"]
fwrite(fuera_de_ventana, file.path(DIR_OUT, "demanda_horas_fuera_ventana_utc.csv"))
fwrite(missing_demanda, file.path(DIR_OUT, "demanda_horas_sin_datos_utc.csv"))

# Calendario local: la UTC es clave; la hora local es una covariable.
panel[, fecha_local := as.Date(format(fecha_utc, "%Y-%m-%d", tz = "Europe/Madrid"))]
panel[, hora_local := as.integer(format(fecha_utc, "%H", tz = "Europe/Madrid"))]
panel[, dia_semana := as.integer(format(fecha_utc, "%u", tz = "Europe/Madrid"))] # 1=Lunes
panel[, fin_de_semana := dia_semana %in% c(6L, 7L)]
panel[, mes_local := as.integer(format(fecha_utc, "%m", tz = "Europe/Madrid"))]
panel[, anio_local := as.integer(format(fecha_utc, "%Y", tz = "Europe/Madrid"))]

# ------------------------------------------------------------
# 4. VARIABLES DERIVADAS: SOLO EXPLORATORIAS
# ------------------------------------------------------------
# Comprobar signos y definiciones oficiales ANTES de usar estas
# identidades en el modelo final. En los archivos entregados,
# el CONSUMO de bombeo aparece mayoritariamente negativo.
panel[, demanda_residual_candidata := demanda_real - eolica - solar_fotovoltaica]
panel[, hidraulica_bruta_candidata := hidraulica - consumo_bombeo]
panel[, hidraulica_convencional_candidata :=
        hidraulica - consumo_bombeo - turbinacion_bombeo]

panel[, revisar_demanda_5min := is.na(n_puntos_5min) | n_puntos_5min != 12L |
                                  is.na(n_validos_5min) | n_validos_5min != 12L]
columnas_traza <- grep("^traza_", names(panel), value = TRUE)
panel[, hay_dato_no_original := apply(.SD, 1, function(z)
  any(is.na(z) | z != "observado")), .SDcols = columnas_traza]
panel[, revisar_fecha_1sep2024 := fecha_local == as.Date("2024-09-01")]

# ------------------------------------------------------------
# 5. CATÁLOGO DE EVENTOS (DINÁMICO, SIN FIJAR NÚMERO)
# ------------------------------------------------------------
# Preferencia: catálogo completo externo en CSV.
# En su ausencia se utiliza el CSV incluido en el ZIP.
# Catálogos externos prioritarios. Acepta también el nombre de
# archivo adjuntado en la conversación, incluyendo el sufijo (1).
nombres_catalogo <- c(
  "catalogo_eventos_2024_2025_completo.csv",
  "catalogo_eventos_2024_2025_completo(1).csv",
  "catalogo_eventos_completo.csv"
)
rutas_catalogo <- c(
  file.path("datos_originales", nombres_catalogo),
  nombres_catalogo
)
existentes <- rutas_catalogo[file.exists(rutas_catalogo)]
archivo_externo <- if (length(existentes)) existentes[1L] else NA_character_
archivo_zip_completo <- file.path("datos_originales", "CATALOGO_EVENTOS_COMPLETO.zip")
if (!file.exists(archivo_zip_completo)) archivo_zip_completo <- "CATALOGO_EVENTOS_COMPLETO.zip"
if (!is.na(archivo_externo)) {
  eventos <- fread(archivo_externo, encoding = "UTF-8")
  origen_catalogo <- archivo_externo
} else if (file.exists(archivo_zip_completo)) {
  entradas <- unzip(archivo_zip_completo, list = TRUE)$Name
  candidatos <- grep("catalogo.*\\.csv$", entradas, ignore.case = TRUE, value = TRUE)
  if (length(candidatos) != 1L) {
    stop("El ZIP completo debe contener exactamente un catálogo CSV; candidatos: ",
         paste(candidatos, collapse = ", "))
  }
  dest_catalogo <- file.path(DIR_TMP, "catalogo_completo")
  dir.create(dest_catalogo, showWarnings = FALSE, recursive = TRUE)
  unzip(archivo_zip_completo, files = candidatos, exdir = dest_catalogo, overwrite = TRUE)
  eventos <- fread(file.path(dest_catalogo, candidatos), encoding = "UTF-8")
  origen_catalogo <- archivo_zip_completo
} else {
  eventos <- leer_desde_zip(
    "CATALOGO_EVENTOS_2024_2025.zip",
    "catalogo_eventos_documentados_2024_2025.csv"
  )
  origen_catalogo <- "CATALOGO_EVENTOS_2024_2025.zip"
}
req_eventos <- c("evento_id", "nombre_evento", "tipo_evento", "inicio_local", "fin_local")
if (!all(req_eventos %in% names(eventos))) {
  stop("El catálogo necesita columnas: ", paste(req_eventos, collapse = ", "))
}
if (anyDuplicated(eventos$evento_id)) stop("Hay IDs de evento duplicados")
eventos[, inicio_dia := as.Date(inicio_local)]
eventos[, fin_dia := as.Date(fin_local)]
if (any(is.na(eventos$inicio_dia) | is.na(eventos$fin_dia))) {
  stop("Existen fechas inválidas en el catálogo de eventos")
}
if (any(eventos$fin_dia < eventos$inicio_dia)) stop("Eventos con fin anterior a inicio")

# ------------------------------------------------------------
# 5A. AUDITORÍA DEL CATÁLOGO DOCUMENTAL (sin inferencia eléctrica)
# ------------------------------------------------------------
campos_contexto <- c("evidencia_electrica", "uso_validacion",
                    "estado_revision", "resolucion_documental",
                    "inicio_utc_confirmado")
for (campo in campos_contexto) {
  if (!campo %in% names(eventos)) eventos[, (campo) := NA_character_]
}

# La columna inicio_utc_confirmado se conserva como metadato:
# el inicio/final de los eventos meteorológicos sigue a resolución diaria.
resumen_catalogo <- eventos[, .(
  numero_eventos = .N,
  con_inicio_utc = sum(!is.na(inicio_utc_confirmado) &
                         trimws(as.character(inicio_utc_confirmado)) != "")
), by = .(tipo_evento, evidencia_electrica, uso_validacion, estado_revision)]
fwrite(resumen_catalogo,
       file.path(DIR_OUT, "04_resumen_catalogo_eventos.csv"))

# Revisar superposiciones sin tratarlas como duplicados:
# un día puede pertenecer a más de un evento meteorológico.
# Esta tabla se genera después de crear dias_eventos.

# Los eventos con fecha solamente tienen resolución DIARIA.
# No se debe declarar automáticamente que un día documentado
# corresponde a 24 horas de anomalía eléctrica confirmada.
dias_eventos <- eventos[, .(fecha_local = seq(inicio_dia, fin_dia, by = "day")),
                        by = .(evento_id, nombre_evento, tipo_evento)]
solapamientos <- dias_eventos[, .(
  n_eventos = uniqueN(evento_id),
  ids_eventos = paste(sort(unique(evento_id)), collapse = "|")
), by = fecha_local][n_eventos > 1L]
fwrite(solapamientos,
       file.path(DIR_OUT, "05_fechas_eventos_superpuestos.csv"))

contexto_diario <- dias_eventos[, .(
  n_eventos = uniqueN(evento_id),
  ids_eventos = paste(sort(unique(evento_id)), collapse = "|"),
  tipos_eventos = paste(sort(unique(tipo_evento)), collapse = "|")
), by = fecha_local]
panel <- merge(panel, contexto_diario, by = "fecha_local", all.x = TRUE, sort = FALSE)
setorder(panel, fecha_utc)
panel[is.na(n_eventos), n_eventos := 0L]
panel[is.na(ids_eventos), ids_eventos := ""]
panel[is.na(tipos_eventos), tipos_eventos := ""]

fwrite(eventos, file.path(DIR_OUT, "catalogo_eventos_utilizado.csv"))
fwrite(contexto_diario, file.path(DIR_OUT, "contexto_diario_reconstruido.csv"))

# ------------------------------------------------------------
# 6. INFORME DE COBERTURA Y CALIDAD
# ------------------------------------------------------------
variables_base <- c(
  "demanda_real", "eolica", "solar_fotovoltaica", "hidraulica",
  "nuclear", "ciclo_combinado", "consumo_bombeo", "turbinacion_bombeo"
)
resumen <- rbindlist(lapply(variables_base, function(v) {
  x <- panel[[v]]
  data.table(
    variable = v,
    n_horas = length(x),
    n_faltantes = sum(is.na(x)),
    pct_faltantes = round(100 * mean(is.na(x)), 3),
    n_ceros = sum(x == 0, na.rm = TRUE),
    n_negativos = sum(x < 0, na.rm = TRUE),
    minimo = if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE),
    mediana = if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE),
    media = if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE),
    maximo = if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
  )
}))
fwrite(resumen, file.path(DIR_OUT, "01_resumen_calidad_variables.csv"))

traza_resumen <- rbindlist(lapply(columnas_traza, function(v) {
  x <- panel[[v]]
  tab <- as.data.table(table(estado = ifelse(is.na(x), "faltante", x)))
  tab[, variable := sub("^traza_", "", v)]
  setcolorder(tab, c("variable", "estado", "N"))
  tab
}))
fwrite(traza_resumen, file.path(DIR_OUT, "02_resumen_trazabilidad.csv"))

alertas <- data.table(
  indicador = c(
    "Horas UTC esperadas", "Horas totales del panel",
    "Horas de demanda sin datos dentro de 2024-2025 UTC",
    "Horas de demanda fuera de 2024-2025 UTC",
    "Horas de demanda con menos de 12 muestras válidas",
    "Horas con al menos una serie generada o interpolada",
    "Conteo de eventos del catálogo que se utilizó",
    "Candidatos hidráulica convencional negativos"
  ),
  valor = as.character(c(
    17544L, nrow(panel), nrow(missing_demanda), nrow(fuera_de_ventana),
    sum(panel$revisar_demanda_5min), sum(panel$hay_dato_no_original),
    nrow(eventos),
    sum(panel$hidraulica_convencional_candidata < 0, na.rm = TRUE)
  ))
)
fwrite(alertas, file.path(DIR_OUT, "03_alertas_auditoria.csv"))

# Guardar base procesada y trazabilidad (todavía NO es el panel de modelado final).
saveRDS(panel, file.path(DIR_OUT, "panel_integrado_exploratorio.rds"), compress = "xz")
fwrite(panel, file.path(DIR_OUT, "panel_integrado_exploratorio.csv"), na = "NA")

# ------------------------------------------------------------
# 7. PRIMERAS FIGURAS DESCRIPTIVAS
# ------------------------------------------------------------
largo <- melt(panel,
  id.vars = c("fecha_utc", "fecha_local", "hora_local", "dia_semana", "n_eventos"),
  measure.vars = variables_base,
  variable.name = "serie", value.name = "valor", variable.factor = FALSE
)

# Series completas: medias diarias (descriptivas, no inferencia causal).
diario <- largo[, .(media_diaria = if (all(is.na(valor))) NA_real_
                       else mean(valor, na.rm = TRUE)),
                 by = .(fecha_local, serie)]
p1 <- ggplot(diario, aes(fecha_local, media_diaria)) +
  geom_line(linewidth = 0.24, na.rm = TRUE) +
  geom_vline(xintercept = as.Date("2025-04-28"), color = "firebrick", linewidth = 0.55) +
  facet_wrap(~serie, scales = "free_y", ncol = 2) +
  labs(title = "Evolución diaria de las variables: 2024–2025",
       subtitle = "Línea: 28 de abril de 2025; cifras según archivos entregados",
       x = "Fecha local", y = "Media de observaciones horarias") +
  theme_minimal(base_size = 10)
ggsave(file.path(DIR_FIG, "01_series_diarias.png"), p1,
       width = 11, height = 10, dpi = 170)

# Perfil de hora local en 2024, SOLO descriptivo, sin calibración.
perfil <- largo[fecha_local >= as.Date("2024-01-01") &
                 fecha_local <= as.Date("2024-12-31"),
               .(mediana = median(valor, na.rm = TRUE)),
               by = .(hora_local, serie)]
p2 <- ggplot(perfil, aes(hora_local, mediana)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~serie, scales = "free_y", ncol = 2) +
  scale_x_continuous(breaks = seq(0, 23, by = 3)) +
  labs(title = "Perfil horario mediano de 2024",
       x = "Hora local en España", y = "Mediana de la serie") +
  theme_minimal(base_size = 10)
ggsave(file.path(DIR_FIG, "02_perfil_horario_2024.png"), p2,
       width = 11, height = 10, dpi = 170)

# Vista del apagón con horas UTC; la línea roja indica las 12:33 locales
# del 28/04/2025 = 10:33 UTC. Gráfico descriptivo, no detección.
inicio_zoom <- as.POSIXct("2025-04-27 00:00:00", tz = "UTC")
fin_zoom <- as.POSIXct("2025-05-02 23:00:00", tz = "UTC")
zoom <- largo[fecha_utc >= inicio_zoom & fecha_utc <= fin_zoom]
p3 <- ggplot(zoom, aes(fecha_utc, valor)) +
  geom_line(linewidth = 0.43, na.rm = TRUE) +
  geom_vline(xintercept = as.POSIXct("2025-04-28 10:33:00", tz = "UTC"),
             color = "firebrick", linewidth = 0.65) +
  facet_wrap(~serie, scales = "free_y", ncol = 2) +
  labs(title = "Ventana del apagón: 27 abril a 2 mayo de 2025",
       subtitle = "Línea roja: 28-abr-2025 12:33 hora española (10:33 UTC)",
       x = "Fecha y hora UTC", y = "Valor observado") +
  theme_minimal(base_size = 10)
ggsave(file.path(DIR_FIG, "03_ventana_apagon.png"), p3,
       width = 11, height = 10, dpi = 170)

# ------------------------------------------------------------
# 8. REPRODUCIBILIDAD Y RESUMEN EN CONSOLA
# ------------------------------------------------------------
writeLines(capture.output(sessionInfo()), file.path(DIR_OUT, "sesion_R.txt"))
writeLines(c(
  "ANÁLISIS INICIAL ESIOS 2024-2025",
  paste("Catálogo utilizado:", origen_catalogo),
  paste("Eventos leídos:", nrow(eventos)),
  paste("Eventos eléctricos confirmados:", sum(eventos$evidencia_electrica ==
                                                "confirmada", na.rm = TRUE)),
  "Los eventos meteorológicos son contexto, no incidentes eléctricos confirmados.",
  "Los intervalos documentados con fechas solamente tienen resolución diaria.",
  "Las variables derivadas hidráulicas son CANDIDATAS y necesitan verificación física.",
  "No se han ejecutado GAM, umbrales, bootstrap ni validación de anomalías.",
  "No se imputan observaciones faltantes.",
  "No se confunde el formato temporal UTC de las series con la fecha local del catálogo."
), file.path(DIR_OUT, "LEEME_resultados.txt"))

cat("\n=== AUDITORÍA TERMINADA ===\n")
cat("Panel:", nrow(panel), "horas y", length(variables_base), "variables observadas\n")
cat("Eventos documentados leídos:", nrow(eventos), "\n")
cat("Eventos eléctricos confirmados:",
    sum(eventos$evidencia_electrica == "confirmada", na.rm = TRUE), "\n")
cat("Fechas con eventos superpuestos:", nrow(solapamientos), "\n")
cat("Catálogo:", origen_catalogo, "\n")
cat("Horas con demanda ausente (UTC):", nrow(missing_demanda), "\n")
cat("Horas con datos no originales:", sum(panel$hay_dato_no_original), "\n")
cat("Resultados en:", DIR_OUT, "\n")
cat("Figuras en:", DIR_FIG, "\n")
cat("ATENCIÓN: revisar la unidad y la cobertura geográfica de demanda_real_geo_8741.\n")
