# ================================================================
# ESIOS | 05: VERIFICACIÓN DE LA SERIE HIDRÁULICA Y DEL BOMBEO
# Autor del protocolo: Alex Trilleras (con apoyo de Claude), 30-nov-2026
#
# Para qué: responder con evidencia documentada cinco preguntas antes de
# fijar las series del conteo colectivo K_t:
#   P1. ¿Qué representa la serie hidráulica descargada (convencional, total,
#       neta del ciclo de bombeo u otra magnitud)?
#   P2. ¿Excluye ya la turbinación de bombeo?
#   P3. ¿La turbinación incluye bombeo puro, mixto o ambos?
#   P4. ¿Qué convención de signos usa ESIOS y qué significan los negativos?
#   P5. ¿Las definiciones son homogéneas entre 2024 y 2025? (REE reclasificó
#       la turbinación de bombeo como "almacenamiento" el 27-ene-2025.)
#
# Cómo responde:
#   Paso 1. Descarga la ficha oficial (nombre y descripción) de los indicadores
#           ESIOS relacionados con hidráulica y bombeo         -> P1, P2, P3, P4
#   Paso 2. Descarga las series horarias de los indicadores configurados
#           y resume signos por año y mes                        -> P4
#   Paso 3. Descarga el balance mensual peninsular de REData (fuente oficial
#           independiente) con hidráulica, turbinación y consumo de bombeo
#   Paso 4. Compara la energía mensual de la serie hidráulica con varias
#           combinaciones del balance y elige la que encaja        -> P1, P2
#   Paso 5. Repite la comparación por año y busca un salto en 2025  -> P5
#   Paso 6. Escribe un informe y el borrador de consulta a REE      -> P3 y dudas
#
# Requisitos: clave personal de la API de ESIOS en la variable de entorno
#   ESIOS_TOKEN (p. ej., en ~/.Renviron:  ESIOS_TOKEN=tu_clave).
#   REData (apidatos.ree.es) no necesita clave.
# Todo lo descargado se guarda en 'cache_05/' (JSON sin modificar) para que
# la verificación sea reproducible sin volver a descargar.
# ================================================================

suppressPackageStartupMessages({
  library(httr2); library(jsonlite); library(data.table); library(ggplot2)
})
# Para qué: operador "si es NULL, usar alternativa" (base R lo trae desde 4.4).
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a

# ---------------------------------------------------------------
# 0. CONFIGURACIÓN (único bloque que se edita)
# ---------------------------------------------------------------
CFG05 <- list(
  salida = "resultados_05",
  cache  = "cache_05",
  inicio = as.Date("2024-01-01"),
  fin    = as.Date("2025-12-31"),
  zona_local = "Europe/Madrid",

  # Indicadores ESIOS a verificar. Para qué: son las series que usa el panel.
  # 'papel' indica cómo entra cada una en la comparación del paso 4:
  #   hidraulica | turbinacion | consumo_bombeo
  # Completa los ID peninsulares que usaste en 01_carga_datos.R. Si no los
  # recuerdas, ejecuta primero solo el paso 1: el catálogo 05_1 los lista.
  indicadores = data.table(
    id    = c(2042L),
    papel = c("hidraulica"),
    etiqueta = c("Hidraulica T.Real (2042)")
  ),
  # Ámbito geográfico. Para qué: comparar el mismo sistema en ambas fuentes.
  # - ESIOS: NULL = la geografía que traiga el indicador (el 2042 es nacional);
  #   8741 = Península, si el indicador la ofrece (ver 05_1_fichas...csv).
  # - REData: "peninsular" + 8741 para Península; NULL + NULL para nacional.
  geo_id_esios = NULL,
  redata_geo_limit = NULL,
  redata_geo_id    = NULL,

  # Patrón para buscar indicadores relacionados en el catálogo completo.
  patron_catalogo = "hidr|bombeo|turbin|almacen",

  # Tolerancia para declarar que una combinación "coincide" con REData:
  # mediana del error relativo mensual absoluto.
  tolerancia_coincidencia = 0.03,

  # Fecha del cambio de criterio de REE (nota de prensa 27-ene-2025).
  fecha_cambio_ree = as.Date("2025-01-27"),

  # TRUE = no descargar; usar solo lo guardado en cache_05/.
  solo_cache = FALSE
)

dir.create(CFG05$salida, showWarnings = FALSE, recursive = TRUE)
dir.create(CFG05$cache,  showWarnings = FALSE, recursive = TRUE)
LOG <- file.path(CFG05$salida, "05_log.txt")
log_msg <- function(...) {
  # Para qué: dejar rastro fechado de cada paso (evidencia del trabajo).
  m <- paste0(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " | ", paste0(...))
  cat(m, "\n"); cat(m, "\n", file = LOG, append = TRUE)
}
log_msg("Inicio de la verificación 05 (hidráulica y bombeo)")

# ---------------------------------------------------------------
# 1. FUNCIONES DE DESCARGA CON CACHÉ
# ---------------------------------------------------------------
# Para qué: cada respuesta se guarda tal cual en disco; si ya existe, se lee
# del disco. Así la evidencia queda congelada y la verificación es repetible.
obtener_json <- function(url, query = list(), archivo, cabeceras = list()) {
  ruta <- file.path(CFG05$cache, archivo)
  if (file.exists(ruta)) return(fromJSON(ruta, simplifyVector = FALSE))
  if (CFG05$solo_cache) stop("No está en caché y solo_cache = TRUE: ", archivo)
  req <- request(url) |> req_url_query(!!!query, .multi = "explode") |>
    req_headers(!!!cabeceras) |> req_retry(max_tries = 3) |>
    req_throttle(rate = 2)   # Para qué: no saturar la API (2 peticiones/s).
  txt <- resp_body_string(req_perform(req))
  writeLines(txt, ruta, useBytes = TRUE)
  fromJSON(txt, simplifyVector = FALSE)
}

cab_esios <- function() {
  # Para qué: cabeceras que exige la API de ESIOS (clave personal).
  tk <- Sys.getenv("ESIOS_TOKEN")
  if (!nzchar(tk) && !CFG05$solo_cache)
    stop("Define ESIOS_TOKEN (clave de la API de ESIOS) en ~/.Renviron")
  list(Accept = "application/json; application/vnd.esios-api-v1+json",
       `Content-Type` = "application/json", `x-api-key` = tk)
}

sin_html <- function(x) {
  # Para qué: las descripciones de ESIOS vienen en HTML; se dejan en texto plano.
  if (is.null(x)) return(NA_character_)
  x <- gsub("<[^>]+>", " ", x); x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  trimws(gsub("\\s+", " ", x))
}

# ---------------------------------------------------------------
# 2. PASO 1: FICHAS OFICIALES DE LOS INDICADORES (P1–P4)
# ---------------------------------------------------------------
# Para qué: la descripción oficial es la fuente primaria de qué mide cada serie.
log_msg("Paso 1: catálogo de indicadores ESIOS")
cat_json <- obtener_json("https://api.esios.ree.es/indicators",
                         list(locale = "es"), "esios_catalogo.json", cab_esios())
catalogo <- rbindlist(lapply(cat_json$indicators, function(i) data.table(
  id = as.integer(i$id), nombre = i$name %||% NA_character_,
  nombre_corto = i$short_name %||% NA_character_,
  descripcion = sin_html(i$description))), fill = TRUE)
relacionados <- catalogo[grepl(CFG05$patron_catalogo,
                               paste(nombre, nombre_corto, descripcion),
                               ignore.case = TRUE)][order(id)]
fwrite(relacionados, file.path(CFG05$salida, "05_1_catalogo_hidraulica_bombeo.csv"))
log_msg("  Indicadores relacionados encontrados: ", nrow(relacionados))

# Para qué: ficha completa (unidades, geografías, descripción) de cada ID usado.
fichas <- rbindlist(lapply(CFG05$indicadores$id, function(id) {
  f <- obtener_json(paste0("https://api.esios.ree.es/indicators/", id),
                    list(values = "false", locale = "es"),
                    sprintf("esios_ficha_%d.json", id), cab_esios())$indicator
  geos <- paste(vapply(f$geos %||% list(), function(g)
    paste0(g$geo_id, "=", g$geo_name), ""), collapse = "; ")
  data.table(id = id, nombre = f$name %||% NA, nombre_corto = f$short_name %||% NA,
             magnitud = paste(vapply(f$magnitud %||% list(), function(m) m$name %||% "", ""),
                              collapse = "; "),
             paso_tiempo = paste(vapply(f$tiempo %||% list(), function(m) m$name %||% "", ""),
                                 collapse = "; "),
             geografias = geos, descripcion = sin_html(f$description))
}), fill = TRUE)
fwrite(fichas, file.path(CFG05$salida, "05_1_fichas_indicadores_usados.csv"))
# Para qué: marcar en la descripción las palabras que responden P1–P4.
claves <- c(convencional = "convencional", bombeo = "bombeo",
            turbinacion = "turbin", puro = "\\bpuro", mixto = "mixt",
            neto = "\\bnet[ao]", signo = "signo|negativ|positiv",
            almacenamiento = "almacen")
marcas <- fichas[, c(list(id = id),
  lapply(claves, function(k) grepl(k, descripcion, ignore.case = TRUE)))]
fwrite(marcas, file.path(CFG05$salida, "05_1_palabras_clave_en_fichas.csv"))

# ---------------------------------------------------------------
# 3. PASO 2: SERIES HORARIAS Y CONVENCIÓN DE SIGNOS (P4)
# ---------------------------------------------------------------
meses <- seq(CFG05$inicio, CFG05$fin, by = "month")
descargar_esios_mes <- function(id, m0) {
  # Para qué: un mes por petición (respuestas pequeñas y caché por mes).
  m1 <- seq(m0, by = "month", length.out = 2)[2]
  q <- list(start_date = format(as.POSIXct(paste(m0, "00:00"), tz = CFG05$zona_local),
                                "%Y-%m-%dT%H:%M:%S%z"),
            end_date   = format(as.POSIXct(paste(m1, "00:00"), tz = CFG05$zona_local) - 1,
                                "%Y-%m-%dT%H:%M:%S%z"),
            time_trunc = "hour", time_agg = "average", locale = "es")
  if (!is.null(CFG05$geo_id_esios)) q[["geo_ids[]"]] <- CFG05$geo_id_esios
  j <- obtener_json(paste0("https://api.esios.ree.es/indicators/", id), q,
                    sprintf("esios_%d_%s.json", id, format(m0, "%Y%m")), cab_esios())
  v <- j$indicator$values
  if (!length(v)) { log_msg("  AVISO: sin valores para ", id, " en ", format(m0, "%Y-%m"),
                            " (¿geografía no disponible?)"); return(NULL) }
  rbindlist(lapply(v, function(x) data.table(
    id = id, t_utc = as.POSIXct(x$datetime_utc, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    valor = as.numeric(x$value), geo_id = x$geo_id %||% NA, geo = x$geo_name %||% NA)))
}
log_msg("Paso 2: series horarias ESIOS (", nrow(CFG05$indicadores), " indicadores)")
series <- rbindlist(lapply(CFG05$indicadores$id, function(id)
  rbindlist(lapply(meses, function(m) descargar_esios_mes(id, m)))), fill = TRUE)
series <- merge(series, CFG05$indicadores, by = "id")
# Para qué: año y mes en hora local, igual que el balance mensual de REData.
series[, `:=`(anio = as.integer(format(t_utc, "%Y", tz = CFG05$zona_local)),
              mes = as.Date(format(t_utc, "%Y-%m-01", tz = CFG05$zona_local)))]
fwrite(series, file.path(CFG05$salida, "05_2_series_horarias.csv"))
log_msg("  Geografías recibidas: ", paste(unique(paste(series$id, series$geo)), collapse = " | "))
# Para qué: si un indicador trae varias geografías, se conserva la primera para
# no sumar sistemas distintos en la energía mensual.
geo_usada <- series[, .(geo = geo[1]), by = id]
series <- series[geo_usada, on = .(id, geo)]

# Para qué: cuántas horas son negativas, positivas o cero, por indicador y año.
signos <- series[, .(horas = .N,
                     pct_negativo = round(100 * mean(valor < 0, na.rm = TRUE), 2),
                     pct_cero     = round(100 * mean(valor == 0, na.rm = TRUE), 2),
                     pct_positivo = round(100 * mean(valor > 0, na.rm = TRUE), 2),
                     minimo = min(valor, na.rm = TRUE), p01 = quantile(valor, .01, na.rm = TRUE),
                     mediana = median(valor, na.rm = TRUE), maximo = max(valor, na.rm = TRUE)),
                 by = .(id, etiqueta, papel, anio)]
fwrite(signos, file.path(CFG05$salida, "05_2_signos_por_anio.csv"))
signos_mes <- series[, .(pct_negativo = round(100 * mean(valor < 0, na.rm = TRUE), 2),
                         minimo = min(valor, na.rm = TRUE)), by = .(id, etiqueta, mes)]
fwrite(signos_mes, file.path(CFG05$salida, "05_2_signos_por_mes.csv"))

# Para qué: si hay hidráulica y consumo de bombeo horarios, ver si los negativos
# de la hidráulica coinciden con las horas de bombeo (indicio de serie neta).
hid <- series[papel == "hidraulica", .(t_utc, H = valor)]
cb  <- series[papel == "consumo_bombeo", .(t_utc, C = valor)]
if (nrow(hid) && nrow(cb)) {
  hc <- merge(hid, cb, by = "t_utc")
  coincidencia <- hc[, .(horas = .N,
    pct_H_negativa = round(100 * mean(H < 0), 2),
    pct_bombeo_activo_si_H_neg = round(100 * mean(abs(C[H < 0]) > 50), 2),
    cor_H_C = round(cor(H, abs(C), use = "complete.obs"), 3))]
  fwrite(coincidencia, file.path(CFG05$salida, "05_2_negativos_vs_bombeo.csv"))
}

# ---------------------------------------------------------------
# 4. PASO 3: BALANCE MENSUAL PENINSULAR DE REDATA (fuente independiente)
# ---------------------------------------------------------------
# Para qué: REData publica por separado hidráulica, turbinación de bombeo y
# consumo de bombeo; sirve de patrón para identificar qué mide la serie ESIOS.
log_msg("Paso 3: balance eléctrico mensual (REData)")
aplanar_redata <- function(j) {
  # Para qué: el JSON de REData anida grupos (Renovable, No renovable,
  # Almacenamiento, Demanda) y dentro componentes con valores mensuales.
  filas <- list()
  agregar <- function(grupo, comp) {
    a <- comp$attributes
    vals <- a$values %||% list()
    if (length(vals)) filas[[length(filas) + 1]] <<- data.table(
      grupo = grupo, componente = a$title %||% comp$type,
      mes = as.Date(substr(vapply(vals, `[[`, "", "datetime"), 1, 10)),
      mwh = vapply(vals, function(v) as.numeric(v$value), 0))
  }
  for (g in j$included %||% list()) {
    contenido <- g$attributes$content
    if (length(contenido)) for (c in contenido) agregar(g$type %||% g$attributes$title, c)
    else agregar(g$type %||% "", g)
  }
  rbindlist(filas)
}
redata <- rbindlist(lapply(unique(year(meses)), function(a) {
  j <- obtener_json("https://apidatos.ree.es/es/datos/balance/balance-electrico",
    list(start_date = sprintf("%d-01-01T00:00", a), end_date = sprintf("%d-12-31T23:59", a),
         time_trunc = "month", geo_trunc = if (!is.null(CFG05$redata_geo_limit)) "electric_system",
         geo_limit = CFG05$redata_geo_limit, geo_ids = CFG05$redata_geo_id),
    sprintf("redata_balance_%d.json", a))
  aplanar_redata(j)
}))
fwrite(redata, file.path(CFG05$salida, "05_3_redata_balance_mensual.csv"))
log_msg("  Componentes REData: ", paste(unique(redata$componente), collapse = " | "))

# Para qué: localizar por nombre los tres componentes que interesan.
buscar <- function(patron, excluir = NULL) {
  x <- redata[grepl(patron, componente, ignore.case = TRUE)]
  if (!is.null(excluir)) x <- x[!grepl(excluir, componente, ignore.case = TRUE)]
  x[, .(mwh = sum(mwh)), by = mes]
}
# "Hidroeólica" (Canarias) se excluye por si el ámbito no fuera solo peninsular.
R_H <- buscar("^hidr", excluir = "bombeo|e[oó]lica")
R_T <- buscar("turbinaci")
R_C <- buscar("consumo.*bombeo")
patron <- Reduce(function(a, b) merge(a, b, by = "mes", all = TRUE),
                 list(setnames(R_H, "mwh", "REDATA_hidraulica"),
                      setnames(R_T, "mwh", "REDATA_turbinacion"),
                      setnames(R_C, "mwh", "REDATA_consumo")))
# Para qué: trabajar el consumo en valor absoluto, sea cual sea su signo en REData.
patron[, REDATA_consumo_abs := abs(REDATA_consumo)]
for (n in c("REDATA_hidraulica", "REDATA_turbinacion", "REDATA_consumo"))
  if (all(is.na(patron[[n]]))) log_msg("  AVISO: REData no trae el componente ", n,
    "; revisa 05_3_redata_balance_mensual.csv y ajusta el patrón de buscar()")

# ---------------------------------------------------------------
# 5. PASO 4: ¿QUÉ COMBINACIÓN DEL BALANCE REPRODUCE LA SERIE? (P1, P2)
# ---------------------------------------------------------------
# Para qué: la energía mensual (MWh) es la suma de las medias horarias (MW·h).
log_msg("Paso 4: comparación mensual ESIOS frente a REData")
energia <- series[papel == "hidraulica", .(horas = .N, ESIOS_mwh = sum(valor, na.rm = TRUE)),
                  by = .(etiqueta, mes)]
comp <- merge(energia, patron, by = "mes")
candidatas <- list(
  "Hidráulica sin bombeo"                    = quote(REDATA_hidraulica),
  "Hidráulica + turbinación"                 = quote(REDATA_hidraulica + REDATA_turbinacion),
  "Hidráulica + turbinación - consumo"       = quote(REDATA_hidraulica + REDATA_turbinacion - REDATA_consumo_abs),
  "Hidráulica - consumo"                     = quote(REDATA_hidraulica - REDATA_consumo_abs))
largo <- rbindlist(lapply(names(candidatas), function(n)
  comp[, .(etiqueta, mes, horas, ESIOS_mwh, candidata = n,
           REDATA_mwh = eval(candidatas[[n]]))]))
largo[, `:=`(error_rel = (ESIOS_mwh - REDATA_mwh) / abs(REDATA_mwh),
             anio = year(mes),
             tramo = fifelse(mes < CFG05$fecha_cambio_ree, "antes_cambio_REE", "despues_cambio_REE"))]
fwrite(largo, file.path(CFG05$salida, "05_4_comparacion_mensual.csv"))

ajuste <- largo[, .(meses = .N,
                    mediana_error_abs = round(median(abs(error_rel), na.rm = TRUE), 4),
                    max_error_abs = round(max(abs(error_rel), na.rm = TRUE), 4),
                    sesgo_medio = round(mean(error_rel, na.rm = TRUE), 4)),
                by = .(etiqueta, candidata)][order(etiqueta, mediana_error_abs)]
ajuste[, coincide := mediana_error_abs <= CFG05$tolerancia_coincidencia]
fwrite(ajuste, file.path(CFG05$salida, "05_4_ajuste_por_candidata.csv"))

# ---------------------------------------------------------------
# 6. PASO 5: HOMOGENEIDAD 2024 FRENTE A 2025 (P5)
# ---------------------------------------------------------------
# Para qué: si la definición cambió, la mejor combinación o su error cambian
# de un año a otro (o antes y después del 27-ene-2025).
log_msg("Paso 5: homogeneidad por año y por tramo")
por_anio <- largo[, .(mediana_error_abs = round(median(abs(error_rel), na.rm = TRUE), 4),
                      sesgo_medio = round(mean(error_rel, na.rm = TRUE), 4)),
                  by = .(etiqueta, candidata, anio)]
mejor_anio <- por_anio[order(mediana_error_abs), .SD[1], by = .(etiqueta, anio)][order(etiqueta, anio)]
# Para qué: lo mismo, pero antes y después de la reclasificación de REE.
mejor_tramo <- largo[, .(mediana_error_abs = round(median(abs(error_rel), na.rm = TRUE), 4)),
                     by = .(etiqueta, candidata, tramo)][order(mediana_error_abs), .SD[1],
                     by = .(etiqueta, tramo)][order(etiqueta, tramo)]
fwrite(mejor_tramo, file.path(CFG05$salida, "05_5_mejor_candidata_por_tramo.csv"))
# Para qué: la definición se declara homogénea solo si la mejor candidata es la
# misma en todos los años y en ambos tramos.
homogenea <- merge(mejor_anio[, .(cand_anios = uniqueN(candidata)), by = etiqueta],
                   mejor_tramo[, .(cand_tramos = uniqueN(candidata)), by = etiqueta], by = "etiqueta")
homogenea[, homogenea := cand_anios == 1 & cand_tramos == 1]
fwrite(por_anio, file.path(CFG05$salida, "05_5_ajuste_por_anio.csv"))
fwrite(mejor_anio, file.path(CFG05$salida, "05_5_mejor_candidata_por_anio.csv"))

# Para qué: prueba de un salto en el error de la mejor candidata global entre
# tramos (Wilcoxon, no paramétrica; pocos meses por tramo).
mejor_global <- ajuste[, .SD[1], by = etiqueta]
salto <- largo[mejor_global[, .(etiqueta, candidata)], on = .(etiqueta, candidata)][
  , {
    a <- error_rel[tramo == "antes_cambio_REE"]; d <- error_rel[tramo == "despues_cambio_REE"]
    p <- if (length(a) >= 3 && length(d) >= 3) suppressWarnings(wilcox.test(a, d)$p.value) else NA
    .(candidata = candidata[1], media_antes = round(mean(a), 4),
      media_despues = round(mean(d), 4), p_wilcoxon = signif(p, 3))
  }, by = etiqueta]
fwrite(salto, file.path(CFG05$salida, "05_5_salto_cambio_REE.csv"))

# Para qué: figura del error relativo mensual de cada candidata en el tiempo.
g <- ggplot(largo, aes(mes, 100 * error_rel, colour = candidata)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_vline(xintercept = CFG05$fecha_cambio_ree, linetype = 2) +
  geom_line() + geom_point(size = 1) + facet_wrap(~ etiqueta, ncol = 1) +
  labs(x = NULL, y = "Error relativo ESIOS frente a REData (%)", colour = NULL,
       title = "Serie hidráulica ESIOS frente a combinaciones del balance REData",
       subtitle = "Línea discontinua: reclasificación del bombeo por REE (27-ene-2025)") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom")
ggsave(file.path(CFG05$salida, "05_5_error_mensual_por_candidata.png"), g,
       width = 9, height = 5 + 2 * length(unique(largo$etiqueta)), dpi = 150)

# ---------------------------------------------------------------
# 7. PASO 6: INFORME Y BORRADOR DE CONSULTA A REE
# ---------------------------------------------------------------
# Para qué: resumir las respuestas a P1–P5 y dejar listo lo que no se puede
# resolver con datos (sobre todo P3: bombeo puro frente a mixto).
log_msg("Paso 6: informe")
lin <- c("# Verificación de la serie hidráulica y del bombeo (script 05)",
         paste0("Generado: ", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
         "## P1–P2. Qué mide la serie y si incluye la turbinación",
         "Combinación del balance REData que mejor reproduce la energía mensual:")
for (i in seq_len(nrow(mejor_global))) with(mejor_global[i], lin <<- c(lin,
  sprintf("- %s: **%s** (mediana del error abs. %.1f %%; %s)", etiqueta, candidata,
          100 * mediana_error_abs, ifelse(coincide, "coincide", "NO coincide con la tolerancia"))))
lin <- c(lin, "", "Interpretación:",
  "- 'Hidráulica sin bombeo' => serie convencional; la turbinación ya está excluida.",
  "- 'Hidráulica + turbinación' => serie total; incluye la turbinación de bombeo.",
  "- 'Hidráulica + turbinación - consumo' => serie neta del ciclo de bombeo (admite negativos).",
  "", "## P3. Bombeo puro y mixto",
  "No se puede resolver con datos agregados. Revisar 05_1_fichas_indicadores_usados.csv",
  "(columnas 'puro' y 'mixto' en 05_1_palabras_clave_en_fichas.csv) y enviar la consulta a REE.",
  "", "## P4. Signos (porcentaje de horas negativas por año)")
for (i in seq_len(nrow(signos))) with(signos[i], lin <<- c(lin,
  sprintf("- %s, %d: %.2f %% negativas; mínimo %.0f MW", etiqueta, anio, pct_negativo, minimo)))
lin <- c(lin, "", "## P5. Homogeneidad 2024–2025 (mejor candidata por año)")
for (i in seq_len(nrow(mejor_anio))) with(mejor_anio[i], lin <<- c(lin,
  sprintf("- %s, %d: %s (mediana error abs. %.1f %%)", etiqueta, anio, candidata,
          100 * mediana_error_abs)))
for (i in seq_len(nrow(salto))) with(salto[i], lin <<- c(lin,
  sprintf("- Salto en el error antes/después del 27-ene-2025 (%s): %.2f %% -> %.2f %%, p = %s",
          etiqueta, 100 * media_antes, 100 * media_despues, p_wilcoxon)))
for (i in seq_len(nrow(mejor_tramo))) with(mejor_tramo[i], lin <<- c(lin,
  sprintf("- %s, %s: %s (mediana error abs. %.1f %%)", etiqueta, tramo, candidata,
          100 * mediana_error_abs)))
for (i in seq_len(nrow(homogenea))) with(homogenea[i], lin <<- c(lin, "",
  sprintf("**Veredicto %s: definición %s.**", etiqueta,
          ifelse(homogenea, "HOMOGÉNEA en 2024–2025",
                 "NO homogénea; la respuesta de P1–P2 vale solo por tramos (ver arriba)"))))
lin <- c(lin, "", "Si la definición no es homogénea (o p < 0,05), armonizar la serie antes de",
         "modelar o tratar 2025 por separado.")
writeLines(lin, file.path(CFG05$salida, "05_6_informe_verificacion.md"))

ids_txt <- paste(sprintf("%d (%s)", fichas$id, fichas$nombre), collapse = "; ")
consulta <- c("Asunto: Consulta sobre la definición de indicadores de hidráulica y bombeo en ESIOS", "",
  "Estimados señores:", "",
  "Estoy desarrollando una investigación doctoral con datos públicos de ESIOS y REData",
  sprintf("(periodo %s a %s, sistema peninsular). Les agradecería que me confirmaran,",
          CFG05$inicio, CFG05$fin),
  sprintf("para los indicadores %s:", ids_txt), "",
  "1. Qué magnitud representa exactamente la serie hidráulica (generación convencional,",
  "   total hidráulica o generación neta del ciclo de bombeo).",
  "2. Si la turbinación de bombeo está excluida de dicha serie.",
  "3. Si la turbinación de bombeo incluye instalaciones de bombeo puro, mixto o ambas, y",
  "   cómo se separa en las centrales mixtas la energía bombeada de la aportación natural.",
  "4. La convención de signos y la interpretación de los valores negativos.",
  "5. Si la reclasificación del bombeo como almacenamiento (enero de 2025) modificó la",
  "   definición o recalculó retroactivamente estos indicadores en 2024.", "",
  "Muchas gracias por su atención.", "", "Atentamente,", "Alexander Trilleras Martínez",
  "Doctorando en Estadística Multivariante Aplicada, Universidad de Salamanca")
writeLines(consulta, file.path(CFG05$salida, "05_6_borrador_consulta_REE.txt"))

writeLines(capture.output(sessionInfo()), file.path(CFG05$salida, "05_sessionInfo.txt"))
log_msg("Fin. Resultados en ", normalizePath(CFG05$salida))
