# =============================================================================
# 00c_calendario_ESIOS.R
# Propósito:
#   Construir el calendario diario 2024-2025 del sistema peninsular español,
#   que usarán los modelos de comportamiento esperado (fase 2):
#     1. Festivos nacionales y autonómicos (calendarios oficiales del BOE).
#     2. Fracción de población peninsular afectada por los festivos.
#     3. Puentes, definidos con una regla documentada y reproducible.
#     4. Período navideño (24 de diciembre al 6 de enero).
#     5. Días de cambio de hora y tipo de día.
# Entradas (en la carpeta de trabajo o en datos_originales/):
#   festivos_ccaa_peninsulares_2024_2025.csv  -> un registro por fecha y comunidad
#   poblacion_ccaa_peninsulares.csv           -> población por comunidad (INE)
# Salidas (carpeta resultados_00c/):
#   calendario_diario_2024_2025.csv, resúmenes por año, lista de puentes y figura.
# No usa datos eléctricos: el calendario se construye antes de ver las series.
# =============================================================================
options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({ library(data.table); library(ggplot2) })

DIR_OUT <- "resultados_00c"
dir.create(DIR_OUT, showWarnings = FALSE)

buscar_entrada <- function(nombre) {
  for (ruta in c(file.path("datos_originales", nombre), nombre)) if (file.exists(ruta)) return(ruta)
  stop("No se encuentra ", nombre, " en datos_originales/ ni en el directorio de trabajo.")
}

# --- 1. Lectura de festivos y población --------------------------------------
# Para qué: cargar los festivos oficiales (una fila por fecha y comunidad) y la
# población de cada comunidad peninsular, que sirve de ponderación.
fest <- fread(buscar_entrada("festivos_ccaa_peninsulares_2024_2025.csv"), encoding = "UTF-8")
pob  <- fread(buscar_entrada("poblacion_ccaa_peninsulares.csv"), encoding = "UTF-8")
fest[, fecha := as.IDate(fecha)]
stopifnot(!anyDuplicated(fest[, .(fecha, ccaa_codigo)]),
          setequal(unique(fest$ccaa_codigo), pob$ccaa_codigo),
          nrow(pob) == 15L)
pob[, peso := poblacion_millones_aprox / sum(poblacion_millones_aprox)]
CCAA <- pob$ccaa_codigo

# --- 2. Rejilla diaria comunidad x día -------------------------------------------
# Para qué: tener, para cada comunidad y cada día, si es festivo y si es fin de
# semana. Es la base para calcular fracciones y puentes por comunidad.
dias <- data.table(fecha = seq(as.IDate("2023-12-30"), as.IDate("2026-01-02"), by = "day"))
dias[, dow := as.integer(format(as.Date(fecha), "%u"))]          # 1 = lunes ... 7 = domingo
rej <- CJ(fecha = dias$fecha, ccaa_codigo = CCAA)
rej <- merge(rej, dias, by = "fecha")
rej <- merge(rej, fest[, .(fecha, ccaa_codigo, festivo = TRUE)], by = c("fecha", "ccaa_codigo"), all.x = TRUE)
rej[is.na(festivo), festivo := FALSE]
rej[, fin_semana := dow >= 6L]
rej[, no_laborable := festivo | fin_semana]
setorder(rej, ccaa_codigo, fecha)

# --- 3. Regla de puentes (por comunidad) -------------------------------------------
# Para qué: identificar los días laborables que muchas personas no trabajan porque
# quedan aislados entre dos días no laborables.
# REGLA: un día d es puente en la comunidad c si
#   (i)  d es lunes a viernes y no es festivo en c;
#   (ii) el día anterior y el siguiente son no laborables en c (fin de semana o festivo);
#   (iii) al menos uno de esos dos días es festivo en c.
# Casos típicos: festivo en martes -> lunes puente; festivo en jueves -> viernes puente;
# miércoles entre dos festivos (martes y jueves).
rej[, `:=`(prev_nl = shift(no_laborable, 1L), next_nl = shift(no_laborable, -1L),
           prev_f = shift(festivo, 1L), next_f = shift(festivo, -1L)), by = ccaa_codigo]
rej[, puente := !fin_semana & !festivo & prev_nl & next_nl & (prev_f | next_f)]
rej[is.na(puente), puente := FALSE]

# --- 4. Calendario diario peninsular -------------------------------------------------
# Para qué: resumir por día lo que ocurre en las 15 comunidades, ponderado por población.
rej <- merge(rej, pob[, .(ccaa_codigo, peso)], by = "ccaa_codigo")
cal <- rej[, .(
  dow = dow[1],
  n_ccaa_festivo = sum(festivo),
  frac_poblacion_festivo = round(sum(peso * festivo), 4),
  ccaa_festivo = paste(sort(ccaa_codigo[festivo]), collapse = "|"),
  n_ccaa_puente = sum(puente),
  frac_poblacion_puente = round(sum(peso * puente), 4),
  ccaa_puente = paste(sort(ccaa_codigo[puente]), collapse = "|")
), by = fecha]
cal <- cal[fecha >= as.IDate("2024-01-01") & fecha <= as.IDate("2025-12-31")]
setorder(cal, fecha)

# Festivo común: lo es en las 15 comunidades peninsulares (incluye los nacionales
# del BOE y los que todas las comunidades eligieron, como el 6 de enero).
cal[, festivo_comun_peninsular := n_ccaa_festivo == 15L]
cal[, festivo_autonomico_parcial := n_ccaa_festivo > 0L & n_ccaa_festivo < 15L]

# --- 5. Período navideño ---------------------------------------------------------------
# Para qué: marcar el período especial del 24 de diciembre al 6 de enero (ambos
# incluidos). Se conserva la misma definición de la marca ya construida.
md <- format(as.Date(cal$fecha), "%m-%d")
cal[, periodo_navidad := md >= "12-24" | md <= "01-06"]

# --- 6. Días de cambio de hora -------------------------------------------------------------
# Para qué: los días de 23 o 25 horas locales son controles negativos en la validación.
desfase <- function(f, h) format(as.POSIXct(paste(f, h), tz = "Europe/Madrid"), "%z")
cal[, cambio_hora := desfase(fecha, "00:30:00") != desfase(fecha, "23:30:00")]

# --- 7. Tipo de día ----------------------------------------------------------------------
# Para qué: la categoría que usará la referencia M1 (perfil robusto por calendario).
# Convención: un día cuenta como festivo o puente si afecta al menos a la mitad de la
# población peninsular (umbral 0,5). Las fracciones continuas se conservan para el GAM.
UMBRAL <- 0.5
cal[, tipo_dia := fcase(
  dow == 7L | frac_poblacion_festivo >= UMBRAL, "domingo_o_festivo",
  dow == 6L,                                     "sabado",
  frac_poblacion_puente >= UMBRAL,               "puente",
  default =                                      "laborable")]
cal[, dia_semana := c("lunes", "martes", "miércoles", "jueves", "viernes", "sábado", "domingo")[dow]]
cal[, anio := as.integer(format(as.Date(fecha), "%Y"))]
setcolorder(cal, c("fecha", "anio", "dia_semana", "dow", "tipo_dia"))

# --- 8. Salidas y comprobaciones -----------------------------------------------------------
# Para qué: dejar evidencia verificable de lo construido.
stopifnot(nrow(cal) == 731L, !anyDuplicated(cal$fecha), sum(cal$cambio_hora) == 4L)
fwrite(cal, file.path(DIR_OUT, "calendario_diario_2024_2025.csv"))

fest_dias <- cal[n_ccaa_festivo > 0, .(fecha, dia_semana, n_ccaa_festivo, frac_poblacion_festivo, ccaa_festivo)]
fwrite(fest_dias, file.path(DIR_OUT, "dias_festivos_con_fraccion.csv"))
puentes <- cal[n_ccaa_puente > 0, .(fecha, dia_semana, n_ccaa_puente, frac_poblacion_puente, ccaa_puente, periodo_navidad)]
fwrite(puentes, file.path(DIR_OUT, "puentes_detectados.csv"))
resumen <- cal[, .(dias = .N,
                   festivos_comunes = sum(festivo_comun_peninsular),
                   dias_con_festivo_autonomico_parcial = sum(festivo_autonomico_parcial),
                   festivos_comunes_en_laborable = sum(festivo_comun_peninsular & dow <= 5),
                   dias_con_algun_puente = sum(n_ccaa_puente > 0),
                   dias_tipo_puente = sum(tipo_dia == "puente"),
                   dias_navidad = sum(periodo_navidad),
                   dias_cambio_hora = sum(cambio_hora)), by = anio]
fwrite(resumen, file.path(DIR_OUT, "resumen_calendario_por_anio.csv"))
print(resumen)
print(cal[, .N, by = .(anio, tipo_dia)][order(anio, tipo_dia)])

g <- ggplot(cal, aes(as.Date(fecha))) +
  geom_rect(data = cal[periodo_navidad == TRUE], aes(xmin = as.Date(fecha) - .5, xmax = as.Date(fecha) + .5,
            ymin = -Inf, ymax = Inf), fill = "grey85") +
  geom_col(aes(y = frac_poblacion_festivo, fill = "Festivo"), width = 1) +
  geom_col(aes(y = -frac_poblacion_puente, fill = "Puente"), width = 1) +
  geom_hline(yintercept = 0, linewidth = .3) +
  scale_fill_manual(values = c(Festivo = "#1f4e79", Puente = "#e69f00"), name = NULL) +
  scale_y_continuous(labels = function(x) paste0(abs(100 * x), " %")) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b\n%Y", expand = c(0, 0)) +
  labs(title = "Calendario peninsular 2024-2025: población afectada por festivos y puentes",
       subtitle = "Arriba: festivos. Abajo: puentes. Sombreado: período navideño (24 dic - 6 ene)",
       x = NULL, y = "Población peninsular afectada",
       caption = "Fuentes: BOE (fiestas laborales 2024 y 2025); INE (población). Elaboración propia.") +
  theme_bw(base_size = 10) + theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave(file.path(DIR_OUT, "calendario_festivos_puentes.png"), g, width = 11, height = 4.5, dpi = 160)
writeLines(capture.output(sessionInfo()), file.path(DIR_OUT, "sesion_R.txt"))
message("00c completado: calendario en ", DIR_OUT, "/")
