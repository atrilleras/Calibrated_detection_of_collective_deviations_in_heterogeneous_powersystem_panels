  # VERSION CORREGIDA 2026-11-11:
  # (1) data.table: filtro explicito por columna booleana.
  # (2) fechas de corte calculadas en Europe/Madrid y expresadas en UTC.
  # Compatible con configuracion_01a_ESIOS.R original.
  # =====================================================================
  # ESIOS | FASE 2, PASO 1: SELECCION Y PREPARACION DEL PANEL PARA MODELOS
  # Entrada preferida: resultados_00b/panel_integro_con_marcadores.rds
  # Alternativa: resultados_00/panel_integrado_exploratorio.csv
  # Salida: resultados_01a/ (panel, calendario, auditoria e inventario)
  # NO ajusta modelos, NO imputa ni decide que observaciones son anomalas.
  # =====================================================================
  
  if (!requireNamespace("data.table", quietly=TRUE)) {
    stop("Instalar paquete necesario: install.packages('data.table')")
  }
  library(data.table)
  if (!file.exists(file.path("R", "configuracion_01a_ESIOS.R"))) {
    stop("No aparece configuracion_01a_ESIOS.R en el directorio del proyecto")
  }
  source(file.path("R", "configuracion_01a_ESIOS.R"), encoding="UTF-8")
  set.seed(20261111)
  dir.create(CFG01$directorio_salida, showWarnings=FALSE, recursive=TRUE)
  OUT <- CFG01$directorio_salida
  
  # ----------------------------
  # 1. Cargar panel previamente auditado
  # ----------------------------
  rds_00b <- "resultados_00b/panel_integro_con_marcadores.rds"
  csv_00 <- "resultados_00/panel_integrado_exploratorio.csv"
  if (file.exists(rds_00b)) {
    p <- as.data.table(readRDS(rds_00b))
    origen <- rds_00b
  } else if (file.exists(csv_00)) {
    p <- fread(csv_00, na.strings=c("", "NA", "NaN"), showProgress=FALSE)
    origen <- csv_00
    warning("No se encontro el panel 00b; se utiliza CSV de auditoria 00")
  } else {
    stop("Ejecute primero 00_auditoria... y 00b_cierre_auditoria...; no hay panel")
  }
  
  cols <- c("fecha_utc", CFG01$variables_modelado,
            "n_puntos_5min", "n_validos_5min",
            "revisar_demanda_5min", "revisar_fecha_1sep2024")
  trazas <- paste0("traza_", setdiff(CFG01$variables_modelado, "demanda_real"))
  if (length(setdiff(c(cols, trazas), names(p)))) {
    stop("Faltan columnas: ", paste(setdiff(c(cols, trazas), names(p)), collapse=", "))
  }
  
  # Clave estrictamente UTC, sin interpretar duplicaciones de hora local como errores.
  parse_utc <- function(x) {
    if (inherits(x, "POSIXt")) return(as.POSIXct(x, tz="UTC"))
    z <- as.character(x)
    z <- gsub("T", " ", z, fixed=TRUE)
    z <- sub("(Z|\\+00:00)$", "", z)
    as.POSIXct(z, format="%Y-%m-%d %H:%M:%S", tz="UTC")
  }
  if ("instante_utc" %in% names(p)) {
    p[, t_utc := parse_utc(instante_utc)]
  } else {
    p[, t_utc := parse_utc(fecha_utc)]
  }
  if (anyNA(p$t_utc)) stop("Existen fechas UTC invalidas")
  setorder(p, t_utc)
  if (anyDuplicated(p$t_utc)) stop("Existen UTC duplicadas")
  if (any(as.numeric(diff(p$t_utc), units="hours") != 1)) {
    stop("La secuencia UTC no es estrictamente horaria")
  }
  if (nrow(p) != 17544L) {
    warning("El panel no tiene las 17.544 horas teoricas: ", nrow(p))
  }
  
  # ----------------------------
  # 2. Calendario local, calendario UTC y fecha de corte (sin fuga)
  # ----------------------------
  local_date <- function(x) as.Date(format(x, "%Y-%m-%d", tz=CFG01$zona_local))
  p[, fecha_local_modelo := local_date(t_utc)]
  p[, fecha_utc_dia := as.Date(format(t_utc, "%Y-%m-%d", tz="UTC"))]
  p[, hora_local_modelo := as.integer(format(t_utc, "%H", tz=CFG01$zona_local))]
  p[, hora_utc_modelo := as.integer(format(t_utc, "%H", tz="UTC"))]
  p[, dow_local := as.integer(format(t_utc, "%u", tz=CFG01$zona_local))]  # 1=lunes
  p[, dow_utc := as.integer(format(t_utc, "%u", tz="UTC"))]
  p[, fin_semana_modelo := dow_local %in% c(6L,7L)]
  p[, mes_local_modelo := as.integer(format(t_utc, "%m", tz=CFG01$zona_local))]
  p[, mes_utc_modelo := as.integer(format(t_utc, "%m", tz="UTC"))]
  p[, doy_utc := as.integer(format(t_utc, "%j", tz="UTC"))]
  p[, desfase_utc_local := format(t_utc, "%z", tz=CFG01$zona_local)]
  p[, hora_local_repetida := .N > 1L, by=.(fecha_local_modelo,hora_local_modelo)]
  
  # Dias que incluyen un cambio de horario; no eliminar la hora repetida de octubre.
  cambios <- p[!is.na(shift(desfase_utc_local)) &
                 desfase_utc_local != shift(desfase_utc_local), unique(fecha_local_modelo)]
  p[, cambio_horario := fecha_local_modelo %in% cambios]
  p[, navidad := (mes_local_modelo==12L & as.integer(format(fecha_local_modelo,"%d"))>=24L) |
                      (mes_local_modelo==1L & as.integer(format(fecha_local_modelo,"%d"))<=6L)]
  
  # Cada instante pronosticado hereda el corte de las 00:00 de SU dia local.
  # El ajuste en la fase siguiente solo podra emplear observaciones t_utc < corte_utc.
  fechas <- unique(p[, .(fecha_local_modelo)])
  # La medianoche se interpreta primero en la zona local espanola (incluye DST).
  # Despues se expresa en UTC preservando el mismo instante, para comparar
  # tiempos POSIXct con el mismo atributo de zona y evitar .check_tzones.
  fechas[, corte_local := as.POSIXct(
    paste(fecha_local_modelo, "00:00:00"), tz=CFG01$zona_local)]
  fechas[, corte_utc := as.POSIXct(
    as.numeric(corte_local), origin="1970-01-01", tz="UTC")]
  fechas[, corte_local := NULL]
  setkey(fechas, fecha_local_modelo)
  p <- merge(p, fechas, by="fecha_local_modelo", all.x=TRUE, sort=FALSE)
  setorder(p, t_utc)
  if (any(p$t_utc < p$corte_utc)) stop("Error: algunas horas anteceden su corte local")
  
  # ----------------------------
  # 3. Calendario de festivos y puentes: no inventar datos
  # ----------------------------
  dias <- data.table(fecha_local_modelo=seq(CFG01$inicio_local, CFG01$fin_local, by="day"))
  plantilla <- dias[, .(fecha_local=fecha_local_modelo,
                         festivo_nacional=NA_integer_,
                         fraccion_poblacion_festivo=NA_real_,
                         puente_confirmado=NA_integer_,
                         fuente="")]
  fwrite(plantilla, file.path(OUT,"01_plantilla_festivos_puentes.csv"))
  
  if (file.exists(CFG01$tabla_calendario)) {
    cal <- fread(CFG01$tabla_calendario, na.strings=c("", "NA"))
    nombres_requeridos <- c("fecha_local","festivo_nacional",
                             "fraccion_poblacion_festivo","puente_confirmado")
    if (length(setdiff(nombres_requeridos, names(cal)))) {
      stop("El calendario de festivos necesita columnas: ",
           paste(nombres_requeridos, collapse=", "))
    }
    cal[, fecha_local_modelo := as.Date(fecha_local)]
    if (anyNA(cal$fecha_local_modelo) || anyDuplicated(cal$fecha_local_modelo)) {
      stop("Fechas invalidas o duplicadas en calendario especial")
    }
    cal[, festivo_nacional := as.integer(festivo_nacional)]
    cal[, fraccion_poblacion_festivo := as.numeric(fraccion_poblacion_festivo)]
    cal[, puente_confirmado := as.integer(puente_confirmado)]
    if (any(!is.na(cal$festivo_nacional) & !cal$festivo_nacional %in% 0:1) ||
        any(!is.na(cal$puente_confirmado) & !cal$puente_confirmado %in% 0:1) ||
        any(!is.na(cal$fraccion_poblacion_festivo) &
            (cal$fraccion_poblacion_festivo < 0 | cal$fraccion_poblacion_festivo > 1))) {
      stop("Calendario: festivo y puente deben ser 0/1; fraccion entre 0 y 1")
    }
    cal <- cal[, .(fecha_local_modelo, festivo_nacional,
                   fraccion_poblacion_festivo, puente_confirmado)]
    dias <- merge(dias, cal, by="fecha_local_modelo", all.x=TRUE, sort=FALSE)
    estado_cal <- "proporcionado"
  } else {
    dias[, `:=`(festivo_nacional=NA_integer_,
                fraccion_poblacion_festivo=NA_real_,
                puente_confirmado=NA_integer_)]
    estado_cal <- "pendiente (solo plantilla)"
  }
  p <- merge(p, dias, by="fecha_local_modelo", all.x=TRUE, sort=FALSE)
  setorder(p, t_utc)
  
  # ----------------------------
  # 4. Marcas de periodo y exclusion futura de reajustes
  # ----------------------------
  p[, dentro_2024_2025_local := fecha_local_modelo>=CFG01$inicio_local &
                                   fecha_local_modelo<=CFG01$fin_local]
  p[, periodo := fifelse(fecha_local_modelo < CFG01$primer_pronostico,"arranque",
                 fifelse(fecha_local_modelo <= CFG01$fin_seleccion,"seleccion_2024",
                 fifelse(fecha_local_modelo <= CFG01$fin_calibracion,"calibracion_2024",
                 fifelse(fecha_local_modelo < CFG01$inicio_evento,"evaluacion_preapagon_2025",
                 fifelse(fecha_local_modelo <= CFG01$fin_cuarentena_apagon,"evento_cuarentena_provisional",
                         "evaluacion_posterior_2025")))))]
  # data.table: la condicion de filas debe ser una expresion logica explicita.
  p[dentro_2024_2025_local == FALSE, periodo := "fuera_ventana_local"]
  p[, cuarentena_apagon_para_futuros_ajustes :=
      fecha_local_modelo >= CFG01$inicio_evento &
      fecha_local_modelo <= CFG01$fin_cuarentena_apagon]
  p[, revision_1sep2024 := revisar_fecha_1sep2024 %in% TRUE]
  
  # ----------------------------
  # 5. Seleccion de cuatro series sin redundancias derivadas
  # ----------------------------
  variables <- data.table(
    variable=CFG01$variables_modelado,
    referencia_horaria=unname(CFG01$horas_referencia[CFG01$variables_modelado]),
    tipo=c("demanda","renovable","renovable","despachable"),
    estado=c("inicial","inicial","inicial","inicial"),
    observacion=c("festivos y hora local", "persistencia UTC", 
                  "hora UTC y periodo diurno", "requiere rezago de demanda residual prevista")
  )
  
  # Formato largo: cada hora x variable queda registrada con su calidad propia.
  comunes <- c("t_utc","fecha_local_modelo","fecha_utc_dia", "corte_utc",
               "hora_local_modelo","hora_utc_modelo","dow_local","dow_utc",
               "mes_local_modelo","mes_utc_modelo","doy_utc",
               "desfase_utc_local","hora_local_repetida", "cambio_horario",
               "navidad", "fin_semana_modelo", "festivo_nacional",
               "fraccion_poblacion_festivo", "puente_confirmado", "periodo",
               "dentro_2024_2025_local", "cuarentena_apagon_para_futuros_ajustes",
               "revision_1sep2024")
  long <- melt(
    p[, c(comunes, CFG01$variables_modelado, trazas), with=FALSE],
    id.vars=c(comunes,trazas),
    measure.vars=CFG01$variables_modelado,
    variable.name="variable", value.name="observado",
    variable.factor=FALSE
  )
  long[, estado_origen := fifelse(variable=="demanda_real", "sin_traza_externa",
    fifelse(variable=="eolica", as.character(traza_eolica),
    fifelse(variable=="solar_fotovoltaica", as.character(traza_solar_fotovoltaica),
    fifelse(variable=="ciclo_combinado", as.character(traza_ciclo_combinado), NA_character_))))]
  long[, calidad_propia := fifelse(is.na(observado),"faltante",
    fifelse(variable=="demanda_real", "observar_cobertura_5min",
            fifelse(estado_origen=="observado", "observado", "intervenido")))]
  # Para demanda la validez depende del numero de registros 5 min de la hora.
  # Se agrega por enlace de la clave UTC, sin alterar el dato de demanda.
  cobertura <- p[, .(t_utc, n_puntos_5min, n_validos_5min, revisar_demanda_5min)]
  long <- merge(long, cobertura, by="t_utc", all.x=TRUE, sort=FALSE)
  long[variable=="demanda_real" & !is.na(observado),
       calidad_propia := fifelse(n_puntos_5min==12 & n_validos_5min==12 &
         !(revisar_demanda_5min %in% TRUE), "observado", "incompleto")]
  long[, elegible_valor := dentro_2024_2025_local & !is.na(observado) &
                            calidad_propia == "observado"]
  long[, elegible_reajuste := elegible_valor &
                                !cuarentena_apagon_para_futuros_ajustes &
                                !(CFG01$quitar_1sep2024_sin_confirmacion & revision_1sep2024)]
  long[, hora_modelo := fifelse(variable %in% c("demanda_real","ciclo_combinado"),
                                 hora_local_modelo, hora_utc_modelo)]
  setorder(long,variable,t_utc)
  
  # ----------------------------
  # 6. Controles y productos verificables
  # ----------------------------
  resumen <- long[, .(
    n_horas=.N,
    faltantes=sum(is.na(observado)),
    valores_intervenidos=sum(calidad_propia=="intervenido",na.rm=TRUE),
    incompletos=sum(calidad_propia=="incompleto",na.rm=TRUE),
    elegibles_valor=sum(elegible_valor,na.rm=TRUE),
    elegibles_reajuste=sum(elegible_reajuste,na.rm=TRUE)
  ), by=.(variable, periodo)]
  setorder(resumen,variable,periodo)
  resumen_periodos <- unique(p[, .(t_utc, fecha_local_modelo, periodo)])[,
    .(horas=.N, dias_locales=uniqueN(fecha_local_modelo)), by=periodo]
  setorder(resumen_periodos,periodo)
  
  alertas <- data.table(
    indicador=c("origen","horas_utc","horas_fuera_ventana_local",
                "horas_locales_repetidas","dias_cambio_horario",
                "dias_calendario_sin_festivo_nacional",
                "dias_calendario_sin_fraccion_festivo",
                "dias_calendario_sin_puente_confirmado",
                "estado_calendario","exclusion_apagon_provisional_hasta"),
    valor=c(origen, nrow(p),sum(!p$dentro_2024_2025_local),
            sum(p$hora_local_repetida),length(cambios),
            sum(is.na(dias$festivo_nacional)),
            sum(is.na(dias$fraccion_poblacion_festivo)),
            sum(is.na(dias$puente_confirmado)),
            estado_cal,as.character(CFG01$fin_cuarentena_apagon))
  )
  
  # Panel amplio: datos originales + marcas. No se pierden columnas del panel base.
  saveRDS(p, file.path(OUT,"01_panel_4_series_y_contexto.rds"))
  saveRDS(long, file.path(OUT,"01_panel_modelado_largo.rds"))
  fwrite(long[, setdiff(names(long), trazas), with=FALSE],
         file.path(OUT,"01_panel_modelado_largo.csv"),dateTimeAs="ISO",bom=TRUE)
  fwrite(variables,file.path(OUT,"01_inventario_variables.csv"),bom=TRUE)
  fwrite(resumen,file.path(OUT,"01_resumen_calidad_por_periodo.csv"),bom=TRUE)
  fwrite(resumen_periodos,file.path(OUT,"01_distribucion_periodos.csv"),bom=TRUE)
  fwrite(alertas,file.path(OUT,"01_alertas_y_pendientes.csv"),bom=TRUE)
  saveRDS(CFG01,file.path(OUT,"01_configuracion_congelada.rds"))
  writeLines(capture.output(sessionInfo()),file.path(OUT,"01_sesion_R.txt"))
  writeLines(c(
    "ESIOS - FASE 2 / PASO 1 | Panel base (sin modelos)",
    paste("Fuente:",origen),
    paste("Filas panel:",nrow(p)),
    paste("Filas largo:",nrow(long)),
    paste("Calendario:",estado_cal),
    "Los eventos meteorologicos se reservan para interpretacion/validacion.",
    "Festivos y puentes en blanco NO se tratan como dias ordinarios.",
    "La cuarentena posterior al apagon es provisional y se documenta en configuracion.",
    "Los datos de los archivos originales no se imputaron ni modificaron."
  ),file.path(OUT,"LEEME_resultados.txt"))
  
  cat("\n=== FASE 2 / PASO 1 FINALIZADO ===\n")
  print(variables)
  print(resumen)
  print(alertas)
  cat("\nProductos en: ",OUT,"\n",sep="")
  cat("NOTA: esta preparacion no sustituye la validacion de festivos/puentes ni la contabilidad hidraulica.\n")
