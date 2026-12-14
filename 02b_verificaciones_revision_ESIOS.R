# =============================================================================
# PROYECTO ESIOS | 02b. VERIFICACIONES SOLICITADAS EN LA REVISIÓN (2-dic-2026)
# =============================================================================
# Para qué: contrastar con el código tres cuestiones de la revisión de la
# metodología, SIN modificar el detector ni los umbrales de la fase 3:
#   (P2) monotonía de la tasa del detector conjunto respecto de λ' (la fusión de
#        episodios puede hacer que el número de alarmas baje al subir λ');
#   (P3) tiempo de confirmación en línea (prospectivo) frente al inicio
#        retrospectivo de cada episodio;
#   (P5) distribución empírica (bootstrap sincronizado) del número de episodios
#        en ventanas de la misma longitud que cada periodo, como complemento de
#        la prueba exacta de Poisson.
# Entrada: 02_objetos_para_validacion.rds de la fase 3 (mismas réplicas: se
# reproduce la calibración con la misma semilla y se comprueba λ').
# =============================================================================
suppressPackageStartupMessages(library(data.table))

ruta_obj <- 'resultados_02_fase3/02_objetos_para_validacion.rds'
salida <- 'resultados_02b_verificaciones'
dir.create(salida, showWarnings = FALSE)
guardar <- function(x, nombre) fwrite(x, file.path(salida, nombre), bom = TRUE)
registro <- character()
nota <- function(...) { m <- paste0(...); cat(m, '\n'); registro <<- c(registro, m) }

O <- readRDS(ruta_obj)
C <- O$C
# Para qué: las funciones del detector leen C, E_obs, Nd y filas_por_dia.
E_obs <- O$E_obs; Nd <- O$Nd; filas_por_dia <- O$filas_por_dia
rejilla <- O$rejilla; t_h <- O$t_h; fechas_h <- O$fechas_h
source(file.path('R', '02_funciones_episodios_ESIOS.R'), encoding = 'UTF-8')
lam <- C$lambda_nominal
lp_fase3 <- O$cal[lambda_nominal == lam, lambda_prima]

# -----------------------------------------------------------------------------
# 0. Reproducir las réplicas de la fase 3 (misma semilla y mismo orden)
# -----------------------------------------------------------------------------
# Para qué: trabajar con exactamente las mismas réplicas nulas que la fase 3.
set.seed(C$semilla)
L <- C$bloque_dias_principal
nulo1 <- simular(C$B_tasas, L, rejilla)
colas <- tasa_cola(nulo1, C$B_tasas)
nulo2 <- asignar_r(simular(C$B_conjunto, L, rejilla), colas)
anios2 <- C$B_conjunto * C$dias_replica / 365
nota('Colas reproducidas idénticas a la fase 3: ',
     isTRUE(all.equal(colas[order(conf, S)], O$colas[order(conf, S)], check.attributes = FALSE)))

# Para qué: número de alarmas del detector conjunto (unión + fusión) por réplica.
alarmas_por_rep <- function(lp, x = nulo2) {
  y <- x[r <= lp][order(rep, ini)]
  if (!nrow(y)) return(data.table(rep = integer(), n = integer()))
  y[, .(n = sum(ini > shift(cummax(as.numeric(fin)), fill = -Inf) + C$fusion_hueco_h + 1L)), by = rep]
}
tasa <- function(lp) { a <- alarmas_por_rep(lp); if (!nrow(a)) 0 else sum(a$n) / anios2 }

# -----------------------------------------------------------------------------
# P2. Monotonía de la tasa respecto de λ'
# -----------------------------------------------------------------------------
# Para qué: evaluar la tasa en TODOS los candidatos (no solo los de la búsqueda
# binaria) y comprobar si hay tramos donde baja al subir λ'.
cand <- sort(unique(c(nulo2$r[nulo2$r <= 10 * max(c(lam, C$lambda_sensibilidad))], 0)))
curva <- data.table(lambda_prima = cand, tasa = vapply(cand, tasa, numeric(1)))
curva[, baja := tasa < shift(tasa, fill = -Inf)]
nota('P2. Candidatos evaluados: ', nrow(curva), '; descensos de la tasa al subir λ\': ',
     sum(curva$baja), '; descenso máximo: ',
     round(max(c(0, shift(curva$tasa)[curva$baja] - curva$tasa[curva$baja])), 4), ' alarmas/año')
umbral_regla <- function(l) {
  # Para qué: dos definiciones del umbral.
  #  (a) supremo: mayor λ' con tasa(λ') <= λ (lo que busca la fase 3);
  #  (b) conservador: mayor λ' tal que tasa(x) <= λ para TODO x <= λ'
  #      (se detiene en el primer cruce; no depende de la monotonía).
  sup <- curva[tasa <= l, max(lambda_prima)]
  primer_cruce <- curva[tasa > l, min(c(Inf, lambda_prima))]
  cons <- curva[lambda_prima < primer_cruce, max(lambda_prima)]
  data.table(lambda_nominal = l, lambda_prima_fase3 = O$cal[lambda_nominal == l, lambda_prima],
             lambda_prima_supremo = sup, lambda_prima_conservador = cons,
             tasa_supremo = tasa(sup), tasa_conservador = tasa(cons))
}
P2 <- rbindlist(lapply(c(lam, C$lambda_sensibilidad), umbral_regla))
P2[, coinciden := abs(lambda_prima_fase3 - lambda_prima_supremo) < 1e-9 &
                  abs(lambda_prima_fase3 - lambda_prima_conservador) < 1e-9]
print(P2); guardar(P2, '02b_P2_umbral_monotonia.csv'); guardar(curva, '02b_P2_curva_tasa_lambda.csv')

# -----------------------------------------------------------------------------
# P5. Distribución bootstrap del número de episodios por periodo
# -----------------------------------------------------------------------------
# Para qué: la prueba de Poisson supone conteos sin sobredispersión. Aquí se
# cuenta, en cada réplica nula, el número de alarmas en los primeros n días
# (n = longitud de cada periodo) con el λ' de la fase 3, y se obtiene la media,
# el índice de dispersión, el intervalo central del 95 % y el p-valor empírico
# P(N >= observado). Las réplicas son nulas: conservan la dependencia de 2024.
set.seed(C$semilla + 5L)
B5 <- C$B_conjunto
horas_dia <- vapply(filas_por_dia, length, integer(1))
rep_eps <- vector('list', B5); rep_dias <- vector('list', B5)
for (b in seq_len(B5)) {
  # Para qué: réplica explícita para conocer a qué día pertenece cada hora.
  n_bloques <- ceiling(C$dias_replica / L)
  inicios <- sample.int(Nd, n_bloques, replace = TRUE)
  dias <- as.vector(t(outer(inicios, 0:(L - 1L), function(a, d) ((a - 1L + d) %% Nd) + 1L)))[seq_len(C$dias_replica)]
  filas <- unlist(filas_por_dia[dias], use.names = FALSE)
  e <- asignar_r(episodios_todas(E_obs[filas, , drop = FALSE], rejilla), colas)
  u <- union_alarmas(e, lp_fase3)
  fin_dia <- cumsum(horas_dia[dias])                       # última hora de cada día
  u[, dia_ini := findInterval(ini - 1L, fin_dia) + 1L]
  rep_eps[[b]] <- u[, .(rep = b, dia_ini)]
}
REP <- rbindlist(rep_eps)
obs <- fread('resultados_02_fase3/02_4_evaluacion_tasa_empirica.csv')[detector == 'colectivo']
P5 <- rbindlist(lapply(seq_len(nrow(obs)), function(i) {
  n <- obs$dias[i]
  N <- REP[dia_ini <= n, .N, by = rep][data.table(rep = seq_len(B5)), on = 'rep'][is.na(N), N := 0L]$N
  data.table(periodo = obs$periodo[i], dias = n, observados = obs$episodios[i],
             esperados_nominal = obs$esperados_nominal[i],
             media_bootstrap = round(mean(N), 2), varianza_bootstrap = round(var(N), 2),
             indice_dispersion = round(var(N) / mean(N), 2),
             IC95_bootstrap = sprintf('%d–%d', as.integer(quantile(N, 0.025, type = 1)),
                                      as.integer(quantile(N, 0.975, type = 1))),
             p_empirico_mayor_igual = round(mean(N >= obs$episodios[i]), 3),
             p_poisson = obs$p_valor_poisson[i])
}))
print(P5); guardar(P5, '02b_P5_conteos_bootstrap_por_periodo.csv')

# -----------------------------------------------------------------------------
# P3. Confirmación en línea (prospectiva) de cada episodio observado
# -----------------------------------------------------------------------------
# Para qué: el detector de la fase 3 es retrospectivo: la persistencia y la masa
# S se evalúan con el tramo completo, de modo que el episodio "empieza" en su
# primera hora. En línea, a la hora τ solo se conocen los datos hasta τ. Se
# recalcula el detector con los datos truncados en τ (misma rejilla, mismas
# colas y mismo λ') y se busca la primera τ en que alguna configuración emite
# una alarma que solapa el episodio. Retraso de confirmación = τ − inicio.
EP <- copy(O$EP)
mira <- 24L * 14L   # horas previas incluidas (para no cortar tramos en curso)
confirmar <- function(ini, fin) {
  a <- max(1L, ini - mira)
  for (tau in ini:fin) {
    e <- episodios_todas(E_obs[a:tau, , drop = FALSE], rejilla)
    if (!nrow(e)) next
    e <- asignar_r(e, colas)[r <= lp_fase3]
    e[, `:=`(ini_abs = ini + a - 1L, fin_abs = fin + a - 1L)]
    if (nrow(e[fin_abs >= ini])) return(tau)
  }
  NA_integer_
}
EP[, tau := mapply(confirmar, ini, fin)]
EP[, `:=`(retraso_confirmacion_h = tau - ini,
          confirmacion_local = format(t_h[tau], '%Y-%m-%d %H:%M', tz = C$zona_local))]
P3 <- EP[, .(periodo, inicio_local, fin_local, duracion_h, K_max, tasa_nula_cola,
             confirmacion_local, retraso_confirmacion_h)]
print(P3); guardar(P3, '02b_P3_confirmacion_en_linea.csv')
nota('P3. Retraso de confirmación en línea (h): mediana ', median(P3$retraso_confirmacion_h, na.rm = TRUE),
     '; p90 ', quantile(P3$retraso_confirmacion_h, 0.9, na.rm = TRUE),
     '; máximo ', max(P3$retraso_confirmacion_h, na.rm = TRUE),
     '; no confirmados antes del final: ', sum(is.na(EP$tau)))
writeLines(registro, file.path(salida, '02b_registro.txt'))
writeLines(capture.output(sessionInfo()), file.path(salida, '02b_sesion_R.txt'))
