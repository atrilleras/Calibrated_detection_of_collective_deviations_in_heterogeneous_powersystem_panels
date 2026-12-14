# =============================================================================
# PROYECTO ESIOS | FUNCIONES COMUNES DE EPISODIOS (fase 3 y validación)
# =============================================================================
# Se carga con source('02_funciones_episodios_ESIOS.R') después de definir C
# (configuración de la fase 3). Las funciones replica() y simular() usan además
# los objetos Nd, filas_por_dia y E_obs del script que las llama.
# Para qué: que la fase 3 y la validación usen exactamente el mismo detector.
# =============================================================================
activa_persistente <- function(x, m) {
  # Para qué: una hora cuenta solo si pertenece a un tramo de >= m horas
  # consecutivas con desviación del MISMO signo.
  if (m <= 1L) return(x != 0L)
  r <- rle(x)
  inverse.rle(list(lengths = r$lengths, values = r$values != 0L & r$lengths >= m))
}

activas <- function(E, m) {
  A <- vapply(seq_len(ncol(E)), function(j) activa_persistente(E[, j], m), logical(nrow(E)))
  if (is.null(dim(A))) A <- matrix(A, ncol = ncol(E))
  A
}

episodios <- function(K, k, g = C$fusion_hueco_h) {
  # Para qué: tramos con K_t >= k; huecos de <= g horas se fusionan.
  a <- K >= k
  if (!any(a)) return(data.table(ini = integer(), fin = integer(), D = integer(),
                                 S = numeric(), P = integer()))
  r <- rle(a)
  n <- length(r$lengths)
  hueco <- !r$values & r$lengths <= g & seq_len(n) > 1L & seq_len(n) < n
  r$values[hueco] <- TRUE
  a <- inverse.rle(r)
  r <- rle(a); fin <- cumsum(r$lengths); ini <- fin - r$lengths + 1L
  ini <- ini[r$values]; fin <- fin[r$values]
  cs <- c(0, cumsum(K))
  data.table(ini = ini, fin = fin, D = fin - ini + 1L, S = cs[fin + 1L] - cs[ini],
             P = as.integer(vapply(seq_along(ini), function(i) max(K[ini[i]:fin[i]]), numeric(1))))
}

episodios_todas <- function(E, rej) {
  # Para qué: episodios de todas las configuraciones sobre una misma matriz.
  out <- list()
  for (mm in unique(rej$m)) {
    A <- activas(E, mm); K <- rowSums(A)
    for (kk in rej[m == mm, k]) {
      e <- episodios(K, kk)
      if (nrow(e)) out[[length(out) + 1L]] <- e[, conf := sprintf('m%d_k%d', mm, kk)]
    }
  }
  rbindlist(out)
}

replica <- function(L) {
  # Para qué: índices de filas de una réplica de dias_replica días.
  n_bloques <- ceiling(C$dias_replica / L)
  inicios <- sample.int(Nd, n_bloques, replace = TRUE)
  dias <- as.vector(t(outer(inicios, 0:(L - 1L), function(a, b) ((a - 1L + b) %% Nd) + 1L)))
  unlist(filas_por_dia[dias[seq_len(C$dias_replica)]], use.names = FALSE)
}

simular <- function(B, L, rej) {
  # Para qué: episodios de todas las configuraciones en B réplicas nulas.
  rbindlist(lapply(seq_len(B), function(b) {
    e <- episodios_todas(E_obs[replica(L), , drop = FALSE], rej)
    if (nrow(e)) e[, rep := b]
    e
  }))
}

tasa_cola <- function(nulo, B) {
  # Para qué: r(s) = episodios nulos por año con S >= s, por configuración.
  anios <- B * C$dias_replica / 365
  nulo[, .N, by = .(conf, S)][order(conf, -S)][, .(S, r = cumsum(N) / anios), by = conf]
}

asignar_r <- function(eps, colas) {
  # Para qué: a cada episodio, su tasa nula de cola (con S >= S_obs).
  # Si S supera el máximo nulo, r = 0 (más extremo que todo lo simulado).
  if (!nrow(eps)) return(eps[, r := numeric()])
  out <- copy(eps)
  out[, r := NA_real_]
  for (cf in unique(out$conf)) {
    cc <- colas[conf == cf][order(S)]
    idx <- out$conf == cf
    if (!nrow(cc)) { out[idx, r := 0]; next }
    pos <- findInterval(out$S[idx], cc$S, left.open = TRUE) + 1L
    out[idx, r := fifelse(pos > nrow(cc), 0, cc$r[pmin(pos, nrow(cc))])]
  }
  out
}

union_alarmas <- function(eps, lam, g = C$fusion_hueco_h) {
  # Para qué: detector conjunto = unión de episodios con r <= lam en cualquier
  # configuración; los solapados o separados por <= g horas forman un episodio.
  e <- eps[r <= lam]
  if (!nrow(e)) return(data.table(ini = integer(), fin = integer(), r_min = numeric(),
                                  confs = character()))
  setorder(e, ini)
  e[, grupo := cumsum(ini > shift(cummax(as.numeric(fin)), fill = -Inf) + g + 1L)]
  e[, .(ini = min(ini), fin = max(fin), r_min = min(r),
        confs = paste(sort(unique(conf)), collapse = ',')), by = grupo][, grupo := NULL][]
}
