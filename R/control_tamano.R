# ¿La diferencia entre edades se debe a que hay más adolescentes? -------------
# Se achica 10-17 al tamaño de 6-9 (sorteando conglomerados enteros) y se
# repiten los ocho modelos. Correr desde notebooks/.
source("../R/curado_completo.R"); source("../R/modelado.R")
d <- curada
MAPA <- list(familiar = c("madre y padre", "hogar", "primera infancia y salud"),
             socioeconómico = c("socioeconómico", "vivienda", "asistencia y compras"),
             conductual = c("alimentación", "actividad y sueño", "escuela"))
BL <- lapply(MAPA, function(f) unlist(FAMILIAS[f], use.names = FALSE))
S <- unlist(lapply(0:3, function(k) combn(names(BL), k, simplify = FALSE)), recursive = FALSE)
clave <- function(s) if (length(s)) paste(sort(s), collapse = "+") else "base"
meta <- d[, sum(grupo == "6-9")]
# 30 sorteos (los 5 primeros son los de la versión anterior), repartidos entre los núcleos disponibles
NUCLEOS <- max(1, parallel::detectCores() - 3)
res <- rbindlist(parallel::mclapply(1:30, mc.cores = NUCLEOS, mc.preschedule = FALSE, FUN = function(r) {
  message(format(Sys.time(), "%H:%M"), " empieza el sorteo ", r)
  set.seed(100 + r)
  k <- d[grupo == "10-17"]; u <- sample(unique(k$upm))
  n <- k[, .N, upm][match(u, upm), cumsum(N)]
  k <- k[upm %in% u[seq_len(which.min(abs(n - meta)))]]
  k[, w := peso / mean(peso)]; f <- pliegues(k, 10)
  m <- sapply(S, function(s) {
    x <- as.data.frame(k)[, c(FAMILIAS[["demografía"]], unlist(BL[s]))]
    x <- x[, sapply(x, function(z) uniqueN(z[!is.na(z)]) > 1), drop = FALSE]
    weighted.mean(devianza(k$exceso, cruzar(x, k$exceso, k$w, f)[, "promedio"]), k$peso) })
  names(m) <- sapply(S, clave)
  nula <- sapply(1:10, function(i) weighted.mean(k$exceso[f != i], k$w[f != i]))[f]
  v <- 100 * (m[["base"]] - m) / weighted.mean(devianza(k$exceso, nula), k$peso)
  sh <- sapply(names(BL), function(b) {
    otros <- setdiff(names(BL), b)
    con <- unlist(lapply(0:2, function(j) combn(otros, j, simplify = FALSE)), recursive = FALSE)
    sum(sapply(con, function(s) factorial(length(s)) * factorial(2 - length(s)) / 6 * (v[[clave(c(s, b))]] - v[[clave(s)]]))) })
  message(format(Sys.time(), "%H:%M"), " termina el sorteo ", r)
  data.table(sorteo = r, n = nrow(k), bloque = c(names(BL), "total"), valor = c(sh, v[[clave(names(BL))]]))
}))
fwrite(res, "../outputs/t13_control_tamano.csv")
print(res[, .(n = round(mean(n)), media = mean(valor), min = min(valor), max = max(valor)), bloque])
