# Tabla 1: prevalencia de exceso de peso y obesidad por grupo de edad y sexo (ENNyS 2) -------------
# Se corre desde notebooks/. Intervalos: bootstrap de Rao-Wu, 500 réplicas.
suppressMessages({source("../R/curado_completo.R"); library(data.table)})
d <- copy(curada)
d[, obesidad := as.integer(ifelse(edad < 5, z > 3, z > 2))]
W <- pesos_replicados(d, B = 500)
prev <- function(y, filas) { est <- weighted.mean(y[filas], d$peso[filas])
  r <- apply(W[filas, , drop = FALSE], 2, function(w) weighted.mean(y[filas], w[seq_along(w)]))
  c(est = 100 * est, li = 100 * quantile(r, .025), ls = 100 * quantile(r, .975)) }
res <- rbindlist(lapply(c("2-5", "6-9", "10-17", "Todos"), function(g) rbindlist(lapply(c("Total", "mujer", "varón"), function(s) {
  f <- which((g == "Todos" | d$grupo == g) & (s == "Total" | d$sexo == s)); e <- prev(d$exceso, f); o <- prev(d$obesidad, f)
  data.table(grupo = g, sexo = s, n = length(f), exceso = e[["est"]], exceso_li = e[["li.2.5%"]], exceso_ls = e[["ls.97.5%"]],
             obesidad = o[["est"]], obesidad_li = o[["li.2.5%"]], obesidad_ls = o[["ls.97.5%"]]) }))))
fwrite(res, "../outputs/t00_descriptivos.csv"); print(res, digits = 3)
