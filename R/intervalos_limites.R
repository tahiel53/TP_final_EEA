# Límites medios del intervalo conforme del z de IMC (mismo procedimiento que el cuaderno 06).
# Correr desde notebooks/: Rscript ../R/intervalos_limites.R
q <- knitr::purl("06_modelo_predictivo.qmd", output = tempfile(), documentation = 0, quiet = TRUE)
ex <- parse(q, encoding = "UTF-8")
for (e in ex) {                                   # datos, matriz(), boost() y escenarios
  if (grepl("^oof <-", deparse(e)[1])) break
  eval(e)
}
una <- function(s, vars) {
  X <- matriz(vars, FALSE)
  set.seed(s); u <- sample(unique(as.character(d$upm))); n <- length(u)
  parte <- ifelse(as.character(d$upm) %in% u[1:floor(n / 2)], "tr",
           ifelse(as.character(d$upm) %in% u[(floor(n / 2) + 1):floor(3 * n / 4)], "cal", "te"))
  tr <- parte == "tr"; bl <- pliegues(d, 10, semilla = s)
  lo <- predict(boost(X, d$z, tr, bl, "quantile", .05), X); hi <- predict(boost(X, d$z, tr, bl, "quantile", .95), X)
  ca <- parte == "cal"; te <- parte == "te"
  E <- pmax(lo[ca] - d$z[ca], d$z[ca] - hi[ca]); ne <- sum(d$w[ca])^2 / sum(d$w[ca]^2)
  Q <- cuantil_pond(E, d$w[ca], min(1, ceiling((ne + 1) * .9) / ne))
  data.table(lo = weighted.mean(lo[te] - Q, d$peso[te]), hi = weighted.mean(hi[te] + Q, d$peso[te]))
}
res <- rbindlist(lapply(escenarios, function(v) rbindlist(lapply(1:20, una, vars = v))), idcol = "escenario")
res <- res[, .(lo = mean(lo), hi = mean(hi)), by = escenario]
fwrite(res, "../outputs/t06_intervalos_limites.csv"); print(res); print(res$hi - res$lo)
