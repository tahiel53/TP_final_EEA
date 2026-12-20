# ¿El salto de la adolescencia es edad o cambio de informante? -------------------
# Hasta los 12 años responde un adulto; de 13 a 17, el propio adolescente. Se parte el grupo
# 10-17 en 10-12 (mismo informante que los más chicos) y 13-17, usando las predicciones
# fuera de muestra del cuaderno 13. Correr desde la raíz.
suppressMessages({library(data.table)})
source("R/funciones.R")
b <- readRDS("outputs/base_modelo.rds"); oof <- readRDS("outputs/oof_bloques.rds")
BL <- c("familiar", "socioeconómico", "conductual")
clave <- function(s) if (length(s)) paste(sort(s), collapse = "+") else "base"
medir <- function(D, w) {
  m <- colSums(D * w) / sum(w); v <- 100 * (m[["base"]] - m) / m[["nula"]]
  c(sapply(BL, function(bl) { o <- setdiff(BL, bl)
    con <- unlist(lapply(0:2, function(k) combn(o, k, simplify = FALSE)), recursive = FALSE)
    sum(sapply(con, function(s) factorial(length(s)) * factorial(2 - length(s)) / 6 * (v[[clave(c(s, bl))]] - v[[clave(s)]]))) }),
    total = v[[clave(BL)]]) }
B <- 1000
evalua <- function(g, edades) {
  o <- oof[[g]]; k <- b$datos[match(o$id, b$datos$id)]; i <- which(k$edad >= edades[1] & k$edad < edades[2])
  D <- cbind(apply(o$P, 2, function(p) devianza(k$exceso, p)), nula = devianza(k$exceso, o$nula))[i, ]
  R <- pesos_replicados(k, B = B)[i, ]
  list(est = medir(D, k$peso[i]), rep = apply(R, 2, function(w) medir(D, w)), n = length(i)) }
S <- list("6-9 (responde un adulto)" = evalua("6-9", c(6, 10)), "10-12 (responde un adulto)" = evalua("10-17", c(10, 13)),
          "13-17 (responde el adolescente)" = evalua("10-17", c(13, 18)))
res <- rbindlist(lapply(names(S), function(g) data.table(grupo = g, n = S[[g]]$n, medida = names(S[[g]]$est), valor = S[[g]]$est,
  li = apply(S[[g]]$rep, 1, quantile, .025), ls = apply(S[[g]]$rep, 1, quantile, .975))))
fwrite(res, "outputs/t18_informante.csv"); print(res, digits = 2)
for (p in list(c(2, 1), c(3, 2))) { a <- S[[p[1]]]; c0 <- S[[p[2]]]
  cat("\n", names(S)[p[1]], "menos", names(S)[p[2]], "\n")
  r <- a$rep - c0$rep
  print(data.table(medida = names(a$est), dif = a$est - c0$est, li = apply(r, 1, quantile, .025), ls = apply(r, 1, quantile, .975)), digits = 2) }
