# ¿Cuánto depende la comparación con 2-5 años del corte de la OMS? ----------------
# Antes de los 60 meses el exceso es z > 2; desde los 60, z > 1. Acá se repite el grupo 2-5 con
# z > 1 (el mismo corte que los demás) y se vuelve a estimar el aporte de cada bloque.
# Correr desde notebooks/.
source("../R/curado_completo.R"); source("../R/modelado.R")
d <- curada
d25 <- d[grupo == "2-5"]
prev <- d[, .(z_mayor_1 = 100 * weighted.mean(z > 1, peso), usado = 100 * weighted.mean(exceso, peso)), grupo]
print(prev)
u <- unique(d[, .(estrato, upm)]); cat("estratos:", uniqueN(u$estrato), " con un solo conglomerado:", u[, .N, estrato][N == 1, .N], "\n")
MAPA <- list(familiar = c("madre y padre", "hogar", "primera infancia y salud"),
             socioeconómico = c("socioeconómico", "vivienda", "asistencia y compras"),
             conductual = c("alimentación", "actividad y sueño", "escuela"))
BL <- lapply(MAPA, function(f) unlist(FAMILIAS[f], use.names = FALSE))
S <- unlist(lapply(0:3, function(k) combn(names(BL), k, simplify = FALSE)), recursive = FALSE)
clave <- function(s) if (length(s)) paste(sort(s), collapse = "+") else "base"
k <- copy(d25); k[, `:=`(exceso = as.integer(z > 1), w = peso / mean(peso))]; f <- pliegues(k, 10)
P <- sapply(S, function(s) {
  x <- as.data.frame(k)[, c(FAMILIAS[["demografía"]], unlist(BL[s]))]
  x <- x[, sapply(x, function(z) uniqueN(z[!is.na(z)]) > 1), drop = FALSE]
  cruzar(x, k$exceso, k$w, f)[, "promedio"] })
colnames(P) <- sapply(S, clave)
nula <- sapply(1:10, function(i) weighted.mean(k$exceso[f != i], k$w[f != i]))[f]
D <- cbind(apply(P, 2, function(p) devianza(k$exceso, p)), nula = devianza(k$exceso, nula))
medir <- function(w) { m <- colSums(D * w) / sum(w); v <- 100 * (m[["base"]] - m) / m[["nula"]]
  c(sapply(names(BL), function(b) { o <- setdiff(names(BL), b)
    con <- unlist(lapply(0:2, function(j) combn(o, j, simplify = FALSE)), recursive = FALSE)
    sum(sapply(con, function(s) factorial(length(s)) * factorial(2 - length(s)) / 6 * (v[[clave(c(s, b))]] - v[[clave(s)]]))) }),
    total = v[[clave(names(BL))]]) }
est <- medir(k$peso); R <- apply(pesos_replicados(k, B = 1000), 2, medir)
res <- data.table(medida = names(est), valor = est, li = apply(R, 1, quantile, .025), ls = apply(R, 1, quantile, .975))
fwrite(res, "../outputs/t19_corte.csv"); fwrite(prev, "../outputs/t19_prevalencia_z1.csv"); print(res, digits = 3)
