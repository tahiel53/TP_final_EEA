# Interacciones entre pares de variables (no entre bloques): GLM con efectos principales + producto.
# Se corre desde notebooks/:  Rscript ../R/interacciones_pares.R
# Prueba: Wald conjunto de los términos de interacción con la matriz de varianzas del bootstrap de Rao-Wu
# (referencia F, grados de libertad del diseño = conglomerados - estratos), Holm sobre las 4 pruebas.
# Chequeo predictivo: devianza fuera de muestra (10 pliegues por conglomerado) con y sin la interacción.
suppressMessages({ source("../R/curado_completo.R"); library(data.table) })
d <- as.data.table(curada); d$cob <- d$Cobertura_salud
d[, lning := log(ingreso_uc_imputado)]
B <- 300
rao_wu <- function(d, B, semilla = 2026) {            # misma lógica que pesos_replicados() de funciones.R
  set.seed(semilla); u <- unique(d[, .(estrato, upm)])
  por_estrato <- split(as.character(u$upm), u$estrato, drop = TRUE); idx <- as.character(d$upm)
  sapply(seq_len(B), function(b) {
    mult <- unlist(lapply(por_estrato, function(ids) { nh <- length(ids); if (nh < 2) return(setNames(1, ids))
      setNames(tabulate(sample.int(nh, nh - 1, replace = TRUE), nh) * nh / (nh - 1), ids) }), use.names = FALSE)
    names(mult) <- unlist(por_estrato, use.names = FALSE); d$peso * mult[idx] })
}
rw <- rao_wu(d, B)
dev <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -2 * (y * log(p) + (1 - y) * log(1 - p)) }
pliegues <- function(x, K = 10, semilla = 2026) { set.seed(semilla); u <- unique(x$upm)
  f <- setNames(sample(rep_len(1:K, length(u))), u); unname(f[as.character(x$upm)]) }

prueba <- function(nombre, vars, sin, con, term) {
  i <- which(complete.cases(d[, ..vars])); x <- d[i]
  for (v in intersect(vars, c("imc_madre", "imc_padre", "lning", "dias_desayuno", "horas_sedentarias", "edad")))
    x[[v]] <- as.numeric(scale(x[[v]]))                 # centradas y en desvíos estándar
  x$w <- x$peso / mean(x$peso); rwi <- rw[i, ]
  aj <- function(f, w) { x$.w <- w / mean(w); coef(suppressWarnings(glm(f, quasibinomial, x, weights = .w))) }
  f0 <- as.formula(sin); f1 <- as.formula(con)
  est <- aj(f1, x$peso); reps <- apply(rwi, 2, function(w) aj(f1, w))
  k <- grep(term, names(est)); V <- tcrossprod(reps[k, , drop = FALSE] - est[k]) / B
  ddf <- uniqueN(x$upm) - uniqueN(x$estrato); q <- length(k)
  W <- drop(est[k] %*% solve(V, est[k])); Fa <- W * (ddf - q + 1) / (ddf * q)
  p <- pf(Fa, q, ddf - q + 1, lower.tail = FALSE)
  # chequeo predictivo fuera de muestra
  pl <- pliegues(x); p0 <- p1 <- numeric(nrow(x))
  for (j in 1:10) { tr <- pl != j
    m0 <- suppressWarnings(glm(f0, quasibinomial, x[tr], weights = w)); m1 <- suppressWarnings(glm(f1, quasibinomial, x[tr], weights = w))
    p0[!tr] <- predict(m0, x[!tr], type = "response"); p1[!tr] <- predict(m1, x[!tr], type = "response") }
  nulo <- sum(x$w * dev(x$exceso, weighted.mean(x$exceso, x$w)))
  gan <- 100 * (sum(x$w * dev(x$exceso, p0)) - sum(x$w * dev(x$exceso, p1))) / nulo
  list(res = data.table(prueba = nombre, n = nrow(x), gl = q, F = Fa, p = p, delta_devianza_fuera_de_muestra = gan),
       coef = data.table(prueba = nombre, termino = names(est)[k], est = est[k],
         OR = exp(est[k]), OR_li = exp(apply(reps[k, , drop = FALSE], 1, quantile, .025)), OR_ls = exp(apply(reps[k, , drop = FALSE], 1, quantile, .975))))
}
adj <- "exceso ~ sexo + edad + region"
r <- list(
  prueba("IMC de la madre x IMC del padre", c("exceso","sexo","edad","region","imc_madre","imc_padre","peso","upm","estrato"),
    paste(adj, "+ imc_madre + imc_padre"), paste(adj, "+ imc_madre * imc_padre"), "imc_madre:imc_padre"),
  prueba("IMC de los padres x edad", c("exceso","sexo","edad","region","imc_madre","imc_padre","peso","upm","estrato"),
    paste(adj, "+ imc_madre + imc_padre"), paste(adj, "+ (imc_madre + imc_padre) * edad"), "edad:imc|imc.*:edad"),
  prueba("Ingreso x cobertura de salud", c("exceso","sexo","edad","region","lning","cob","peso","upm","estrato"),
    paste(adj, "+ lning + cob"), paste(adj, "+ lning * cob"), "lning:cob|cob.*:lning"),
  prueba("Sedentarismo x desayuno", c("exceso","sexo","edad","region","horas_sedentarias","dias_desayuno","peso","upm","estrato"),
    paste(adj, "+ horas_sedentarias + dias_desayuno"), paste(adj, "+ horas_sedentarias * dias_desayuno"), "horas_sedentarias:dias_desayuno"))
res <- rbindlist(lapply(r, `[[`, "res")); res[, p_holm := p.adjust(p, "holm")]
cf <- rbindlist(lapply(r, `[[`, "coef"))
dir.create("../outputs", showWarnings = FALSE)
fwrite(res, "../outputs/t21_interacciones_pares.csv"); fwrite(cf, "../outputs/t21_interacciones_coef.csv")
print(res, digits = 3); print(cf, digits = 3)
