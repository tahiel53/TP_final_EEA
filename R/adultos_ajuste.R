# Complemento de adultos (ENFR 2018): ¿el gradiente educativo resiste el ajuste? -----
# Correr desde notebooks/. Escribe outputs/t20_adultos_ajuste.csv.
# Diferencia ajustada de obesidad (puntos porcentuales) entre cada nivel educativo y "hasta primario",
# por sexo, en dos modelos logísticos ponderados (wf2p):
#   1. edad (spline) y región
#   2. además quintil de ingreso, cobertura de salud, actividad física, tabaco y horas sentado
# Misma muestra en los dos (casos completos). Error estándar con las 200 réplicas del INDEC.
# La interacción es la diferencia del gradiente (superior - primario) entre mujeres y varones.
suppressMessages({library(data.table); library(splines)})
a <- fread("../data/raw/enfr/enfr2018_usuario.txt",
           select = c("id", "bhch03", "bhch04", "nivel_instruccion", "region", "bima07", "bima10", "bima06", "bima09", "wf2p",
                      "quintil_uc", "cobertura_salud", "nivel_actividad_fisica", "consumo_tabaco_100", "biaf07_m"))
rep_cols <- paste0("wf2p_rep", 1:200)
r <- fread("../data/raw/enfr/enfr2018_replicas.txt", select = c("id", rep_cols))
a <- a[bima06 == 1 & bima09 == 1]
a[, `:=`(imc = bima10 / (bima07 / 100)^2, edad = bhch04,
         sexo = factor(fifelse(bhch03 == 1, "Varones", "Mujeres"), c("Varones", "Mujeres")),
         educ = factor(fcase(nivel_instruccion %in% c(1, 2, 3, 8), "Hasta primario", nivel_instruccion %in% 4:5, "Secundario",
                             nivel_instruccion %in% 6:7, "Superior"), c("Hasta primario", "Secundario", "Superior")),
         region = factor(region), quintil = factor(quintil_uc), cobertura = factor(cobertura_salud == 1),
         af = factor(nivel_actividad_fisica), tabaco = factor(consumo_tabaco_100),
         sentado = fifelse(is.na(biaf07_m) | biaf07_m > 1200, NA_real_, biaf07_m / 60))]
a <- a[!is.na(imc) & imc > 12 & imc < 70 & !is.na(educ) & wf2p > 0]
a <- na.omit(a, cols = c("quintil", "cobertura", "af", "tabaco", "sentado"))
R <- as.matrix(r[match(a$id, id), ..rep_cols]); stopifnot(!anyNA(R))
a[, ob := as.integer(imc >= 30)]
FORM <- list("Edad y región" = ob ~ educ + ns(edad, 4) + region,
             "+ ingreso, cobertura y hábitos" = ob ~ educ + ns(edad, 4) + region + quintil + cobertura + af + tabaco + ns(sentado, 3))

# probabilidades estandarizadas por nivel educativo (6 valores por modelo: 3 niveles x 2 sexos)
pred <- function(w, f) unlist(lapply(levels(a$sexo), function(s) {
  i <- a$sexo == s; k <- a[i]; k$w <- w[i] / mean(w[i])
  m <- suppressWarnings(glm(f, binomial, k, weights = w))
  sapply(levels(a$educ), function(e) { z <- copy(k); z$educ <- factor(e, levels(a$educ)); 100 * weighted.mean(predict(m, z, type = "response"), k$w) }) }), use.names = FALSE)

res <- rbindlist(lapply(names(FORM), function(nm) {
  est <- pred(a$wf2p, FORM[[nm]]); reps <- apply(R, 2, pred, f = FORM[[nm]])
  ee <- function(v, vr) sqrt(mean((vr - v)^2))              # varianza alrededor de la estimación (INDEC)
  dif <- rbindlist(lapply(1:2, function(s) rbindlist(lapply(2:3, function(j) { i <- 3 * (s - 1) + j; i0 <- 3 * (s - 1) + 1
    v <- est[i] - est[i0]; e <- ee(v, reps[i, ] - reps[i0, ])
    data.table(sexo = levels(a$sexo)[s], educ = levels(a$educ)[j], dif = v, li = v - 1.96 * e, ls = v + 1.96 * e) }))))
  it <- (est[6] - est[4]) - (est[3] - est[1]); ie <- ee(it, (reps[6, ] - reps[4, ]) - (reps[3, ] - reps[1, ]))
  dif[, `:=`(modelo = nm, interaccion = it, interaccion_li = it - 1.96 * ie, interaccion_ls = it + 1.96 * ie,
             p_interaccion = 2 * pnorm(-abs(it / ie)), n = nrow(a))] }))
fwrite(res, "../outputs/t20_adultos_ajuste.csv"); print(res, digits = 3)
