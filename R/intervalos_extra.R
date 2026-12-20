# Intervalos que faltaban en las figuras de la presentación ------------------------
# Correr desde notebooks/ (usa curado_completo.R y los datos crudos). Escribe en outputs/:
#   t20_cuantiles_ic.csv      bandas del 95 % de las curvas de percentiles (regresión cuantílica)
#   t20_calibracion_ic.csv    calibración por decil con IC 95 %
#   t20_decision_ic.csv       curva de decisión con IC 95 %
#   t20_uca_ic.csv            ENNyS 2 vs EDSA-UCA: porcentajes con IC, diferencia y p (Holm)
#   t20_sesgo_emse_ic.csv     razón de chances bruta de EMSE (declarada y corregida) con IC
# En ENNyS 2 y EMSE: bootstrap de Rao-Wu (pesos_replicados, 200 réplicas).
# En la UCA: bootstrap de hogares dentro de cada localidad (la base pública no trae conglomerados).
suppressMessages({library(data.table); library(quantreg); library(splines); library(haven)})
source("../R/curado_completo.R"); source("../R/modelado.R"); source("../R/unificada.R")
B <- 200

# 1. Modelo de ENNyS 2: percentiles, calibración y decisión --------------------------
base <- readRDS("../outputs/base_modelo.rds"); d <- base$datos; oof <- readRDS("../outputs/oof_modelo.rds")
W <- pesos_replicados(d, B = B)
q <- function(x) list(li = quantile(x, .025, names = FALSE), ls = quantile(x, .975, names = FALSE))

nueva <- data.frame(edad = seq(2.1, 17.9, .1)); taus <- c(.1, .5, .9)
cur <- rbindlist(lapply(taus, function(t) {
  ajusta <- function(w) predict(suppressWarnings(rq(z ~ bs(edad, df = 6), tau = t, data = d, weights = w / mean(w), method = "fn")), nueva)
  est <- ajusta(d$peso); R <- sapply(seq_len(B), function(b) ajusta(W[, b]))
  data.table(tau = t, edad = nueva$edad, z = est, li = apply(R, 1, quantile, .025), ls = apply(R, 1, quantile, .975)) }))
fwrite(cur, "../outputs/t20_cuantiles_ic.csv")

ESC <- names(oof)
cal <- rbindlist(lapply(ESC, function(e) {
  p <- oof[[e]][, "promedio"]; dec <- cut(rank(p), 10, labels = FALSE)
  rbindlist(lapply(1:10, function(k) { i <- dec == k
    obs_b <- apply(W[i, , drop = FALSE], 2, function(w) weighted.mean(d$exceso[i], w))
    c(list(esc = e, decil = k, pred = weighted.mean(p[i], d$peso[i]), obs = weighted.mean(d$exceso[i], d$peso[i])), q(obs_b)) })) }))
fwrite(cal, "../outputs/t20_calibracion_ic.csv")

um <- seq(.1, .7, .01)
neto <- function(p, t, w) { s <- p >= t; (sum(w[s & d$exceso == 1]) - sum(w[s & d$exceso == 0]) * t / (1 - t)) / sum(w) }
dec <- rbindlist(lapply(c(ESC, "Todos"), function(e) {
  p <- if (e == "Todos") rep(1, nrow(d)) else oof[[e]][, "promedio"]
  rbindlist(lapply(um, function(t) { r <- apply(W, 2, function(w) neto(p, t, w)); c(list(e = e, um = t, b = neto(p, t, d$peso)), q(r)) })) }))
fwrite(dec, "../outputs/t20_decision_ic.csv")

# 2. ENNyS 2 frente a EDSA-UCA (mismas definiciones que el cuaderno 07) -------------
u <- as.data.table(read_sav("../data/raw/uca/x/Indicadores_Encuesta_Infancia_2017-2023.sav"))
txt <- function(v) as.character(as_factor(u[[v]]))
deficit <- function(v) { t <- txt(v); fifelse(grepl("^Con|^S[ií]$|^Recibe|Pobre|Indigent|Sin cobertura|^No tiene", t), 1,
                                             fifelse(grepl("^Sin |^No$|^No recibe|No pobre|No indigent|^Tiene|^Con cobertura", t), 0, NA_real_)) }
ud <- data.table(anio = 2001 + as.integer(substr(as.character(u$ENCUESTA), 1, 2)), hogar = paste(u$ENCUESTA, u$ID), localidad = txt("LOCALIDAD"),
  edad = as.numeric(u$EDAD), peso = as.numeric(u$PON_TOT),
  sin_cobertura = deficit("def_coberturasalud"), hacinamiento = deficit("def_hacinamiento"), saneamiento = deficit("def_saneamiento"),
  pantalla = deficit("comp_sedentario"), sin_deporte = deficit("def_actfisica"), transferencia = deficit("transferencias_nc"))[edad %between% c(5, 17) & anio %in% 2018:2019]
crudo_m <- crudo[match(curada$id, crudo$id)]; sn <- curada$edad >= 5
es <- data.table(sin_cobertura = as.numeric(curada$Cobertura_salud == "Solo pública"), hacinamiento = as.numeric(curada$hacinamiento >= 3),
  saneamiento = as.numeric(!(grepl("cloaca", crudo_m$SD_3_7) & grepl("dentro de la vivienda", crudo_m$SD_3_4) & grepl("^Inodoro con", crudo_m$SD_3_6))),
  pantalla = as.numeric(curada$horas_sedentarias >= 2), sin_deporte = as.numeric(curada$actividad_4_13 == 0),
  transferencia = as.numeric(grepl("^Recibe", curada$SD_MIEMBRO_SORTEADO_SD_25)))[sn]
WE <- pesos_replicados(curada[sn], B = B)
set.seed(2026)
hog <- unique(ud[, .(hogar, localidad)]); por_loc <- split(hog$hogar, hog$localidad)
WU <- sapply(seq_len(B), function(b) { m <- setNames(unlist(lapply(por_loc, function(h) as.numeric(table(factor(sample(h, length(h), TRUE), h)))), use.names = FALSE),
                                                unlist(por_loc, use.names = FALSE))
  ud$peso * m[ud$hogar] }); stopifnot(!anyNA(WU))
comunes <- c("sin_cobertura", "hacinamiento", "saneamiento", "pantalla", "sin_deporte", "transferencia")
pm <- function(y, w) { ok <- !is.na(y); 100 * sum(w[ok] * y[ok]) / sum(w[ok]) }
uc <- rbindlist(lapply(comunes, function(v) {
  e <- pm(es[[v]], curada$peso[sn]); a <- pm(ud[[v]], ud$peso)
  re <- apply(WE, 2, function(w) pm(es[[v]], w)); ra <- apply(WU, 2, function(w) pm(ud[[v]], w))
  dif <- a - e; ee <- sqrt(var(re) + var(ra))
  data.table(indicador = v, ennys = e, ennys_li = quantile(re, .025), ennys_ls = quantile(re, .975),
             uca = a, uca_li = quantile(ra, .025), uca_ls = quantile(ra, .975),
             dif = dif, dif_li = dif - 1.96 * ee, dif_ls = dif + 1.96 * ee, p = 2 * pnorm(-abs(dif / ee))) }))
uc[, p_holm := p.adjust(p, "holm")]
fwrite(uc, "../outputs/t20_uca_ic.csv"); print(uc, digits = 3)

# 3. EMSE: razón de chances bruta, declarada y corregida, con IC ----------------------
A <- unificar(curada)[edad >= 13]; kE <- A[fuente == "EMSE 2018"]
WM <- pesos_replicados(kE, B = B)
cl <- fread("../outputs/t15_calibracion.csv"); se97 <- cl[abs(especificidad - .97) < 1e-9, sensibilidad]
bruta <- function(v, w) { ok <- !is.na(kE[[v]]); x <- kE[[v]][ok]; y <- kE$exceso[ok]; ww <- w[ok]; c(p1 = sum(ww * y * (x == 1)) / sum(ww * (x == 1)), p0 = sum(ww * y * (x == 0)) / sum(ww * (x == 0))) }
odds <- function(p) (p[["p1"]] / (1 - p[["p1"]])) / (p[["p0"]] / (1 - p[["p0"]]))
corrige <- function(p, se, sp) { t <- pmin(pmax((p - (1 - sp)) / (se + sp - 1), 1e-4), 1 - 1e-4); (t[["p1"]] / (1 - t[["p1"]])) / (t[["p0"]] / (1 - t[["p0"]])) }
se <- rbindlist(lapply(unlist(HARMONIZADAS), function(v) {
  p <- bruta(v, kE$peso); R <- apply(WM, 2, function(w) bruta(v, w))
  ob <- apply(R, 2, function(x) odds(as.list(x))); co <- apply(R, 2, function(x) corrige(x, se97, .97))
  data.table(variable = v, or_obs = odds(p), obs_li = quantile(ob, .025), obs_ls = quantile(ob, .975),
             or_cor = corrige(p, se97, .97), cor_li = quantile(co, .025), cor_ls = quantile(co, .975)) }))
fwrite(se, "../outputs/t20_sesgo_emse_ic.csv"); print(se, digits = 3)
cat("intervalos listos\n")
