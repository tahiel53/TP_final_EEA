# Figuras finales ---------------------------------------------------------------
# Un solo estilo para todas. Paleta validada: azul, naranja, aguamarina para
# categorías; rampa de azules para la edad (es ordinal). Correr desde la raíz.
suppressMessages({library(data.table); library(ggplot2)})
options(OutDec = ",")
source("R/funciones.R")
L <- function(f) fread(file.path("outputs", f), encoding = "UTF-8")
K <- 0.85
estilo <- estilo_base(18)
ajusta_texto <- function(s, n) if (is.null(s) || length(s) == 0 || is.na(s)) s else paste(strwrap(s, n), collapse = "\n")
guardar <- function(nombre, g, w = 12, h = 6.2) {
  g <- g + labs(title = NULL, subtitle = NULL, caption = NULL)
  if (inherits(g, "ggplot") && !inherits(g, "patchwork")) {
    n <- round(w * K * 10.5); g$labels$caption <- ajusta_texto(g$labels$caption, n); g$labels$subtitle <- ajusta_texto(g$labels$subtitle, n)
    if (!identical(g$theme$legend.position, "inside")) g <- g + theme(legend.justification = "left", legend.box.just = "left", legend.title.position = "top") }
  ggsave(file.path("outputs", nombre), g, width = w * K, height = h * K, dpi = 200, device = ragg::agg_png, bg = "white") }
envuelve <- function(g, n = 30) { s <- g$scales$get_scales("colour"); if (!is.null(s)) s$labels <- scales::label_wrap(n); g }
ROTULO <- c(familiar = "Familiares", socioeconómico = "Socioeconómicos", conductual = "Conductuales")
coma <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")
FUENTE <- "ENNyS 2 (2018-2019)."

# 1. Aporte de cada bloque por edad ---------------------------------------------
if (file.exists("outputs/t13_bloques.csv")) {
  b <- L("t13_bloques.csv"); tit <- readLines("outputs/titulos.txt", encoding = "UTF-8")
  n <- b[region == "País" & medida %in% names(BLOQUE)]
  # posición vertical explícita para que punto, barra y número queden juntos
  n[, `:=`(grupo = factor(grupo, names(EDAD)), y = 4 - match(medida, names(BLOQUE)))]
  n[, y := y + .24 * (2 - as.integer(grupo))]
  g <- ggplot(n, aes(valor, y, colour = grupo)) + geom_vline(xintercept = 0, colour = GRIS, linewidth = .5) +
    geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1.1) + geom_point(size = 3.8) +
    geom_text(aes(x = ls, label = coma(valor)), hjust = -.3, size = 5.4, colour = TINTA, show.legend = FALSE) +
    scale_colour_manual(values = EDAD, name = "Edad (años)") + scale_x_continuous(expand = expansion(mult = c(.03, .1))) +
    scale_y_continuous(breaks = 3:1, labels = unname(ROTULO)) +
    labs(title = tit[1], subtitle = "Aporte de cada bloque (Shapley): puntos de devianza explicada sobre sexo, edad y región, fuera de muestra",
         x = NULL, y = NULL, caption = paste("Barras: intervalo del 95 %. Un valor negativo significa que el bloque solo agrega ruido.", FUENTE)) + estilo +
    theme(panel.grid.major.y = element_blank(), panel.grid.minor.y = element_blank(), axis.text.y = element_text(colour = TINTA, size = 14))
  guardar("h2_aporte_edad.png", g)

  # 2. Territorio: región por bloque y edad
  t <- b[medida %in% names(BLOQUE)]
  orden <- c("País", "Centro", "Cuyo", "GBA", "NEA", "NOA", "Patagonia")
  t[, `:=`(region = factor(region, rev(orden)), bloque = factor(ROTULO[medida], ROTULO), grupo = factor(paste(grupo, "años"), paste(names(EDAD), "años")))]
  g <- ggplot(t, aes(bloque, region, fill = pmax(valor, 0))) + geom_tile(colour = "white", linewidth = 1.5) +
    geom_text(aes(label = paste0(coma(valor), ifelse(li > 0, "*", "")), colour = valor > .55 * max(t$valor)), size = 4.2) +
    geom_hline(yintercept = 6.5, colour = TINTA, linewidth = .8) + facet_wrap(~grupo) +
    scale_fill_gradient(low = "#eef5fd", high = "#0d366b", guide = "none") + scale_colour_manual(values = c(`FALSE` = TINTA, `TRUE` = "white"), guide = "none") +
    scale_x_discrete(labels = c("Familia", "Socio-\neconómico", "Conducta"), position = "top") +
    labs(title = tit[2], subtitle = "Aporte de cada bloque (puntos de devianza explicada) por región y grupo de edad", x = NULL, y = NULL,
         caption = paste("* el intervalo del 95 % no incluye el cero. Cada casillero regional tiene pocos cientos de chicos: leer el patrón, no el decimal.", FUENTE)) +
    estilo + theme(panel.grid = element_blank(), axis.text = element_text(colour = TINTA))
  guardar("h2_territorio.png", g, h = 6.4)

  # 3. Solo contra único
  s <- b[region == "País" & grepl("^(solo|unico)_", medida)]
  s[, `:=`(tipo = sub("_.*", "", medida), bl = sub("^[a-z]+_", "", medida))]
  s <- dcast(s, grupo + bl ~ tipo, value.var = c("valor", "li", "ls"))
  s[, `:=`(bloque = factor(ROTULO[bl], ROTULO), grupo = factor(grupo, rev(names(EDAD))))]
  # cada medida con su IC 95 %, una arriba de la otra
  g <- ggplot(s, aes(y = as.integer(grupo))) + bandas(3) + geom_vline(xintercept = 0, colour = GRIS, linewidth = .5) +
    geom_linerange(aes(xmin = li_solo, xmax = ls_solo, y = as.integer(grupo) + .15), colour = "#257de0", linewidth = 1) +
    geom_linerange(aes(xmin = li_unico, xmax = ls_unico, y = as.integer(grupo) - .15), colour = "#0d366b", linewidth = 1) +
    geom_point(aes(x = valor_solo, y = as.integer(grupo) + .15, shape = "Solo ese bloque (sin los otros)"), size = 4.2, fill = "white", colour = "#257de0", stroke = 1.6) +
    geom_point(aes(x = valor_unico, y = as.integer(grupo) - .15, shape = "Lo que agrega a los otros dos"), size = 4.6, colour = "#0d366b") +
    scale_y_continuous(breaks = 1:3, labels = levels(s$grupo)) +
    scale_shape_manual(values = c("Solo ese bloque (sin los otros)" = 21, "Lo que agrega a los otros dos" = 16), name = NULL) + facet_wrap(~bloque) +
    labs(title = tit[3], subtitle = "Puntos de devianza explicada: cada bloque por separado, y lo que se pierde al quitarlo del modelo completo",
         x = NULL, y = "Edad (años)", caption = paste("La distancia entre los dos puntos es información que también está en los otros bloques.", FUENTE)) + estilo
  guardar("h2_solo_unico.png", g, h = 4.8)
}

# 4. Cuánto cambia la probabilidad ----------------------------------------------
if (file.exists("outputs/t14_factores.csv")) {
  f <- L("t14_factores.csv")
  corto <- c("Madre con obesidad (vs. peso normal)", "Padre con obesidad (vs. peso normal)", "Ingreso más bajo (vs. más alto)",
             "Sin secundario completo (vs. con)", "Solo cobertura pública (vs. obra social)", "4 h o más sedentarias (vs. menos de 2)",
             "Desayuna 0 a 3 días (vs. todos)", "Bebidas azucaradas a diario (vs. casi nunca)")
  f[, `:=`(que = factor(corto[match(etiqueta, unique(etiqueta))], rev(corto)), grupo = factor(grupo, names(EDAD)),
           bl = factor(ROTULO[bloque], ROTULO))]
  g <- ggplot(f, aes(dif, que, colour = grupo)) + geom_vline(xintercept = 0, colour = TINTA, linewidth = .5) +
    geom_linerange(aes(xmin = li, xmax = ls), position = position_dodge(width = -.7), linewidth = .9) +
    geom_point(position = position_dodge(width = -.7), size = 3) +
    facet_grid(bl ~ ., scales = "free_y", space = "free_y", switch = "y") + scale_colour_manual(values = EDAD, name = "Edad (años)") +
    labs(title = "La obesidad de la madre pesa mucho más a partir de los 6 años",
         subtitle = "Diferencia ajustada en la probabilidad de exceso de peso, en puntos porcentuales", x = NULL, y = NULL,
         caption = paste("Asociaciones, no efectos. Que las bebidas azucaradas den negativo sugiere causalidad inversa. Barras: intervalo del 95 %.", FUENTE)) +
    estilo + theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, vjust = 1, hjust = 0),
                   panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA), panel.spacing = unit(1.1, "lines"))
  guardar("h2_factores.png", g, h = 7.4)
}

# 5. Desempeño del modelo completo ----------------------------------------------
base <- readRDS("outputs/base_modelo.rds"); d <- base$datos; oof <- readRDS("outputs/oof_modelo.rds")
ESC <- c("Sexo y edad" = "#86b6ef", "Cuestionario sin padres" = "#2a78d6", "Cuestionario con padres" = "#0d366b")
NOM <- c("Sexo y edad", "Cuestionario sin peso ni talla de los padres", "Cuestionario completo")
roc <- rbindlist(lapply(seq_along(ESC), function(i) { p <- oof[[names(ESC)[i]]][, "promedio"]; o <- order(-p); y <- d$exceso[o]; w <- d$peso[o]
  data.table(esc = names(ESC)[i], fp = c(0, cumsum(w * (1 - y)) / sum(w * (1 - y))), vp = c(0, cumsum(w * y) / sum(w * y)),
             auc = auc_pond(d$exceso, p, d$peso)) }))
rot <- unique(roc[, .(esc, auc)]); lab <- setNames(paste0(NOM[match(rot$esc, names(ESC))], "  (AUC ", coma(rot$auc, 2), ")"), rot$esc)
g <- ggplot(roc, aes(fp, vp, colour = esc)) + geom_abline(linetype = 2, colour = GRIS) + geom_path(linewidth = 1.2) + coord_equal() +
  scale_colour_manual(values = ESC, labels = vapply(lab, function(s) paste(strwrap(s, 30), collapse = "\n"), ""), name = NULL, breaks = names(ESC)) +
  scale_x_continuous(labels = function(x) paste0(100 * x, " %")) + scale_y_continuous(labels = function(x) paste0(100 * x, " %")) +
  labs(title = "El salto lo da conocer a la madre y al padre", x = "Sin exceso marcados como de riesgo", y = "Con exceso detectados",
       caption = paste("Predicciones fuera de muestra.", FUENTE)) + estilo + theme(legend.position = "bottom", legend.direction = "vertical")
guardar("h2_roc.png", g + theme(legend.text = element_text(size = 12)), w = 8, h = 7.6)

cal <- rbindlist(lapply(names(ESC)[2:3], function(e) { p <- oof[[e]][, "promedio"]
  k <- data.table(p = p, y = d$exceso, w = d$peso, q = cut(rank(p), 10, labels = FALSE))
  k[, .(pred = weighted.mean(p, w), obs = weighted.mean(y, w)), q][, esc := e] }))
g <- ggplot(cal, aes(pred, obs, colour = esc)) + geom_abline(linetype = 2, colour = GRIS) + geom_line(linewidth = 1) + geom_point(size = 3.2) +
  coord_equal(xlim = c(0, .75), ylim = c(0, .75)) + scale_colour_manual(values = ESC, labels = setNames(vapply(NOM, function(s) paste(strwrap(s, 30), collapse = "\n"), ""), names(ESC)), name = NULL) +
  scale_x_continuous(labels = function(x) paste0(100 * x, " %")) + scale_y_continuous(labels = function(x) paste0(100 * x, " %")) +
  labs(title = "Las probabilidades coinciden con lo observado", x = "Probabilidad que da el modelo (deciles)", y = "Con exceso de peso",
       caption = paste("La línea punteada es el acuerdo perfecto.", FUENTE)) + estilo + theme(legend.position = "bottom", legend.direction = "vertical")
guardar("h2_calibracion.png", g + theme(legend.text = element_text(size = 12)), w = 8, h = 7.6)

# 6. Madre y padre juntos
k <- d[!is.na(imc_madre) & !is.na(imc_padre)]
cl <- function(x) cut(x, c(0, 25, 30, Inf), c("Peso normal", "Sobrepeso", "Obesidad"), right = FALSE)
m <- k[, .(p = 100 * weighted.mean(exceso, peso), n = .N), .(madre = cl(imc_madre), padre = cl(imc_padre), grupo = factor(paste(grupo, "años"), paste(names(EDAD), "años")))]
g <- ggplot(m, aes(padre, madre, fill = p)) + geom_tile(colour = "white", linewidth = 1.5) + facet_wrap(~grupo) +
  geom_text(aes(label = paste0(round(p), " %"), colour = p > 45), size = 5) +
  scale_fill_gradient(low = "#eef5fd", high = "#0d366b", guide = "none") + scale_colour_manual(values = c(`FALSE` = TINTA, `TRUE` = "white"), guide = "none") +
  scale_x_discrete(labels = c("Normal", "Sobre-\npeso", "Obesidad")) +
  labs(title = "Con madre y padre con obesidad, el exceso de peso se multiplica", subtitle = "Porcentaje de chicos con exceso de peso según el estado de sus padres",
       x = "Padre", y = "Madre", caption = paste("Solo chicos con datos de ambos padres. Peso y talla de los padres son declarados.", FUENTE)) +
  estilo + theme(panel.grid = element_blank(), axis.text = element_text(colour = TINTA))
guardar("h2_padres.png", g, h = 5.2)
cat("figuras listas\n"); print(range(m$n))

# 7. Resto de las figuras de la presentación, con el mismo estilo ----------------
dec <- local({
  um <- seq(.1, .7, .01)
  neto <- function(p, t) { s <- p >= t; sum(d$peso[s & d$exceso == 1]) / sum(d$peso) - sum(d$peso[s & d$exceso == 0]) / sum(d$peso) * t / (1 - t) }
  rbind(rbindlist(lapply(names(ESC), function(e) data.table(um, b = sapply(um, neto, p = oof[[e]][, "promedio"]), e = e))),
        data.table(um, b = sapply(um, function(t) neto(rep(1, nrow(d)), t)), e = "Actuar sobre todos"))
})
g <- ggplot(dec[b > -.03], aes(um, b, colour = e)) + geom_hline(yintercept = 0, colour = TINTA, linewidth = .5) + geom_line(linewidth = 1.2) +
  scale_colour_manual(values = c(ESC, "Actuar sobre todos" = "#f47230"), labels = setNames(c(NOM, "Medir a todos"), c(names(ESC), "Actuar sobre todos")),
                      breaks = c(names(ESC), "Actuar sobre todos"), name = NULL) +
  scale_x_continuous(labels = function(x) paste0(100 * x, " %")) +
  labs(title = "El modelo completo rinde más que medir a todos", x = "Umbral de probabilidad para decidir medir", y = "Beneficio neto",
       caption = paste("Curva de decisión, predicciones fuera de muestra. Cero es no medir a nadie.", FUENTE)) + estilo + theme(legend.position = "bottom", legend.direction = "vertical")
guardar("h2_decision.png", g, h = 4.6)

suppressMessages({library(quantreg); library(splines)})
d[, w := peso / mean(peso)]
nueva <- data.frame(edad = seq(2.1, 17.9, .1)); taus <- c(.1, .5, .9)
cur <- L("t20_cuantiles_ic.csv")[, t := tau]                             # con bandas del 95 % (R/intervalos_extra.R)
pc <- c("Percentil 90", "Percentil 50 (mediana)", "Percentil 10")
cur[, p := factor(pc[match(t, rev(taus))], pc)]
ref <- data.table(p = factor(pc, pc), z = qnorm(rev(taus)))
g <- ggplot(cur, aes(edad, z)) + geom_hline(data = ref, aes(yintercept = z, linetype = "Referencia OMS"), colour = GRIS, linewidth = .8) +
  geom_ribbon(aes(ymin = li, ymax = ls), fill = "#2a78d6", alpha = .2) +
  geom_line(aes(linetype = "Argentina"), colour = "#2a78d6", linewidth = 1.3) + facet_wrap(~p) +
  scale_linetype_manual(values = c("Argentina" = 1, "Referencia OMS" = 2), name = NULL) +
  labs(title = "El peso de los chicos argentinos está corrido hacia arriba", x = "Edad (años)", y = "Puntaje z de IMC para la edad",
       caption = paste("Regresión cuantílica ponderada.", FUENTE)) + estilo
guardar("h2_curvas_oms.png", g, h = 5.6)

r <- L("t06_regiones.csv")
r[, v := factor(validacion, c("Con la región en el entrenamiento", "Región nueva"))]
r[, y := match(region, rev(sort(unique(region)))) + ifelse(as.integer(v) == 1, .15, -.15)]
g <- ggplot(r, aes(auc, y, colour = v)) + geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1.1) + geom_point(size = 3.6) +
  scale_colour_manual(values = c("#0d366b", "#f47230"), name = NULL) + scale_y_continuous(breaks = seq_along(unique(r$region)), labels = rev(sort(unique(r$region)))) +
  labs(title = "El modelo funciona igual en una región que no vio", x = "AUC (0,5 es azar)", y = NULL,
       caption = paste("Barras: intervalo del 95 %.", FUENTE)) + estilo + theme(panel.grid.minor.y = element_blank(), panel.grid.major.y = element_blank())
guardar("h2_regiones.png", g, h = 5)

u <- L("t07_uca_tendencias.csv")
pv <- c(pantalla = "Exceso de pantallas", sin_deporte = "Sin actividad deportiva", inseg_alim = "Inseguridad alimentaria",
        sin_cobertura = "Sin cobertura de salud", hacinamiento = "Hacinamiento", saneamiento = "Saneamiento deficiente")
u[, que := factor(pv[variable], pv)]
niv <- c("Medio Alto", "Medio Bajo", "Bajo", "Muy Bajo"); stopifnot(setequal(niv, unique(u$nse))); col <- setNames(colorRampPalette(c("#86b6ef", "#2a78d6", "#0d366b"))(length(niv)), niv)
g <- ggplot(u, aes(anio, p, colour = factor(nse, niv))) + geom_line(linewidth = 1) + geom_point(size = 1.8) + facet_wrap(~que, scales = "free_y") +
  scale_colour_manual(values = col, name = "Nivel socioeconómico") +
  labs(title = "Casi todas las privaciones pegan más en los niveles más bajos", x = NULL, y = "Chicos de 5 a 17 años (%)",
       caption = "EDSA-UCA, zonas urbanas. El exceso de pantallas es la excepción: no sigue el gradiente.") + estilo
guardar("h2_uca.png", g, h = 6.4)

tr <- L("t07_transporte_region.csv")
g <- ggplot(tr, aes(anio, esperado)) + geom_ribbon(aes(ymin = li, ymax = ls), alpha = .2, fill = "#2a78d6") +
  geom_line(colour = "#2a78d6", linewidth = 1.2) + facet_wrap(~region) +
  labs(title = "El riesgo esperado casi no cambia entre años", x = NULL, y = "Exceso de peso esperado, 5 a 17 años (%)",
       caption = "Modelo de ENNyS 2 aplicado a la EDSA-UCA. Supone que la relación con el peso no cambió.") + estilo
guardar("h2_transporte.png", g, h = 5.4)

o <- L("t09_asociaciones.csv")
o[, aj := factor(ajuste, c("sexo y edad", "además región e ingreso"))]
vs <- unique(o$variable); o[, y := match(variable, rev(vs)) + ifelse(as.integer(aj) == 1, .16, -.16)]
bonito <- c(temperatura = "Temperatura", amplitud = "Amplitud térmica", lluvia = "Lluvia", humedad = "Humedad",
            radiacion = "Radiación solar", viento = "Viento", altura = "Altura")
et <- rev(vs); et <- ifelse(et %in% names(bonito), bonito[et], et)
g <- ggplot(o, aes(razon_odds, y, colour = aj)) + bandas(length(vs), log = TRUE) + geom_vline(xintercept = 1, colour = TINTA, linewidth = .5) +
  geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1) + geom_point(size = 3.2) + scale_x_log10() +
  scale_colour_manual(values = c("#86b6ef", "#0d366b"), name = "Ajustado por") + scale_y_continuous(breaks = seq_along(vs), labels = unname(et)) +
  labs(title = "Ninguna variable del clima muestra una asociación firme", x = "Razón de chances de exceso de peso por un desvío del clima", y = NULL,
       caption = "Barras: intervalo del 95 %. Clima de NASA POWER en 94 departamentos; peso de ENNyS 2.") +
  estilo + theme(panel.grid.major.y = element_blank(), panel.grid.minor.y = element_blank())
guardar("h2_clima_or.png", g, h = 5.4)

if (file.exists("outputs/t08_curvas.csv")) {
  pa <- L("t08_curvas.csv")
  nom <- c(imc_madre = "IMC de la madre", imc_padre = "IMC del padre", talla_madre = "Talla de la madre (cm)", ingreso_uc_imputado = "Ingreso del hogar ($ por adulto)",
           dias_desayuno = "Días que desayuna", horas_sedentarias = "Horas sedentarias por día", hacinamiento = "Personas por cuarto")
  planas <- pa[, .(rango = diff(range(efecto))), variable][rango < .05, variable]   # términos que la selección eliminó
  pa <- pa[!variable %in% planas]
  pa[, variable := factor(nom[variable], nom[unique(variable)])]
  g <- ggplot(pa, aes(x, efecto)) + geom_hline(yintercept = 0, colour = TINTA, linewidth = .4) +
    geom_ribbon(aes(ymin = li, ymax = ls), alpha = .3, fill = "#2a78d6") + geom_line(colour = "#2a78d6", linewidth = 1.2) +
    facet_wrap(~variable, scales = "free_x", ncol = 3, labeller = label_wrap_gen(22)) + scale_x_continuous(n.breaks = 4) + scale_y_continuous(breaks = c(-1, 0, 1)) + coord_cartesian(ylim = c(-1, 1.3)) +
    labs(title = "El IMC de la madre y del padre sube el riesgo casi en línea recta", x = NULL, y = "Efecto parcial (logit)",
         caption = paste("GAM con curvas penalizadas; ingreso y hacinamiento quedan planos. Banda: ±2 errores estándar.", FUENTE)) + estilo
  guardar("h2_gam.png", g, w = 13, h = 6.4)
}
if (file.exists("outputs/t11_mapa.csv")) {
  m <- L("t11_mapa.csv")
  g <- ggplot(m, aes(lon, lat)) + mapa_arg() + geom_point(aes(fill = riesgo, size = n), shape = 21, colour = TINTA, stroke = .25) +
    scale_fill_gradient(low = AZUL_BAJO, high = AZUL_ALTO, name = "Probabilidad\nestimada (%)") + scale_size_area(max_size = 6, name = "Chicos") +
    coord_quickmap(xlim = c(-74, -53), ylim = c(-56, -21)) +
    labs(title = "El exceso estimado es mayor hacia el sur", x = NULL, y = NULL,
         caption = "Estimado para un chico de 10 años de ingreso medio.\nLos puntos son 94 departamentos de ciudades grandes.\nContornos: IGN. ENNyS 2.") +
    estilo + theme(legend.position = "inside", legend.position.inside = c(.9, .25), axis.text = element_blank(), panel.grid.major = element_blank())
  guardar("h2_mapa.png", g, w = 8, h = 8.2)
}
cat("resto listo\n")

if (file.exists("outputs/t15_heterogeneidad.csv")) {
  suppressMessages(library(patchwork))
  NOM <- c(padres_secundario = "Padres con secundario completo", fruta_diaria = "Fruta todos los días", verdura_diaria = "Verdura todos los días",
           gaseosa_diaria = "Bebida azucarada todos los días", snacks_semanal = "Snacks o salados en la semana", sedentario_3h = "3 h o más sentado por día",
           exceso = "Exceso de peso")
  FU <- c("ENNyS 2", "EMSE 2018"); COL2 <- setNames(c("#2a78d6", "#f47230"), FU)
  # (1) niveles estandarizados por edad y sexo
  pv <- L("t15_prevalencias.csv"); dp <- L("t15_prevalencias_dif.csv")
  pv[, variable := factor(NOM[variable], rev(NOM))]; pv[, fuente := factor(fuente, FU)]
  dp[, variable := factor(NOM[variable], rev(NOM))]
  dp[, etiqueta := sprintf("%+.0f (%+.0f a %+.0f)", diferencia_pp, li, ls)]
  g1 <- ggplot(pv, aes(pct, variable, colour = fuente)) +
    geom_pointrange(aes(xmin = li, xmax = ls), position = position_dodge(width = .55), linewidth = .6, size = .45) +
    scale_colour_manual(values = COL2, name = NULL) + scale_x_continuous(limits = c(0, 82), breaks = seq(0, 80, 20)) +
    labs(x = "% estandarizado", y = NULL) + estilo
  g1b <- ggplot(dp, aes(y = variable)) + geom_text(aes(x = 0, label = etiqueta), hjust = 0, size = 4.4, colour = TINTA) +
    scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + labs(x = "Diferencia (pp)", y = NULL) +
    estilo + theme(axis.text = element_blank(), panel.grid.major = element_blank(), panel.grid.minor = element_blank())
  guardar("h2_u_niveles.png", g1 + g1b + plot_layout(widths = c(2.3, 1)) & theme(legend.position = "top"), w = 12, h = 5.2)
  # (2) asociaciones y su contraste
  OR <- L("t15_or.csv")[variante == "principal"]; HET <- L("t15_heterogeneidad.csv")[variante == "principal"]
  OR[, variable := factor(NOM[variable], rev(NOM[names(NOM) != "exceso"]))]; OR[, fuente := factor(fuente, FU)]
  HET[, variable := factor(NOM[variable], rev(NOM[names(NOM) != "exceso"]))]
  HET[, etiqueta := sprintf("p (Holm) = %s", ifelse(p_holm < .001, "< 0,001", sub("\\.", ",", sprintf("%.2f", p_holm))))]
  ga <- ggplot(OR, aes(or, variable, colour = fuente)) + geom_vline(xintercept = 1, colour = TINTA, linewidth = .4) +
    geom_pointrange(aes(xmin = li, xmax = ls), position = position_dodge(width = .55), linewidth = .6, size = .45) +
    scale_x_log10(breaks = c(.5, .75, 1, 1.5, 2), labels = coma) + scale_colour_manual(values = COL2, name = NULL) +
    labs(x = "Razón de chances (log.)", y = NULL) + estilo
  gb <- ggplot(HET, aes(cociente_or, variable)) + geom_vline(xintercept = 1, colour = TINTA, linewidth = .4) +
    geom_pointrange(aes(xmin = li, xmax = ls), colour = "#444444", linewidth = .6, size = .45) +
    scale_x_log10(breaks = c(.5, 1, 2), labels = coma) +
    labs(x = "Cociente EMSE / ENNyS 2", y = NULL) + estilo + theme(axis.text.y = element_blank())
  gc <- ggplot(HET, aes(y = variable)) + geom_text(aes(x = 0, label = etiqueta), hjust = 0, size = 4.4, colour = TINTA) + scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
    labs(x = " ", y = NULL) + estilo + theme(axis.text = element_blank(), panel.grid.major = element_blank(), panel.grid.minor = element_blank())
  guardar("h2_unificada.png", ga + gb + gc + plot_layout(widths = c(1.5, 1, .8)), w = 13, h = 5)
  # (3) sensibilidad al peso declarado
  sb <- L("t15_sesgo.csv"); cal <- L("t15_calibracion.csv")
  sb[, variable := factor(NOM[variable], NOM[names(NOM) != "exceso"])]
  s97 <- cal[abs(especificidad - .97) < 1e-9, sensibilidad]
  g3 <- ggplot(sb[sp == .97], aes(sens)) +
    geom_ribbon(aes(ymin = ennys_li, ymax = ennys_ls), fill = COL2[["ENNyS 2"]], alpha = .18) + geom_hline(aes(yintercept = or_ennys), colour = COL2[["ENNyS 2"]], linewidth = .7) +
    geom_hline(aes(yintercept = or_emse_observada), colour = COL2[["EMSE 2018"]], linetype = "22", linewidth = .6) +
    geom_line(aes(y = or_emse_corregida), colour = COL2[["EMSE 2018"]], linewidth = 1) + geom_vline(xintercept = s97, colour = GRIS, linetype = "11") +
    facet_wrap(~variable, scales = "free_y", ncol = 3, labeller = label_wrap_gen(17)) + scale_x_continuous(labels = coma, breaks = c(.6, .8, 1)) + scale_y_continuous(labels = coma, n.breaks = 3) +
    labs(x = "Sensibilidad supuesta del peso declarado (especificidad 0,97)", y = "Razón de chances bruta",
         caption = "Azul: ENNyS 2 (IC 95 %). Naranja punteado: EMSE observada; naranja lleno: EMSE corregida. Vertical: sensibilidad que reproduce el exceso de EMSE.") + estilo
  guardar("h2_u_sesgo.png", g3, w = 12, h = 6.6)
  # (4) bloques
  bl <- L("t15_bloques.csv"); bl <- bl[medida != "total"]
  bl[, base := factor(base, c("ENNyS 2", "EMSE 2018", "Unidas"))]; bl[, medida := factor(medida, c("conductual", "socioeconómico"), c("Conductual", "Socioeconómico"))]
  g4 <- ggplot(bl, aes(valor, medida, colour = base)) + geom_vline(xintercept = 0, colour = TINTA, linewidth = .4) +
    geom_pointrange(aes(xmin = li, xmax = ls), position = position_dodge(width = .6), linewidth = .6, size = .5) +
    scale_colour_manual(values = c("ENNyS 2" = "#2a78d6", "EMSE 2018" = "#f47230", "Unidas" = "#14213d"), name = NULL) + scale_x_continuous(labels = coma) +
    labs(x = "Devianza explicada (Shapley)", y = NULL) + estilo
  guardar("h2_u_bloques.png", g4, w = 10, h = 3.8)
}
