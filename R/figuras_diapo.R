# Figuras de la presentación ----------------------------------------------------
# Pensadas para verse grandes: lienzo de 12 pulgadas que se muestra casi a ancho completo
# y letra de 20 pt, así el texto dentro del gráfico queda en ~25 px sobre la diapositiva.
# Sin títulos ni leyendas largas (eso va en la diapositiva). Correr desde la raíz.
suppressMessages({library(data.table); library(ggplot2); library(patchwork)})
options(OutDec = ",")
source("R/funciones.R")
L <- function(f) fread(file.path("outputs", f), encoding = "UTF-8")
E <- estilo_base(20) + theme(plot.margin = margin(6, 16, 6, 8), legend.title.position = "left")
G <- function(n, g, w = 12, h = 5.4) ggsave(file.path("outputs", paste0("d_", n, ".png")), g, width = w, height = h, dpi = 200, device = ragg::agg_png, bg = "white")
coma <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")
pct <- function(x) paste0(x, " %")
TX <- 6.4
ROT <- c(familiar = "Familia", socioeconómico = "Socioeconómico", conductual = "Conducta")
AZ <- c("#86b6ef", "#2a78d6", "#0d366b")

# 1. Prevalencia por edad ---------------------------------------------------------
ds <- L("t00_descriptivos.csv")[sexo == "Total"]
ds[, grupo := factor(ifelse(grupo == "Todos", "Todos", paste(grupo, "años")), c("2-5 años", "6-9 años", "10-17 años", "Todos"))]
G("prevalencia", ggplot(ds, aes(grupo, exceso, fill = grupo)) + geom_col(width = .62) +
  geom_errorbar(aes(ymin = exceso_li, ymax = exceso_ls), width = .14, linewidth = 1.1) +
  geom_text(aes(y = exceso_ls, label = pct(coma(exceso))), vjust = -.6, size = TX + 1.2, fontface = "bold", colour = TINTA) +
  scale_fill_manual(values = c(setNames(AZ, levels(ds$grupo)[1:3]), Todos = "#6b7280"), guide = "none") +
  scale_y_continuous(limits = c(0, 58), breaks = seq(0, 50, 10), labels = pct) + labs(x = NULL, y = "Chicos con exceso de peso") +
  E + theme(panel.grid.major.x = element_blank()), h = 5)

# 2. Curado -----------------------------------------------------------------------
inv <- L("inventario_variables.csv")
x <- inv[, .(columnas = .N), by = .(decision, motivo)][order(-columnas)]
nm <- c("sin datos entre 2 y 17 años" = "Sin datos de 2 a 17 años", "otro: baja relevancia para la pregunta o duplicado" = "Baja relevancia o duplicada",
        "ficha de miembro no resumida" = "Ficha de miembro", "predictora" = "Entran (columnas)", "detalle diario ya resumido en minutos totales" = "Detalle diario ya resumido",
        "identificador o dato administrativo" = "Identificador o administrativa")
x[, et := nm[motivo]]; x[is.na(et), et := "Otras razones"]; x <- x[, .(columnas = sum(columnas)), et]
x[, `:=`(et = factor(et, rev(c(setdiff(x$et[order(-x$columnas)], c("Otras razones", "Entran (columnas)")), "Otras razones", "Entran (columnas)"))), entra = et == "Entran (columnas)")]
G("curado", ggplot(x, aes(columnas, et, fill = entra)) + geom_col(width = .7) + geom_text(aes(label = format(columnas, big.mark = ".")), hjust = -.2, size = TX + .6, fontface = "bold", colour = TINTA) +
  scale_fill_manual(values = c(`FALSE` = "#b6bcc6", `TRUE` = "#2a78d6"), guide = "none") + scale_x_continuous(limits = c(0, 850), expand = c(0, 0)) +
  labs(x = "Columnas de ENNyS 2 (1.830 en total)", y = NULL) + E + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA)), h = 5)

# 3. Esquema del método -----------------------------------------------------------
b0 <- readRDS("outputs/base_modelo.rds"); nv <- sum(lengths(b0$familias))
cj <- data.table(i = 1:5, tit = c("Curado", "Variables", "Bloques", "Modelos", "Aporte"),
  txt = c("De 1.830 columnas entran 185", paste0("Las 185 columnas se combinan en ", nv, " variables"), paste0(nv - length(b0$familias[["demografía"]]), " en 3 bloques y ", length(b0$familias[["demografía"]]), " siempre presentes"),
          "Elastic net y LightGBM; 10 pliegues por conglomerado", "Valor de Shapley de cada bloque"))
cj[, `:=`(x0 = .15 + (i - 1) * 2.4, x1 = .15 + (i - 1) * 2.4 + 2.15, col = c("#86b6ef", "#4f95e2", "#2a78d6", "#1a56a0", "#0d366b"), tc = c(TINTA, "white", "white", "white", "white"))]
cj[, tw := sapply(txt, function(s) paste(strwrap(s, 17), collapse = "\n"))]
g <- ggplot(cj) + geom_rect(aes(xmin = x0, xmax = x1, ymin = 1.6, ymax = 4.9, fill = col), colour = NA) + scale_fill_identity() +
  geom_text(aes(x = (x0 + x1) / 2, y = 4.35, label = tit, colour = tc), size = TX + 1, fontface = "bold") +
  geom_text(aes(x = (x0 + x1) / 2, y = 3.1, label = tw, colour = tc), size = TX - .4, lineheight = .95) + scale_colour_identity() +
  geom_segment(data = cj[i < 5], aes(x = x1 + .02, xend = x1 + .22, y = 3.25, yend = 3.25), arrow = arrow(length = unit(.12, "in")), linewidth = 1, colour = "#14213d") +
  annotate("rect", xmin = .15, xmax = 12.0, ymin = .15, ymax = 1.15, fill = "#eef1f6") +
  annotate("text", x = 6.07, y = .65, label = "Intervalos: bootstrap de Rao-Wu  ·  Comparaciones: corrección de Holm", size = TX, colour = TINTA) +
  coord_cartesian(xlim = c(0, 12.15), ylim = c(0, 5.1), expand = FALSE) + theme_void()
G("metodo", g, h = 4.2)

# 4. Desempeño: ROC y calibración --------------------------------------------------
base <- readRDS("outputs/base_modelo.rds"); d <- base$datos; oof <- readRDS("outputs/oof_modelo.rds")
ESC <- c("Sexo y edad" = "#86b6ef", "Cuestionario sin padres" = "#2a78d6", "Cuestionario con padres" = "#0d366b")
roc <- rbindlist(lapply(names(ESC), function(e) { p <- oof[[e]][, "promedio"]; o <- order(-p); y <- d$exceso[o]; w <- d$peso[o]
  data.table(esc = e, fp = c(0, cumsum(w * (1 - y)) / sum(w * (1 - y))), vp = c(0, cumsum(w * y) / sum(w * y)), auc = auc_pond(d$exceso, p, d$peso)) }))
de <- L("t06_desempeno.csv")[modelo == "promedio"]                     # AUC con IC 95 % bootstrap (cuaderno 06)
lab <- setNames(paste0(de$escenario, ": AUC ", coma(de$auc, 2), " (", coma(de$auc_li, 2), " a ", coma(de$auc_ls, 2), ")"), de$escenario)
escala <- scale_colour_manual(values = ESC, labels = lab, breaks = names(ESC), limits = names(ESC), name = NULL)
ejes <- list(scale_x_continuous(labels = function(x) paste0(100 * x, " %"), breaks = c(0, .5, 1)), scale_y_continuous(labels = function(x) paste0(100 * x, " %"), breaks = c(0, .25, .5, .75, 1)))
g1 <- ggplot(roc, aes(fp, vp, colour = esc)) + geom_abline(linetype = 2, colour = GRIS) + geom_path(linewidth = 1.6) + coord_equal() + escala + ejes +
  labs(title = "¿Ordena bien? Curva ROC", x = "Sin exceso, marcados por error", y = "Con exceso, detectados") + E + theme(plot.title = element_text(size = 21, face = "bold"))
cal <- L("t20_calibracion_ic.csv")[esc == "Cuestionario con padres"]    # modelo final, deciles con IC 95 % (R/intervalos_extra.R)
g2 <- ggplot(cal, aes(pred, obs, colour = esc)) + geom_abline(linetype = 2, colour = GRIS) +
  geom_ribbon(aes(ymin = li, ymax = ls), fill = "#0d366b", colour = NA, alpha = .15) + geom_line(linewidth = 1.4) + geom_point(size = 4.2) +
  coord_equal(xlim = c(0, .75), ylim = c(0, .75)) + escala + scale_x_continuous(labels = function(x) paste0(100 * x, " %"), breaks = c(0, .25, .5, .75)) +
  scale_y_continuous(labels = function(x) paste0(100 * x, " %"), breaks = c(0, .25, .5, .75)) + labs(title = "¿Es honesto? Calibración (modelo final)", x = "Probabilidad que da el modelo", y = "Con exceso de peso (real)") + E + theme(plot.title = element_text(size = 21, face = "bold")) + guides(colour = "none")
G("desempeno", (g1 + g2) + plot_layout(guides = "collect") & theme(legend.position = "bottom", legend.direction = "vertical"), h = 6.6)

# 5. Aporte de cada bloque por edad ------------------------------------------------
b <- L("t13_bloques.csv"); n <- b[region == "País" & medida %in% names(BLOQUE)]
n[, `:=`(grupo = factor(grupo, names(EDAD)), y = 4 - match(medida, names(BLOQUE)))]; n[, y := y + .26 * (2 - as.integer(grupo))]
G("aporte", ggplot(n, aes(valor, y, colour = grupo)) + bandas(3) + geom_vline(xintercept = 0, colour = GRIS, linewidth = .6) +
  geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1.6) + geom_point(aes(shape = sig_ic(li, ls)), size = 5, fill = "white", stroke = 1.6) + escala_sig() +
  geom_text(aes(x = ls, label = coma(valor)), hjust = -.35, size = TX, colour = TINTA, show.legend = FALSE) +
  scale_colour_manual(values = EDAD, name = "Edad (años)") + guides(colour = guide_legend(order = 1)) + scale_x_continuous(expand = expansion(mult = c(.03, .12))) +
  scale_y_continuous(breaks = 3:1, labels = unname(ROT)) + labs(x = "Puntos de devianza explicada (Shapley, IC 95 %)", y = NULL) + E +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA, size = 22)), h = 5.6)

# 6. Diferencias entre edades ---------------------------------------------------------
df <- L("t13_diferencias.csv")[contraste %in% c("10-17 menos 2-5", "10-17 menos 6-9") & bloque != "total"]
df[, `:=`(bl = factor(ROT[bloque], rev(unname(ROT))), comp = factor(sub(" menos ", " frente a ", contraste), c("10-17 frente a 2-5", "10-17 frente a 6-9")), sig = p_holm < .05,
          et = ifelse(p_holm < .001, "p < 0,001", paste0("p = ", coma(p_holm, 2))))]
G("diferencias", ggplot(df, aes(diferencia, bl)) + geom_vline(xintercept = 0, colour = GRIS, linewidth = .6) +
  geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1.6, colour = "#0d366b") + geom_point(aes(shape = factor(sig, c(TRUE, FALSE))), size = 5, colour = "#0d366b", fill = "white", stroke = 1.6) + geom_text(aes(x = ls, label = et), hjust = -.12, size = TX - .4, colour = TINTA) +
  facet_wrap(~comp) + scale_x_continuous(expand = expansion(mult = c(.04, .38))) + scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21), limits = c("TRUE", "FALSE"), labels = c("p (Holm) < 0,05", "p (Holm) ≥ 0,05"), name = NULL) +
  guides(shape = guide_legend(override.aes = list(colour = TINTA, fill = "white"))) +
  labs(x = "Diferencia del aporte, en puntos de devianza (IC 95 %)", y = NULL) + E + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA, size = 22),
  panel.spacing = unit(1.4, "lines")), h = 4.8)

# 7. Control por tamaño ---------------------------------------------------------------
fu <- b[region == "País" & grupo == "10-17" & medida %in% c("familiar", "conductual"), .(bloque = medida, valor, li, ls)]
ct <- L("t13_control_tamano.csv")[bloque %in% c("familiar", "conductual")]
fu[, bl := factor(ROT[bloque], unname(ROT)[c(1, 3)])]; ct[, bl := factor(ROT[bloque], unname(ROT)[c(1, 3)])]
ns <- uniqueN(ct$sorteo); RED <- paste0("10-17 con la muestra achicada al tamaño de 6-9 (", ns, " sorteos)")
seis <- b[region == "País" & grupo == "6-9" & medida %in% c("familiar", "conductual"), .(bl = factor(ROT[medida], levels(fu$bl)), valor)]
G("control", ggplot() + geom_hline(yintercept = 0, colour = GRIS, linewidth = .6) +
  geom_segment(data = seis, aes(x = as.integer(bl) - .42, xend = as.integer(bl) + .42, y = valor, yend = valor), colour = "#2a78d6", linewidth = 1.1, linetype = "22") +
  geom_text(data = seis, aes(as.integer(bl) - .42, valor, label = paste0("6-9 años: ", sub("-", "\u2212", formatC(valor, format = "f", digits = 1, decimal.mark = ","))),
    vjust = ifelse(valor < 0, 1.4, -.5)), hjust = 0, size = TX - .6, colour = "#2a78d6") +
  geom_violin(data = ct, aes(as.integer(bl) + .18, valor, group = bl, fill = RED), colour = NA, alpha = .35, width = .32) +
  geom_point(data = ct, aes(as.integer(bl) + .18 + {set.seed(17); runif(nrow(ct), -.04, .04)}, valor), colour = "#f47230", size = 2.4, alpha = .8) +
  geom_pointrange(data = fu, aes(as.integer(bl) - .18, valor, ymin = li, ymax = ls, colour = "10-17 con la muestra completa (IC 95 %)"), size = 1.2, linewidth = 1.6) +
  scale_x_continuous(breaks = 1:2, labels = levels(fu$bl), limits = c(.5, 2.5)) +
  scale_y_continuous(breaks = seq(0, 8, 2), limits = c(-1.3, NA)) +
  scale_colour_manual(values = "#0d366b", name = NULL) + scale_fill_manual(values = "#f47230", name = NULL) +
  guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2)) +
  labs(x = NULL, y = "Puntos de devianza explicada") + E + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(colour = TINTA, size = 22),
  legend.box = "vertical", legend.box.just = "left", legend.justification = "left", legend.spacing.y = unit(2, "pt"), legend.text = element_text(size = 17)), h = 5.6)

# 8. Magnitud en probabilidad ---------------------------------------------------------
f <- L("t14_factores.csv")
corto <- c("Madre con obesidad", "Padre con obesidad", "Ingreso más bajo", "Sin secundario completo", "Solo cobertura pública", "4 h o más sedentarias", "Desayuna 0 a 3 días", "Bebidas azucaradas a diario")
f[, `:=`(que = factor(corto[match(etiqueta, unique(etiqueta))], rev(corto)), grupo = factor(grupo, names(EDAD)), bl = factor(ROTULO_B <- c(familiar = "Familia", socioeconómico = "Socioeco-\nnómico", conductual = "Conducta")[bloque], c("Familia", "Socioeco-\nnómico", "Conducta")))]
fb <- unique(f[, .(bl, que)])[, .(k = .N), bl][, .(y = seq(k, 1, -2)), bl]   # bandas: cada panel tiene sus filas
G("factores", ggplot(f, aes(dif, que, colour = grupo)) + scale_y_discrete() +
  geom_rect(data = fb, aes(ymin = y - .5, ymax = y + .5), xmin = -Inf, xmax = Inf, fill = FONDO_BANDA, inherit.aes = FALSE) + geom_vline(xintercept = 0, colour = TINTA, linewidth = .5) +
  geom_linerange(aes(xmin = li, xmax = ls), position = position_dodge(width = -.75), linewidth = 1.2) + geom_point(aes(shape = sig_ic(li, ls), group = grupo), position = position_dodge(width = -.75), size = 3.4, fill = "white", stroke = 1.3) + escala_sig() + guides(colour = guide_legend(order = 1)) +
  facet_grid(bl ~ ., scales = "free_y", space = "free_y", switch = "y") + scale_colour_manual(values = EDAD, name = "Edad (años)") +
  labs(x = "Diferencia de probabilidad (puntos porcentuales)", y = NULL) + E +
  theme(legend.box = "vertical", legend.box.just = "left", legend.spacing.y = unit(2, "pt"), strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 0, size = 17), panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA, size = 18), panel.spacing = unit(.9, "lines")), h = 6.6)

# 9. Territorio -----------------------------------------------------------------------
orden <- c("País", "Centro", "Cuyo", "GBA", "NEA", "NOA", "Patagonia"); tt <- b[medida %in% names(BLOQUE)]
tt[, `:=`(region = factor(region, rev(orden)), bloque = factor(ROT[medida], unname(ROT)), grupo = factor(paste(grupo, "años"), paste(names(EDAD), "años")))]
tt[, y := as.integer(region) + c(familiar = .25, socioeconómico = 0, conductual = -.25)[medida]]
G("territorio", ggplot(tt, aes(valor, y, colour = factor(medida, names(BLOQUE)))) + bandas(length(orden)) + geom_vline(xintercept = 0, colour = TINTA, linewidth = .5) +
  geom_hline(yintercept = length(orden) - .5, colour = GRIS, linewidth = .6) + geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1.1) + geom_point(aes(shape = sig_ic(li, ls)), size = 3, fill = "white", stroke = 1.3) +
  facet_wrap(~grupo) + scale_colour_manual(values = BLOQUE, labels = unname(ROT), name = NULL) +
  escala_sig() + guides(colour = guide_legend(order = 1)) +
  scale_y_continuous(breaks = seq_along(orden), labels = rev(orden), expand = c(0, 0)) + labs(x = "Puntos de devianza explicada (Shapley, IC 95 %)", y = NULL) + E +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(), axis.text.y = element_text(colour = TINTA), legend.position = "top", strip.text = element_text(face = "bold", size = 20), panel.spacing = unit(1.2, "lines")), h = 6.4)

# 10. Región no vista -----------------------------------------------------------------
r <- L("t06_regiones.csv"); r[, v := factor(validacion, c("Con la región en el entrenamiento", "Región nueva"), c("Con la región en el entrenamiento", "Sin la región (región nueva)"))]
r[, y := match(region, rev(sort(unique(region)))) + ifelse(as.integer(v) == 1, .17, -.17)]
G("regiones", ggplot(r, aes(auc, y, colour = v)) + bandas(uniqueN(r$region)) + geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1.6) + geom_point(size = 4.6) +
  scale_colour_manual(values = c("#0d366b", "#f47230"), name = NULL) + scale_y_continuous(breaks = seq_along(unique(r$region)), labels = rev(sort(unique(r$region)))) +
  labs(x = "AUC (0,5 es azar)", y = NULL) + E + theme(panel.grid.major.y = element_blank(), legend.direction = "vertical", axis.text.y = element_text(colour = TINTA)), h = 5.6)

# 11-14. Base unificada ENNyS 2 + EMSE -----------------------------------------------
NOM <- c(padres_secundario = "Padres con secundario", fruta_diaria = "Fruta diaria", verdura_diaria = "Verdura diaria", gaseosa_diaria = "Bebida azucarada",
         snacks_semanal = "Snacks semanales", sedentario_3h = "Sentado 3 h o más", exceso = "Exceso de peso")
FU <- c("ENNyS 2", "EMSE 2018"); COL2 <- setNames(c("#2a78d6", "#f47230"), FU)
txt_panel <- function(dat, lab, xl) ggplot(dat, aes(y = variable)) + scale_y_discrete() + bandas(nlevels(dat$variable)) + geom_text(aes(x = 0, label = {{ lab }}), hjust = 0, size = TX, colour = TINTA) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + labs(x = xl, y = NULL) + E + theme(axis.text = element_blank(), panel.grid.major = element_blank())
pv <- L("t15_prevalencias.csv"); dp <- L("t15_prevalencias_dif.csv")
pv[, variable := factor(NOM[variable], rev(NOM))]; pv[, fuente := factor(fuente, FU)]; dp[, variable := factor(NOM[variable], rev(NOM))]
g1 <- ggplot(pv, aes(pct, variable, colour = fuente)) + scale_y_discrete() + bandas(nlevels(pv$variable)) + geom_pointrange(aes(xmin = li, xmax = ls), position = position_dodge(width = .6), linewidth = 1.2, size = .9) +
  scale_colour_manual(values = COL2, name = NULL) + scale_x_continuous(limits = c(0, 82), breaks = c(0, 25, 50, 75), labels = pct) + labs(x = "% estandarizado por edad y sexo", y = NULL) +
  E + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA, size = 19), legend.position = "top")
g2 <- ggplot(dp, aes(diferencia_pp, variable)) + scale_y_discrete() + bandas(nlevels(dp$variable)) + geom_vline(xintercept = 0, colour = TINTA, linewidth = .5) +
  geom_pointrange(aes(xmin = li, xmax = ls, shape = sig_ic(li, ls)), colour = "#444444", fill = "white", linewidth = 1.2, size = .9, stroke = 1.4) + escala_sig(leyenda = FALSE) + scale_x_continuous(breaks = c(-20, 0, 20)) +
  labs(x = "EMSE menos\nENNyS 2 (pp)", y = NULL) + E + theme(panel.grid.major.y = element_blank(), axis.text.y = element_blank())
G("niveles", g1 + g2 + plot_layout(widths = c(3.2, 1.3)), h = 5.8)

OR <- L("t15_or.csv")[variante == "principal"]; HET <- L("t15_heterogeneidad.csv")[variante == "principal"]
vv <- NOM[names(NOM) != "exceso"]; OR[, variable := factor(NOM[variable], rev(vv))]; OR[, fuente := factor(fuente, FU)]; HET[, variable := factor(NOM[variable], rev(vv))]
HET[, et := ifelse(p_holm < .001, "< 0,001", coma(p_holm, 2))]
ga <- ggplot(OR, aes(or, variable, colour = fuente)) + scale_y_discrete() + bandas(nlevels(OR$variable), log = TRUE) + geom_vline(xintercept = 1, colour = TINTA, linewidth = .5) + geom_pointrange(aes(xmin = li, xmax = ls, shape = sig_ic(li, ls, 1), group = fuente), position = position_dodge(width = .6), linewidth = 1.2, size = .9, fill = "white", stroke = 1.4) +
  scale_x_log10(breaks = c(.5, .75, 1, 1.5), labels = c("0,5", "0,75", "1", "1,5")) + scale_colour_manual(values = COL2, name = NULL) + escala_sig(1) + guides(colour = guide_legend(order = 1)) + labs(title = "Razón de chances en cada encuesta", subtitle = "más de 1: más exceso", x = NULL, y = NULL) +
  E + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA, size = 19), legend.position = "top", plot.title = element_text(size = 20, face = "bold"), plot.subtitle = element_text(size = 17))
gb <- ggplot(HET, aes(cociente_or, variable)) + scale_y_discrete() + bandas(nlevels(HET$variable), log = TRUE) + geom_vline(xintercept = 1, colour = TINTA, linewidth = .5) + geom_pointrange(aes(xmin = li, xmax = ls, shape = sig_ic(li, ls, 1)), colour = "#444444", fill = "white", linewidth = 1.2, size = .9, stroke = 1.4) + escala_sig(1, leyenda = FALSE) +
  scale_x_log10(breaks = c(.5, 1, 2), labels = c("0,5", "1", "2")) + labs(title = "EMSE ÷ ENNyS 2", subtitle = "1 = igual asociación", x = NULL, y = NULL) + E +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank(), plot.title = element_text(size = 20, face = "bold"), plot.subtitle = element_text(size = 17))
gc <- txt_panel(HET, et, NULL) + labs(title = "p (Holm)", subtitle = "< 0,05: difieren") + theme(plot.title = element_text(size = 20, face = "bold"), plot.subtitle = element_text(size = 17))
G("asociaciones", ga + gb + gc + plot_layout(widths = c(1.8, 1.1, .85)), h = 5.8)

sb <- L("t15_sesgo.csv"); cl <- L("t15_calibracion.csv")
sb[, variable := factor(NOM[variable], vv)]; s97 <- cl[abs(especificidad - .97) < 1e-9, sensibilidad]
sx <- sb[sp == .97][, .SD[which.min(abs(sens - s97))], variable]
ie <- L("t20_sesgo_emse_ic.csv")[, variable := factor(NOM[variable], vv)]      # IC de EMSE (R/intervalos_extra.R)
sl <- rbind(sx[, .(variable, v = "ENNyS 2", or = or_ennys, li = ennys_li, ls = ennys_ls)],
            ie[, .(variable, v = "EMSE, como se declaró", or = or_obs, li = obs_li, ls = obs_ls)],
            ie[, .(variable, v = "EMSE, corregida", or = or_cor, li = cor_li, ls = cor_ls)])
sl[, v := factor(v, c("ENNyS 2", "EMSE, como se declaró", "EMSE, corregida"))]
COL_S <- c("ENNyS 2" = "#2a78d6", "EMSE, como se declaró" = "#f9a97c", "EMSE, corregida" = "#f47230")
sl[, rel := factor(paste(v, sig_ic(li, ls, 1)), paste(rep(levels(v), each = 2), c(TRUE, FALSE)))]
G("sesgo", ggplot(sl, aes(or, variable, colour = v, shape = v)) + scale_y_discrete() + bandas(nlevels(sl$variable), log = TRUE) + geom_vline(xintercept = 1, colour = TINTA, linewidth = .5) +
  geom_linerange(aes(xmin = li, xmax = ls), position = position_dodge(width = .75), linewidth = 1.2, na.rm = TRUE) +
  geom_point(aes(fill = rel, group = v), position = position_dodge(width = .75), size = 4.2, stroke = 1.6) +
  scale_colour_manual(values = COL_S, name = NULL) + scale_shape_manual(values = c(21, 24, 21), name = NULL) +
  scale_fill_manual(values = setNames(c(rbind(COL_S, "white")), levels(sl$rel)), breaks = paste("ENNyS 2", c(TRUE, FALSE)), labels = c("IC excluye el 1", "IC incluye el 1"), name = NULL) +
  guides(colour = guide_legend(order = 1, override.aes = list(fill = unname(COL_S))), shape = guide_legend(order = 1),
         fill = guide_legend(order = 2, override.aes = list(shape = 21, colour = TINTA, fill = c(TINTA, "white"), linetype = 0))) +
  scale_x_log10(breaks = c(.5, .75, 1, 1.5, 2), labels = c("0,5", "0,75", "1", "1,5", "2")) + labs(x = "Razón de chances bruta (escala log., IC 95 %)", y = NULL) +
  E + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA, size = 19), legend.position = "top", legend.direction = "horizontal", legend.box = "vertical", legend.box.just = "left", legend.spacing.y = unit(2, "pt")), h = 6.4)

# Curva de decisión -------------------------------------------------------------------
dec <- local({
  um <- seq(.1, .7, .01)
  neto <- function(p, t) { s <- p >= t; sum(d$peso[s & d$exceso == 1]) / sum(d$peso) - sum(d$peso[s & d$exceso == 0]) / sum(d$peso) * t / (1 - t) }
  rbind(rbindlist(lapply(names(ESC), function(e) data.table(um, b = sapply(um, neto, p = oof[[e]][, "promedio"]), e = e))),
        data.table(um, b = sapply(um, function(t) neto(rep(1, nrow(d)), t)), e = "Todos"))
})
dec <- L("t20_decision_ic.csv")[b > -.03 & e != "Cuestionario sin padres"]   # con IC 95 % (R/intervalos_extra.R)
etq <- dec[, .SD[which.max(um)], e][, lab := c("Sexo y edad", "Con datos de los padres", "Medir a todos")[match(e, c("Sexo y edad", "Cuestionario con padres", "Todos"))]]
G("decision", ggplot(dec, aes(um, b, colour = e)) + geom_hline(yintercept = 0, colour = TINTA, linewidth = .6) +
  geom_ribbon(aes(ymin = pmax(li, -.03), ymax = ls, fill = e), colour = NA, alpha = .18) + geom_line(linewidth = 1.8) +
  scale_fill_manual(values = c(ESC, Todos = "#f47230"), guide = "none") +
  geom_text(data = etq[, y := b + c(-.022, .022, -.012)], aes(y = y, label = lab, colour = paste0(e, "_t")), hjust = 0, nudge_x = .012, size = TX, fontface = "bold", show.legend = FALSE) +
  annotate("text", x = .5, y = .2, hjust = 0, lineheight = .95, label = "Más alto, mejor.\nPor debajo de 0: peor\nque no medir a nadie", size = TX - .6, colour = GRIS) +
  scale_colour_manual(values = c(ESC, Todos = "#f47230", "Sexo y edad_t" = "#4a86cf", "Cuestionario con padres_t" = "#0d366b", Todos_t = "#d9581c"), guide = "none") + scale_x_continuous(labels = pct_u <- function(x) paste0(100 * x, " %"), limits = c(.1, .95), breaks = c(.2, .4, .6)) +
  labs(x = "Se mide a los chicos con probabilidad estimada mayor a…", y = "Beneficio neto") + E, h = 5.6)

bl <- L("t15_bloques.csv")[medida != "total"]
bl[, base := factor(base, c("ENNyS 2", "EMSE 2018", "Unidas"))]; bl[, medida := factor(medida, c("conductual", "socioeconómico"), c("Conducta", "Socioeconómico"))]
G("bloques", ggplot(bl, aes(valor, medida, colour = base)) + scale_y_discrete() + bandas(2) + geom_vline(xintercept = 0, colour = TINTA, linewidth = .5) +
  geom_pointrange(aes(xmin = li, xmax = ls, shape = sig_ic(li, ls), group = base), position = position_dodge(width = .7), linewidth = 1.4, size = 1, fill = "white", stroke = 1.5) + escala_sig() +
  scale_colour_manual(values = c("ENNyS 2" = "#2a78d6", "EMSE 2018" = "#f47230", "Unidas" = "#14213d"), name = NULL, breaks = c("ENNyS 2", "EMSE 2018", "Unidas")) + guides(colour = guide_legend(order = 1)) +
  scale_x_continuous(breaks = seq(-.6, .6, .2), labels = function(v) coma(v, 1)) +
  labs(x = "Puntos de devianza explicada (Shapley, IC 95 %)", y = NULL) + E + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA, size = 22)), h = 4.8)
cat("listo\n")
