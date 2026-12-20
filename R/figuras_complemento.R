# Figuras de la escalera socioeconómica y del complemento de adultos -------------
# Mismo estilo que figuras_diapo.R. Correr desde la raíz, después de los cuadernos 16 y 17.
suppressMessages({library(data.table); library(ggplot2); library(patchwork)})
options(OutDec = ",")
source("R/funciones.R")
L <- function(f) fread(file.path("outputs", f), encoding = "UTF-8")
E <- estilo_base(20) + theme(plot.margin = margin(6, 16, 6, 8), legend.title = element_blank(), legend.position = "top")
G <- function(n, g, w = 12, h = 5.4) ggsave(file.path("outputs", paste0("d_", n, ".png")), g, width = w, height = h, dpi = 200, device = ragg::agg_png, bg = "white")
coma <- function(x, d = 0) formatC(x, format = "f", digits = d, decimal.mark = ",")
pct <- function(x) paste0(x, " %")
TX <- 6.4
AZ <- c("#86b6ef", "#2a78d6", "#0d366b")

# 1. Escalera: ¿la asociación socioeconómica se achica al sumar conducta y padres?
es <- L("t16_escalera.csv")
ESC <- c("Solo sexo, edad y región", "+ conducta", "+ peso de los padres")
es[, `:=`(escalon = factor(sub("^([0-9])\\..*", "\\1", paso), 1:3, ESC),
          edad = factor(paste(grupo, "años"), rev(paste(c("2-5", "6-9", "10-17"), "años"))),
          factor = factor(factor, c("Ingreso más bajo", "Sin secundario completo", "Solo cobertura pública")))]
pd <- position_dodge(width = -.6)
G("escalera", ggplot(es, aes(dif, edad, colour = escalon, group = escalon)) + scale_y_discrete() + bandas(3) +
  geom_vline(xintercept = 0, linetype = 2, linewidth = .9, colour = "#14213d") +
  geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1.2, position = pd) + geom_point(aes(shape = sig_ic(li, ls)), size = 4, position = pd, fill = "white", stroke = 1.4) + escala_sig() + guides(colour = guide_legend(order = 1)) +
  facet_wrap(~factor) + scale_colour_manual(values = setNames(c("#a8b0bd", "#4f95e2", "#0d366b"), ESC)) +
  scale_x_continuous(breaks = c(-10, 0, 10), labels = c("-10", "0", "+10")) +
  labs(x = "Diferencia de probabilidad de exceso de peso (puntos)", y = NULL) +
  E + theme(legend.box = "vertical", legend.box.just = "left", legend.spacing.y = unit(2, "pt"), panel.grid.major.y = element_blank(), panel.spacing = unit(1.6, "lines"), axis.text.y = element_text(colour = TINTA)), h = 5.6)

# 2. El eslabón: nivel educativo -> obesidad de los adultos ---------------------
pa <- L("t16_padres.csv"); ad <- L("t17_adultos.csv")
pa[, educ := factor(ifelse(grepl("incompleto", educ), "Sin secundario\ncompleto", "Secundario\no más"), c("Sin secundario\ncompleto", "Secundario\no más"))]
pa[, quien := factor(quien, c("Madre", "Padre"), c("Madres", "Padres"))]
ad[, `:=`(educ = factor(educ, c("Hasta primario", "Secundario", "Superior"), c("Primario", "Secundario", "Superior")), quien = factor(sexo, c("Mujeres", "Varones")))]
COL <- c(Madres = "#2a78d6", Padres = "#eb6834", Mujeres = "#2a78d6", Varones = "#eb6834")
panel <- function(d, titulo) {
  d <- copy(d); d[, arriba := pct >= max(pct), by = educ]
  ggplot(d, aes(educ, pct, colour = quien, group = quien)) + geom_line(linewidth = 1.2) +
    geom_errorbar(aes(ymin = li, ymax = ls), width = .06, linewidth = 1) + geom_point(size = 4.5) +
    geom_text(aes(y = ifelse(arriba, ls, li), label = paste0(coma(pct), " %"), vjust = ifelse(arriba, -.5, 1.4),
                  hjust = ifelse(as.integer(educ) == 1, 1, ifelse(as.integer(educ) == nlevels(educ), 0, .5)),
                  x = as.integer(educ) + ifelse(as.integer(educ) == 1, -.05, ifelse(as.integer(educ) == nlevels(educ), .05, 0))),
              size = TX, fontface = "bold", show.legend = FALSE) +
    scale_colour_manual(values = COL) + scale_y_continuous(limits = c(10, 52), breaks = seq(10, 50, 10), labels = pct) +
    labs(x = NULL, y = NULL, title = titulo) + E + theme(plot.title = element_text(size = 19, face = "bold"), panel.grid.major.x = element_blank())
}
pint <- ad[1, 2 * pnorm(-abs(interaccion / interaccion_ee))]       # interacción educación x sexo (cuaderno 17)
G("eslabon", (panel(pa, "Padres de los chicos (ENNyS 2)") + labs(y = "Con obesidad")) +
  (panel(ad, "Todos los adultos (ENFR 2018)") + labs(subtitle = paste0("Gradiente distinto por sexo: p ", ifelse(pint < .001, "< 0,001", paste("=", coma(pint, 3))))) +
   theme(plot.subtitle = element_text(size = 16, colour = "#444444"))) +
  plot_layout(widths = c(2, 3)), h = 5.4)

# 3. ¿Edad o informante? 10-17 partido en 10-12 (responde un adulto) y 13-17 (responde el chico)
inf <- L("t18_informante.csv")[medida != "total"]
GR <- c("6-9 (responde un adulto)" = "6-9 años · contesta un adulto", "10-12 (responde un adulto)" = "10-12 años · contesta un adulto",
        "13-17 (responde el adolescente)" = "13-17 años · contesta el chico")
inf[, `:=`(g = factor(GR[grupo], unname(GR)), bl = factor(medida, rev(c("familiar", "socioeconómico", "conductual")), rev(c("Familia", "Socioeconómico", "Conducta"))))]
pd3 <- position_dodge(width = -.75)
G("informante", ggplot(inf, aes(valor, bl, colour = g, group = g)) + scale_y_discrete() + bandas(3) + geom_vline(xintercept = 0, colour = TINTA, linewidth = .6) +
  geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1.5, position = pd3) + geom_point(aes(shape = sig_ic(li, ls)), size = 4.6, position = pd3, fill = "white", stroke = 1.6) + escala_sig() + guides(colour = guide_legend(order = 1)) +
  geom_text(aes(x = ls, label = coma(valor, 1)), hjust = -.3, size = TX, colour = TINTA, position = pd3, show.legend = FALSE) +
  scale_colour_manual(values = c("#86b6ef", "#2a78d6", "#0d366b")) + scale_x_continuous(expand = expansion(mult = c(.03, .1)), labels = function(v) coma(v, 1)) +
  labs(x = "Puntos de devianza explicada (Shapley, IC 95 %)", y = NULL) +
  E + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA, size = 22), axis.text.x = element_text(size = 18),
            legend.direction = "vertical", legend.text = element_text(size = 19)), h = 6)

# 4. ¿ENNyS 2 y la UCA miden lo mismo? ----------------------------------------
# Porcentajes con IC 95 % y diferencia con p corregido por Holm (R/intervalos_extra.R)
u <- L("t20_uca_ic.csv")
NU <- c(sin_cobertura = "Sin cobertura de salud", hacinamiento = "Hacinamiento", saneamiento = "Saneamiento deficiente",
        pantalla = "Exceso de pantallas", sin_deporte = "Sin deporte", transferencia = "Recibe transferencia")
GU <- c("Condiciones del hogar: diferencias chicas", "Hábitos de los chicos: diferencias grandes")
u[, dif_abs := abs(dif)][, grupo := factor(GU[1 + (indicador %in% c("pantalla", "sin_deporte"))], GU)]; setorder(u, dif_abs)
u[, y := factor(NU[indicador], NU[indicador])]
u[, et := paste0(round(dif_abs), ifelse(p_holm < .05, "*", ""))]
ul <- rbind(u[, .(y, grupo, fuente = "ENNyS 2", p = ennys, li = ennys_li, ls = ennys_ls)], u[, .(y, grupo, fuente = "UCA", p = uca, li = uca_li, ls = uca_ls)])
G("uca", ggplot(ul, aes(p, y)) +
  geom_line(aes(group = y), colour = "#c5cad3", linewidth = 4) +
  geom_errorbarh(aes(xmin = li, xmax = ls, colour = fuente), height = .28, linewidth = 1.1) + geom_point(aes(colour = fuente), size = 6) +
  geom_text(data = u, aes(x = pmin(ennys_li, uca_li), y = y, label = pct(round(pmin(ennys, uca)))), hjust = 1.25, size = TX, colour = TINTA) +
  geom_text(data = u, aes(x = pmax(ennys_ls, uca_ls), y = y, label = pct(round(pmax(ennys, uca)))), hjust = -.25, size = TX, colour = TINTA) +
  geom_text(data = u, aes(x = 108, y = y, label = et), size = TX + .6, fontface = "bold", colour = TINTA) +
  geom_text(data = data.table(grupo = factor(GU[1], GU), y = factor(levels(u$y)[sum(u$grupo == GU[1])], levels(u$y))), aes(x = 108, y = y),
            label = "Diferencia (puntos)", vjust = -2.2, size = TX - 1.2, colour = "#666666") +
  geom_text(data = u[, .(y = factor(y[.N], levels(u$y))), by = grupo], aes(x = 8, y = y), label = GU, hjust = 0, vjust = -1.7,
            size = TX, fontface = "bold", colour = TINTA) +
  facet_grid(grupo ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = c("ENNyS 2" = "#2a78d6", UCA = "#eb6834")) + scale_x_continuous(limits = c(8, 112)) +
  scale_y_discrete(expand = expansion(add = c(.6, 1.1))) + coord_cartesian(clip = "off") +
  labs(x = NULL, y = NULL) + E +
  theme(panel.grid = element_blank(), panel.grid.major.y = element_blank(), panel.grid.major.x = element_blank(),
        axis.text.x = element_blank(), axis.text.y = element_text(colour = TINTA), axis.ticks = element_blank(),
        strip.placement = "outside", strip.background = element_blank(), panel.spacing = unit(1.4, "lines"),
        strip.text = element_blank()), h = 5.4)

# 5. Validación cruzada entre encuestas ----------------------------------------
x <- L("t07_externa.csv")
x[, caso := paste0("Aprende en ", entrena, "  →  se prueba en ", evalua)]
x[, `:=`(caso = factor(caso, rev(caso)), tipo = factor(ifelse(entrena == sub(" 2018", "", evalua), "Misma encuesta", "La otra encuesta"), c("Misma encuesta", "La otra encuesta")))]
G("externa", ggplot(x, aes(auc, caso, colour = tipo)) + geom_vline(xintercept = .5, linetype = 2, linewidth = 1, colour = TINTA) +
  geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1.8) + geom_point(size = 6) +
  geom_text(aes(x = ls, label = coma(auc, 2)), hjust = -.35, size = TX, colour = TINTA, show.legend = FALSE) +
  annotate("text", x = .503, y = 4.42, hjust = 0, label = "azar", size = TX - .6, colour = TINTA) +
  scale_colour_manual(values = c("#0d366b", "#f47230")) + scale_x_continuous(limits = c(.47, .72), breaks = c(.5, .6, .7), labels = function(v) coma(v, 1)) +
  labs(x = "AUC (IC 95 %)", y = NULL) + E + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA, size = 18)), h = 4.8)

# 6. Intervalo de predicción para un chico -------------------------------------
ic <- L("t06_intervalos_limites.csv")   # ver R/intervalos_limites.R
ic[, escenario := factor(escenario, rev(c("Sexo y edad", "Cuestionario sin padres", "Cuestionario con padres")))]
zonas <- data.table(x0 = c(-3, -2, 1, 2), x1 = c(-2, 1, 2, 4), z = c("Delgadez", "Peso normal", "Sobrepeso", "Obesidad"),
                    col = c("#e8ecf2", "#ffffff", "#fdeedd", "#f9d9c3"))
G("intervalos", ggplot(ic) + geom_rect(data = zonas, aes(xmin = x0, xmax = x1, ymin = .4, ymax = 3.9), fill = zonas$col) +
  geom_vline(xintercept = c(-2, 1, 2), colour = "#9aa3af", linewidth = .5) +
  geom_text(data = zonas, aes(x = (x0 + x1) / 2, y = 3.68, label = z), size = TX, colour = TINTA, fontface = "bold") +
  geom_errorbarh(aes(xmin = lo, xmax = hi, y = as.integer(escenario)), height = .32, linewidth = 2.2, colour = "#2a78d6") +
  geom_text(aes(x = lo, y = as.integer(escenario), label = coma(lo, 1)), hjust = 1.25, size = TX, colour = TINTA) +
  geom_text(aes(x = hi, y = as.integer(escenario), label = coma(hi, 1)), hjust = -.25, size = TX, colour = TINTA) +
  scale_x_continuous(limits = c(-3, 4), breaks = -3:4, expand = c(0, 0)) + scale_y_continuous(breaks = 1:3, labels = levels(ic$escenario), limits = c(.4, 3.9), expand = c(0, 0)) +
  labs(x = "Puntaje z de IMC para la edad", y = NULL) + E + theme(panel.grid = element_blank(), axis.text.y = element_text(colour = TINTA)), h = 4.8)

# 7. Adultos: ¿el gradiente educativo resiste el ajuste? (R/adultos_ajuste.R) ------
aj <- L("t20_adultos_ajuste.csv")
MOD <- c("Edad y región", "+ ingreso, cobertura y hábitos")
aj[, `:=`(modelo = factor(modelo, MOD), sexo = factor(sexo, c("Mujeres", "Varones")),
          educ = factor(paste(educ, "vs. hasta primario"), rev(c("Secundario vs. hasta primario", "Superior vs. hasta primario"))))]
pint <- unique(aj[, .(modelo, p_interaccion)]); fp <- function(p) ifelse(p < .001, "< 0,001", paste("=", coma(p, 3)))
sub_int <- paste0("Superior vs. primario, mujeres frente a varones: p ", fp(pint$p_interaccion[1]), " (edad y región) y p ", fp(pint$p_interaccion[2]), " (con ingreso y hábitos)")
aj[, y := as.integer(educ) + ifelse(modelo == MOD[1], .17, -.17)]
G("adultos_ajuste", ggplot(aj, aes(dif, y, colour = modelo)) + bandas(2) + geom_vline(xintercept = 0, colour = TINTA, linewidth = .6) +
  geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1.6) + geom_point(aes(shape = sig_ic(li, ls)), size = 4.6, fill = "white", stroke = 1.6) + escala_sig() + guides(colour = guide_legend(order = 1)) +
  geom_text(aes(x = ls, label = coma(dif, 1)), hjust = -.3, size = TX - .6, colour = TINTA, show.legend = FALSE) +
  scale_y_continuous(breaks = 1:2, labels = levels(aj$educ), expand = expansion(add = .35)) +
  facet_wrap(~sexo, ncol = 1) + scale_colour_manual(values = setNames(c("#86b6ef", "#0d366b"), MOD)) +
  scale_x_continuous(breaks = seq(-20, 10, 5), labels = function(v) ifelse(v > 0, paste0("+", v), v), expand = expansion(mult = c(.03, .08))) +
  labs(x = "Diferencia de obesidad, en puntos porcentuales (IC 95 %)", y = NULL, subtitle = sub_int) +
  E + theme(legend.box = "vertical", legend.box.just = "left", legend.spacing.y = unit(2, "pt"), panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA, size = 18), strip.text = element_text(size = 20),
            plot.subtitle = element_text(size = 16, colour = "#444444")), h = 5.8)
print(unique(aj[, .(modelo, p_interaccion)]))
