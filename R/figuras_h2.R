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

# 1. Aporte de cada bloque: solo contra único -----------------------------------
if (file.exists("outputs/t13_bloques.csv")) {
  b <- L("t13_bloques.csv"); tit <- readLines("outputs/titulos.txt", encoding = "UTF-8")
  s <- b[region == "País" & grepl("^(solo|unico)_", medida)]
  s[, `:=`(tipo = sub("_.*", "", medida), bl = sub("^[a-z]+_", "", medida))]
  s <- dcast(s, grupo + bl ~ tipo, value.var = c("valor", "li", "ls"))
  s[, `:=`(bloque = factor(ROTULO[bl], ROTULO), grupo = factor(grupo, rev(names(EDAD))))]
  # cada medida con su IC 95 %, una arriba de la otra
  g <- ggplot(s, aes(y = as.integer(grupo))) + bandas(3) + geom_vline(xintercept = 0, colour = GRIS, linewidth = .5) +
    geom_linerange(aes(xmin = li_solo, xmax = ls_solo, y = as.integer(grupo) + .15), colour = "#257de0", linewidth = 1) +
    geom_linerange(aes(xmin = li_unico, xmax = ls_unico, y = as.integer(grupo) - .15), colour = "#0d366b", linewidth = 1) +
    geom_point(aes(x = valor_solo, y = as.integer(grupo) + .15, shape = "Solo ese bloque (sin los otros)", fill = paste("solo", sig_ic(li_solo, ls_solo))), size = 4, colour = "#257de0", stroke = 1.6) +
    geom_point(aes(x = valor_unico, y = as.integer(grupo) - .15, shape = "Lo que agrega a los otros dos", fill = paste("unico", sig_ic(li_unico, ls_unico))), size = 4.4, colour = "#0d366b", stroke = 1.6) +
    scale_fill_manual(values = c("solo TRUE" = "#257de0", "solo FALSE" = "white", "unico TRUE" = "#0d366b", "unico FALSE" = "white"), breaks = c("unico TRUE", "unico FALSE"),
                      labels = c("IC excluye el 0", "IC incluye el 0"), name = NULL) +
    guides(shape = guide_legend(order = 1, override.aes = list(colour = c("#0d366b", "#257de0"), fill = c("#0d366b", "#257de0"))),
           fill = guide_legend(order = 2, override.aes = list(shape = 21, colour = TINTA, fill = c(TINTA, "white")))) +
    scale_y_continuous(breaks = 1:3, labels = levels(s$grupo)) +
    scale_shape_manual(values = c("Solo ese bloque (sin los otros)" = 22, "Lo que agrega a los otros dos" = 21), breaks = c("Lo que agrega a los otros dos", "Solo ese bloque (sin los otros)"), name = NULL) + facet_wrap(~bloque) +
    labs(title = tit[3], subtitle = "Puntos de devianza explicada: cada bloque por separado, y lo que se pierde al quitarlo del modelo completo",
         x = NULL, y = "Edad (años)", caption = paste("La distancia entre los dos puntos es información que también está en los otros bloques.", FUENTE)) + estilo + theme(legend.box = "vertical", legend.box.just = "left", legend.spacing.y = unit(2, "pt"))
  guardar("h2_solo_unico.png", g, h = 4.8)
}

# 2. Curvas de crecimiento frente a la referencia OMS -----------------------------
base <- readRDS("outputs/base_modelo.rds"); d <- base$datos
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

# 3. Clima, GAM y mapa -------------------------------------------------------------
o <- L("t09_asociaciones.csv")
o[, aj := factor(ajuste, c("sexo y edad", "además región e ingreso"))]
vs <- unique(o$variable); o[, y := match(variable, rev(vs)) + ifelse(as.integer(aj) == 1, .16, -.16)]
bonito <- c(temperatura = "Temperatura", amplitud = "Amplitud térmica", lluvia = "Lluvia", humedad = "Humedad",
            radiacion = "Radiación solar", viento = "Viento", altura = "Altura")
et <- rev(vs); et <- ifelse(et %in% names(bonito), bonito[et], et)
g <- ggplot(o, aes(razon_odds, y, colour = aj)) + bandas(length(vs), log = TRUE) + geom_vline(xintercept = 1, colour = TINTA, linewidth = .5) +
  geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1) + geom_point(aes(shape = sig_ic(li, ls, 1)), size = 3.2, fill = "white", stroke = 1.3) + escala_sig(1) + guides(colour = guide_legend(order = 1)) + scale_x_log10() +
  scale_colour_manual(values = c("#86b6ef", "#0d366b"), name = "Ajustado por") + scale_y_continuous(breaks = seq_along(vs), labels = unname(et)) +
  labs(title = "Ninguna variable del clima muestra una asociación firme", x = "Razón de chances de exceso de peso por un desvío del clima", y = NULL,
       caption = "Barras: intervalo del 95 %. Clima de NASA POWER en 94 departamentos; peso de ENNyS 2.") +
  estilo + theme(panel.grid.major.y = element_blank(), panel.grid.minor.y = element_blank())
guardar("h2_clima_or.png", g, h = 5.4)

if (file.exists("outputs/t08_curvas.csv") && file.exists("outputs/t08_seleccion.csv")) {
  # Nueve curvas: en cada bloque, las tres variables con curva de mayor importancia en el boosting
  # (regla de notebooks/08_gam.qmd). Una columna por bloque; las filas siguen el orden de importancia.
  pa <- L("t08_curvas.csv"); se <- L("t08_seleccion.csv")
  nom <- c(imc_madre = "IMC de la madre", imc_padre = "IMC del padre", talla_madre = "Talla de la madre (cm)",
           SD_CANT_MIEMBROS = "Integrantes del hogar", hacinamiento = "Personas por cuarto", ingreso_uc_imputado = "Ingreso por adulto ($)",
           dias_desayuno = "Días que desayuna", dias_merienda = "Días que merienda", min_HO = "Actividad en el hogar (min por día)")
  rot <- c(familiar = "Familiar", socioeconómico = "Socioeconómico", conductual = "Conductual")
  se[, `:=`(rk = seq_len(.N), nombre = ifelse(variable %in% names(nom), nom[variable], variable)), by = bloque]
  se <- se[order(rk, match(bloque, names(rot)))][, et := paste0(rot[bloque], " · ", nombre)]
  pa[grepl("^(frec_|min_)", variable), x := expm1(x)]   # el modelo las usa en logaritmo
  pa <- merge(pa, se[, .(variable, bloque, et)], by = "variable"); pa[, et := factor(et, se$et)]
  cols <- setNames(BLOQUE[names(rot)], rot)
  pa[, bl := rot[bloque]]
  g <- ggplot(pa, aes(x, efecto, colour = bl, fill = bl)) + geom_hline(yintercept = 0, colour = TINTA, linewidth = .4, linetype = "dashed") +
    geom_ribbon(aes(ymin = li, ymax = ls), alpha = .2, colour = NA) + geom_line(linewidth = 1.3) +
    facet_wrap(~et, scales = "free_x", ncol = 3, labeller = label_wrap_gen(30)) +
    scale_colour_manual(values = cols, guide = "none") + scale_fill_manual(values = cols, guide = "none") +
    scale_x_continuous(n.breaks = 4) + scale_y_continuous(breaks = c(-1, 0, 1)) + coord_cartesian(ylim = c(-1.6, 1.8)) +
    labs(title = "Solo el IMC de los padres tiene un efecto marcado", x = NULL, y = "Efecto parcial (logit)",
         caption = paste("GAM con curvas penalizadas. Tres variables continuas por bloque, las de mayor importancia en el boosting, salvo posibles consecuencias del peso (bebidas light). Banda: IC 95 % bootstrap de Rao-Wu, sin descontar la selección de variables.", FUENTE)) + estilo_base(13)
  guardar("h2_gam.png", g, w = 14, h = 6.9)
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
