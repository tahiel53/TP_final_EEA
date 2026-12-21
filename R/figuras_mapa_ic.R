# Mapa de la probabilidad estimada con la incertidumbre de cada departamento (Fig. 27 con intervalos).
# Lee outputs/t11_mapa_ic.csv (lo genera R/mapa_incertidumbre.R, desde notebooks/). Correr desde la raíz.
suppressMessages({library(data.table); library(ggplot2); library(patchwork)})
options(OutDec = ",")
source("R/funciones.R")
estilo <- estilo_base(18)
m <- fread("outputs/t11_mapa_ic.csv", encoding = "UTF-8")
mapa <- ggplot(m, aes(lon, lat)) + mapa_arg() + geom_point(aes(fill = riesgo, size = n), shape = 21, colour = TINTA, stroke = .25) +
  scale_fill_gradient(low = AZUL_BAJO, high = AZUL_ALTO, name = "Probabilidad\nestimada (%)") + scale_size_area(max_size = 6, name = "Chicos") +
  coord_quickmap(xlim = c(-74, -53), ylim = c(-56, -21)) + labs(x = NULL, y = NULL, title = "Estimación") +
  estilo + theme(axis.text = element_blank(), panel.grid.major = element_blank(), legend.position = "left", legend.title.position = "top",
                 plot.title = element_text(face = "bold", size = 20))
ic <- ggplot(m, aes(riesgo, lat)) +
  geom_linerange(aes(xmin = li, xmax = ls), orientation = "y", colour = "#86b6ef", linewidth = .9, alpha = .8) +
  geom_point(aes(size = n), colour = AZUL_ALTO, alpha = .85) + scale_size_area(max_size = 4, guide = "none") +
  scale_x_continuous(limits = c(40, 80), breaks = c(40, 50, 60, 70, 80), labels = function(v) paste0(v, " %")) +
  scale_y_continuous(limits = c(-56, -21), breaks = c(-50, -40, -30), labels = c("50° S", "40° S", "30° S")) +
  labs(x = "Probabilidad estimada (IC 95 %)", y = NULL, title = "Intervalo por departamento") + estilo +
  theme(panel.grid.major.y = element_blank(), plot.title = element_text(face = "bold", size = 20))
g <- mapa + ic + plot_layout(widths = c(1.15, 1))
ggsave("outputs/h2_mapa_ic.png", g, width = 12 * .85, height = 7.2 * .85, dpi = 200, device = ragg::agg_png, bg = "white")
cat("listo: outputs/h2_mapa_ic.png\n")
