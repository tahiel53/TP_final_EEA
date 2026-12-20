# Estilo común de todas las figuras ---------------------------------------------------
# Se carga desde R/funciones.R, así que los cuadernos, la presentación y R/figuras_h2.R
# comparten tema, paleta y fuente. Paleta: azul, naranja y aguamarina validadas para
# daltonismo (las tres primeras); rampa de azules para lo ordenado (por ejemplo la edad).
suppressMessages(library(ggplot2))
TINTA <- "#191919"; GRIS <- "#666666"; LINEA <- "#e6e6e3"
PALETA <- c("#2a78d6", "#f47230", "#00b894", "#6a4ce2", "#ee7fac", "#f2a600")
EDAD <- c("2-5" = "#86b6ef", "6-9" = "#2a78d6", "10-17" = "#0d366b")
BLOQUE <- c(familiar = "#257de0", socioeconómico = "#f47230", conductual = "#00b894")
AZUL_BAJO <- "#eef5fd"; AZUL_ALTO <- "#0d366b"

# Segoe UI si está instalada (Windows); si no, Arial. Pedir una fuente que no existe hace que el
# sistema elija otra, y en macOS la negrita de ese reemplazo hace caer a R al guardar con ragg.
FUENTE_GRAF <- if (requireNamespace("systemfonts", quietly = TRUE) &&
                   grepl("segoe", tolower(systemfonts::match_fonts("Segoe UI")$path))) "Segoe UI" else "Arial"
estilo_base <- function(base = 15) theme_minimal(base_size = base, base_family = FUENTE_GRAF) +
  theme(text = element_text(colour = TINTA), axis.text = element_text(colour = GRIS), panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = LINEA, linewidth = .4), legend.position = "top", legend.justification = "left",
        legend.margin = margin(0, 0, 0, 0), plot.title = element_text(face = "bold", size = base + 4), plot.title.position = "plot",
        plot.subtitle = element_text(colour = GRIS, size = base - 2, margin = margin(b = 10)),
        plot.caption = element_text(colour = GRIS, size = base - 4.5, hjust = 0), plot.caption.position = "plot",
        strip.text = element_text(face = "bold", hjust = 0, size = base - 1), plot.margin = margin(14, 18, 10, 14),
        palette.colour.discrete = PALETA, palette.fill.discrete = PALETA,
        palette.colour.continuous = c(AZUL_BAJO, AZUL_ALTO), palette.fill.continuous = c(AZUL_BAJO, AZUL_ALTO))
estilo <- estilo_base(15)
# Bandas grises alternadas detrás de las filas de un gráfico de puntos horizontal, para ver a qué
# categoría pertenece cada punto. n: cantidad de filas (posiciones 1..n); se pinta la de arriba y una sí, una no.
# log = TRUE si el eje x es logarítmico (ahí el borde izquierdo es 0, porque -Inf no existe en esa escala).
FONDO_BANDA <- "#edf0f4"
bandas <- function(n, log = FALSE) annotate("rect", xmin = if (log) 0 else -Inf, xmax = Inf, ymin = seq(n, 1, -2) - .5, ymax = seq(n, 1, -2) + .5, fill = FONDO_BANDA)
tema <- estilo_base(13)           # para los cuadernos, con figuras más chicas

# gráficos en un dispositivo que dibuja bien la fuente
if (requireNamespace("ragg", quietly = TRUE)) {
  ggsave <- function(..., device = ragg::agg_png, bg = "white") ggplot2::ggsave(..., device = device, bg = bg)
  if (requireNamespace("knitr", quietly = TRUE)) knitr::opts_chunk$set(dev = "ragg_png", dpi = 150)
}

# Contorno de las provincias (R/mapa.R lo arma desde la capa del IGN) -------------------
mapa_arg <- function(relleno = "#f4f4f1", borde = "#c4c4bc") {
  f <- c("data/raw/mapa/provincias_simplificado.csv", "../data/raw/mapa/provincias_simplificado.csv")
  f <- f[file.exists(f)][1]; if (is.na(f)) stop("Falta data/raw/mapa/provincias_simplificado.csv: correr R/mapa.R")
  m <- data.table::fread(f, encoding = "UTF-8")
  geom_polygon(data = m, aes(lon, lat, group = grupo), fill = relleno, colour = borde, linewidth = .3, inherit.aes = FALSE)
}
# Significancia en los gráficos de puntos con IC: punto lleno si el IC excluye la referencia
# (0 en diferencias y aportes, 1 en razones de chances), vacío si la incluye. El vacío va relleno
# de blanco (fill = "white" en la capa) para que tape la línea del intervalo.
sig_ic <- function(li, ls, ref = 0) factor(li > ref | ls < ref, c(TRUE, FALSE))
escala_sig <- function(ref = 0, leyenda = TRUE, orden = 2) list(
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21), breaks = c("TRUE", "FALSE"), name = NULL,
                     labels = paste0("IC ", c("excluye", "incluye"), " el ", ref), guide = if (leyenda) "legend" else "none"),
  if (leyenda) guides(shape = guide_legend(order = orden, override.aes = list(colour = TINTA, fill = "white", linetype = 0, linewidth = 0))))
