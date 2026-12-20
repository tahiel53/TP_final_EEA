# Contornos de las provincias, simplificados ---------------------------------------
# Fuente: Instituto Geográfico Nacional (IGN), capa "provincia", servicio WFS
# https://wms.ign.gob.ar/geoserver/ign/ows?service=WFS&version=1.0.0&request=GetFeature&typeName=ign:provincia&outputFormat=application/json
# El archivo original pesa 112 MB y no se sube al repositorio: se guarda solo la versión simplificada.
# Uso: Rscript R/mapa.R <ruta del geojson original>   (desde la raíz)
suppressMessages({library(jsonlite); library(data.table)})
arg <- commandArgs(TRUE); ruta <- if (length(arg)) arg[1] else "data/raw/mapa/provincias_ign.geojson"
TOL <- 0.005  # grados, unos 500 m

# Douglas-Peucker iterativo
simplificar <- function(x, y, tol) {
  n <- length(x); if (n < 4) return(seq_len(n))
  keep <- logical(n); keep[c(1, n)] <- TRUE; pila <- list(c(1, n))
  while (length(pila)) {
    s <- pila[[length(pila)]]; pila[[length(pila)]] <- NULL; a <- s[1]; b <- s[2]; if (b - a < 2) next
    i <- (a + 1):(b - 1); dx <- x[b] - x[a]; dy <- y[b] - y[a]; L <- sqrt(dx^2 + dy^2)
    dist <- if (L == 0) sqrt((x[i] - x[a])^2 + (y[i] - y[a])^2) else abs(dy * (x[i] - x[a]) - dx * (y[i] - y[a])) / L
    k <- which.max(dist); if (dist[k] > tol) { m <- i[k]; keep[m] <- TRUE; pila[[length(pila) + 1]] <- c(a, m); pila[[length(pila) + 1]] <- c(m, b) }
  }
  which(keep)
}
g <- fromJSON(ruta, simplifyVector = FALSE)
filas <- list(); id <- 0
for (f in g$features) {
  nom <- f$properties[[intersect(c("nam", "fna", "nombre", "provincia"), names(f$properties))[1]]]
  for (poli in f$geometry$coordinates) for (anillo in poli[1]) {   # solo el borde exterior
    m <- matrix(unlist(anillo), ncol = 2, byrow = TRUE)
    if (min(m[, 1]) < -74 || max(m[, 1]) > -53 || max(m[, 2]) > -21 || min(m[, 2]) < -56) next
    k <- simplificar(m[, 1], m[, 2], TOL); if (length(k) < 4) next
    id <- id + 1; filas[[id]] <- data.table(provincia = nom, grupo = id, orden = seq_along(k), lon = m[k, 1], lat = m[k, 2])
  }
}
out <- rbindlist(filas); dir.create("data/raw/mapa", FALSE, TRUE)
fwrite(out, "data/raw/mapa/provincias_simplificado.csv")
cat(uniqueN(out$provincia), "provincias,", uniqueN(out$grupo), "polígonos,", nrow(out), "puntos\n"); print(sort(unique(out$provincia)))
