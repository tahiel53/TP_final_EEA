# Clima por departamento ------------------------------------------------------
# Centroides: API georef (datos.gob.ar). Climatología 2001-2020: NASA POWER.
# Solo se envían coordenadas de departamentos; ningún dato de personas.
suppressMessages({library(data.table); library(jsonlite)})
g <- fromJSON("https://apis.datos.gob.ar/georef/api/departamentos?max=600&campos=id,nombre,provincia.nombre,centroide.lat,centroide.lon")$departamentos
g <- data.table(dpto = g$id, departamento = g$nombre, provincia = g$provincia$nombre, lat = g$centroide$lat, lon = g$centroide$lon)

enc <- fread("data/raw/ennys2/ENNyS2_encuesta.csv", select = c("UPM", "Edadm"))[Edadm >= 24 & Edadm < 216]
enc <- enc[as.numeric(UPM) >= 1e7][, dpto := substr(sprintf("%09.0f", as.numeric(UPM)), 1, 5)]
pedir <- unique(enc$dpto)
cat("departamentos en la encuesta:", length(pedir), " encontrados en georef:", sum(pedir %in% g$dpto), "\n")
print(setdiff(pedir, g$dpto))
# la encuesta numera las comunas de CABA de 02001 a 02015 y georef usa otros códigos: para el clima son el mismo punto
caba <- setdiff(pedir[substr(pedir, 1, 2) == "02"], g$dpto)
g <- rbind(g[dpto %in% pedir], data.table(dpto = caba, departamento = "CABA", provincia = "CABA", lat = -34.61, lon = -58.44))

vars <- c("T2M", "T2M_MAX", "T2M_MIN", "PRECTOTCORR", "RH2M", "ALLSKY_SFC_SW_DWN", "WS2M")
meses <- c("JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC", "ANN")
una <- function(i) {
  u <- sprintf("https://power.larc.nasa.gov/api/temporal/climatology/point?parameters=%s&community=AG&longitude=%.4f&latitude=%.4f&format=JSON",
               paste(vars, collapse = ","), g$lon[i], g$lat[i])
  j <- NULL; for (k in 1:3) { j <- tryCatch(fromJSON(u), error = function(e) NULL); if (!is.null(j)) break; Sys.sleep(5) }
  if (is.null(j)) return(NULL)
  p <- j$properties$parameter
  rbindlist(lapply(vars, function(v) data.table(dpto = g$dpto[i], variable = v, mes = meses, valor = unlist(p[[v]][meses]))))[
    , altura := j$geometry$coordinates[3]]
}
cl <- rbindlist(lapply(seq_len(nrow(g)), una))
fwrite(g, "data/raw/clima/departamentos.csv"); fwrite(cl, "data/raw/clima/nasa_power_climatologia.csv")
cat("con clima:", uniqueN(cl$dpto), "de", nrow(g), "\n"); print(cl[mes == "ANN", .(min = min(valor), mediana = median(valor), max = max(valor)), variable])
