# Base unificada ENNyS 2 + EMSE 2018 ------------------------------------------
# Una fila por chico. Solo entran las variables que las dos encuestas preguntan de forma comparable.
# Se corre desde notebooks/ (igual que curado_completo.R). Requiere `curada` (ver curado_completo.R).
#
# Qué NO se puede unificar, y por qué:
#  - EMSE solo cubre 13 a 17 años; de 2 a 12 años hay solo ENNyS 2.
#  - EMSE no tiene peso ni talla de la madre y del padre, ni ingreso, ni región (el archivo público
#    solo dice "AG"): el bloque familiar y el territorio quedan solo en ENNyS 2.
#  - El peso y la talla de EMSE son declarados por el estudiante; los de ENNyS 2 se midieron.

unificar <- function(d = curada, e = NULL) {
  if (is.null(e)) e <- fread("../data/raw/emse/EMSE_DatosAbiertos.csv")
  e <- e[q1 %in% 3:7 & !is.na(q2) & !is.na(qnowtg)]          # 13 a 17 años con peso y talla declarados
  sec <- function(a) as.numeric(a >= 4)                       # secundario completo o más (códigos 4 a 6)
  em <- e[, .(fuente = "EMSE 2018", id = paste0("E", record), edad = q1 + 10, sexo_fem = as.numeric(q2 == 2),
              fruta_diaria = as.numeric(q61 >= 4), verdura_diaria = as.numeric(q62 >= 4),
              gaseosa_diaria = as.numeric(q63 >= 4), snacks_semanal = as.numeric(q64 >= 2),
              sedentario_3h = as.numeric(q52 >= 3), sedentario_3h_alt = as.numeric(q52 >= 3),
              padres_secundario = { a <- fifelse(q59 == 7, NA_integer_, q59); b <- fifelse(q60 == 7, NA_integer_, q60)
                                    m <- pmax(a, b, na.rm = TRUE); ifelse(is.infinite(m), NA_real_, sec(m)) },
              exceso = as.integer(qnowtg == 1), peso = weight, estrato = paste0("E", stratum),
              upm = paste0("E", stratum, "_", psu))]
  en <- d[edad >= 2, .(fuente = "ENNyS 2", id = paste0("N", id), edad = floor(edad),
              sexo_fem = as.numeric(sexo == "mujer"),
              fruta_diaria = as.numeric(frec_fruta >= 7), verdura_diaria = as.numeric(frec_verdura >= 7),
              gaseosa_diaria = as.numeric(frec_bebidas_azuc >= 7), snacks_semanal = as.numeric(frec_copetin >= 1),
              sedentario_3h = as.numeric(horas_sedentarias >= 3), sedentario_3h_alt = as.numeric(horas_sedentarias_sin_juego >= 3),
              padres_secundario = fifelse(is.na(Nivel_educacion_total), NA_real_,
                                          as.numeric(grepl("completo o", Nivel_educacion_total))),
              exceso = as.integer(exceso), peso = peso, estrato = paste0("N", estrato), upm = paste0("N", upm))]
  u <- rbind(en, em)
  u[, peso := peso / mean(peso), by = fuente]                  # cada encuesta pesa según su tamaño
  u[, grupo := cut(edad, c(1, 5, 9, 17), labels = c("2-5", "6-9", "10-17"))]
  u
}

HARMONIZADAS <- list(socioeconómico = "padres_secundario",
                     conductual = c("fruta_diaria", "verdura_diaria", "gaseosa_diaria", "snacks_semanal", "sedentario_3h"))
