# Curado completo de ENNyS 2 (2 a 17 años) ------------------------------------
# Recorre las 1830 columnas. Cada una queda con una decisión y un motivo en
# outputs/inventario_variables.csv; las que entran se armonizan entre el
# cuestionario de 2-12 (C2) y el de 13-17 (C3).
suppressMessages(library(data.table))
source("../R/funciones.R")

crudo <- fread("../data/raw/ennys2/ENNyS2_encuesta.csv", encoding = "UTF-8", na.strings = c("", "NA"))
etiq <- fread("../data/raw/ennys2/ennys2_variables.csv", encoding = "Latin-1", header = FALSE)
# Sin adolescentes que declaran embarazo (C3_SGA_1_6): en ellas el IMC no mide exceso de peso
r <- crudo[Edadm >= 24 & Edadm < 216 & !is.na(ZIMCE) & is.na(Alerta_IMC) & !(C3_SGA_1_6 %in% "Sí")]
adol <- r$E_CUEST == "13 a 17 años"

# Conversión de una columna -----------------------------------------------------
NS <- c("NS/NC", "NS/NR", "Ns/Nc", "Ns/Nr", "NS / NR", "Ignorado", "99", "999", "9999")
ORDEN <- c("Nunca" = 0, "Ningún día" = 0, "Algún día" = 1, "A veces" = 1, "Algunas veces" = 1,
           "Frecuentemente" = 2, "Casi siempre" = 2, "Casi todos los días" = 2, "Siempre" = 3, "Todos los días" = 3,
           "No" = 0, "Si" = 1, "Sí" = 1)
convertir <- function(x) {
  if (is.numeric(x)) { x[x %in% c(99, 999, 9999)] <- NA; return(x) }
  x <- as.character(x); x[x %in% NS] <- NA
  u <- unique(x[!is.na(x)])
  if (!length(u)) return(rep(NA_real_, length(x)))
  if (all(u %in% names(ORDEN))) return(unname(ORDEN[x]))
  n <- suppressWarnings(as.numeric(u))
  if (!anyNA(n)) return(as.numeric(x))
  raras <- names(which(table(x) < 0.01 * length(x)))
  x[x %in% raras] <- "Otra"
  factor(x)
}
# une la columna de 2-12 con la de 13-17 (o toma la única que exista)
une <- function(c2 = NULL, c3 = NULL) {
  a <- if (is.null(c2)) rep(NA_character_, nrow(r)) else as.character(r[[c2]])
  b <- if (is.null(c3)) rep(NA_character_, nrow(r)) else as.character(r[[c3]])
  fifelse(adol, b, a)
}

X <- list(); origen <- list(); familia <- list()
poner <- function(nombre, valor, cols, fam) {
  X[[nombre]] <<- valor; origen[[nombre]] <<- cols; familia[[nombre]] <<- fam
}
directa <- function(col, fam, nombre = col) poner(nombre, convertir(r[[col]]), col, fam)
par23 <- function(nombre, c2, c3, fam) poner(nombre, convertir(une(c2, c3)), c(c2, c3), fam)

## 1. Demografía y contexto
poner("sexo", factor(r$antropo_sex), "antropo_sex", "demografía")
poner("edad", r$Edadm / 12, "Edadm", "demografía")
poner("corte_oms", as.numeric(r$Edadm >= 60), "Edadm", "demografía")
for (v in c("region", "vacaciones", "Calendario")) directa(v, "demografía")
directa("C2_VINCULO", "demografía", "respondente")

## 2. Nivel socioeconómico del hogar
for (v in c("ingreso_uc_imputado", "SD_28_imputado", "IngHog_UC_QUINT_imp", "Cobertura_salud",
            "Nivel_educacion_total", "SD_CANT_MIEMBROS")) directa(v, "socioeconómico")

## 3. Composición del hogar, a partir de las fichas de cada miembro (M01 a M10)
miembros <- sprintf("M%02d_", 1:10)
miembros <- miembros[paste0(miembros, "SD_4") %in% names(r)]
matr <- function(s) sapply(miembros, function(m) as.character(r[[paste0(m, s)]]))
edades <- apply(matr("SD_4"), 2, as.numeric)
poner("menores_6", rowSums(edades < 6, na.rm = TRUE), paste0(miembros, "SD_4"), "hogar")
poner("menores_18", rowSums(edades < 18, na.rm = TRUE), paste0(miembros, "SD_4"), "hogar")
poner("adultos", rowSums(edades >= 18, na.rm = TRUE), paste0(miembros, "SD_4"), "hogar")
poner("adultos_que_trabajan", rowSums(edades >= 18 & matrix(matr("SD_19") %in% "Sí", nrow(r)), na.rm = TRUE),
      paste0(miembros, "SD_19"), "hogar")
directa("M01_SD_4", "hogar", "jefe_edad"); directa("M01_SD_3", "hogar", "jefe_sexo")
directa("M01_SD_19", "hogar", "jefe_trabaja"); directa("M01_SD_21", "hogar", "jefe_categoria")
directa("M01_SD_16", "hogar", "jefe_nivel_educ"); directa("M01_SD_12", "hogar", "jefe_pais")
directa("M01_SD_10", "hogar", "jefe_indigena")

## 4. Vivienda
for (v in intersect(paste0("SD_3_", c(1:4, "5_O1", 6:15)), names(r))) directa(v, "vivienda")
poner("hacinamiento", r$SD_CANT_MIEMBROS / pmax(suppressWarnings(as.numeric(r$SD_3_14)), 1),
      c("SD_CANT_MIEMBROS", "SD_3_14"), "vivienda")

## 5. Asistencia, programas y compras
for (v in c("SD_5_1", paste0("T_SD_5_1_", 1:5), paste0("T_SD_29_", c(1, 2, 3, 9, 12, 13, 14, 15, 18)),
            "SD_MIEMBRO_SORTEADO_SD_25", paste0("SD_6_3_", 1:4, "_O1"))) directa(v, "asistencia y compras")

## 6. Madre y padre (peso y talla informados)
num <- function(v) suppressWarnings(as.numeric(v))
medida <- function(c2, c3, lo, hi) { v <- num(une(c2, c3)); v[v < lo | v > hi] <- NA; v }
for (q in list(c("madre", 4, 5), c("padre", 6, 7))) {
  cp <- paste0(c("C2_A_8_", "C3_AAPC_8_"), q[2]); ct <- paste0(c("C2_A_8_", "C3_AAPC_8_"), q[3])
  p <- medida(cp[1], cp[2], 30, 220); t <- medida(ct[1], ct[2], 120, 215)
  b <- p / (t / 100)^2; b[b < 14 | b > 65] <- NA
  poner(paste0("imc_", q[1]), b, c(cp, ct), "madre y padre")
  poner(paste0("talla_", q[1]), t, ct, "madre y padre")
}

## 7. Alimentación
veces <- function(v) fcase(grepl("^Nunca", v), 0, grepl("veces al mes|vez al mes", v), 0.5,
  grepl("^1 vez por semana", v), 1, grepl("^2 a 4", v), 3, grepl("^5 a 6", v), 5.5, grepl("^1 vez al d", v), 7,
  grepl("2 y 3 veces al d", v), 17.5, grepl("4 y 5 veces al d", v), 31.5, grepl("^6 veces", v), 42)
alimentos <- c("lacteos", "fruta", "verdura", "harinas", "integrales", "fiambres", "carnes", "pescado", "aceites",
               "frutos_secos", "copetin", "golosinas", "pasteleria", "congelados", "bebidas_light", "bebidas_azuc", "agua")
for (i in 1:17) {
  cs <- paste0(c("T_C2_FCA_6_1_", "T_C3_FCA_6_1_"), i)
  poner(paste0("frec_", alimentos[i]), veces(une(cs[1], cs[2])), cs, "alimentación")
}
for (i in 1:4) par23(c("dias_desayuno", "dias_almuerzo", "dias_merienda", "dias_cena")[i],
                     paste0("C2_HAC_5_1_", i), paste0("C3_HAC_5_1_", i), "alimentación")
par23("entre_comidas", "C2_HAC_5_1_5", "C3_HAC_5_1_5", "alimentación")
par23("comidas_fuera", "C2_HAC_5_1_7", "C3_HAC_5_1_7", "alimentación")
par23("agrega_sal", "C2_HAC_5_4", "C3_HAC_5_5", "alimentación")
par23("come_acompanado", "C2_HAC_5_6", "C3_HAC_5_12", "alimentación")
par23("pantalla_al_comer", "C2_HAC_5_7", "C3_HAC_5_13", "alimentación")
directa("HAC_5_1_8", "alimentación", "comedor_comunitario")
directa("compro_publi", "alimentación", "compra_por_publicidad")
par23("lee_etiquetas", NULL, "C3_HAC_5_7", "alimentación")

## 8. Actividad física, pantallas y sueño
junta <- function(base, fam, nombre) {
  cs <- paste0(base, c("_nn", "_adol")); cs2 <- cs[cs %in% names(r)]
  v <- fifelse(adol, if (cs[2] %in% names(r)) num(r[[cs[2]]]) else NA_real_,
               if (cs[1] %in% names(r)) num(r[[cs[1]]]) else NA_real_)
  poner(nombre, v, cs2, fam)
}
junta("hs_CS_total", "actividad y sueño", "horas_sedentarias")
junta("hs_CS_SJ_ajustado", "actividad y sueño", "horas_sedentarias_sin_juego")
junta("hs_CS_CJ_ajustado", "actividad y sueño", "horas_sedentarias_con_juego")
junta("hs_sueño_ajustado", "actividad y sueño", "horas_sueno")
for (a in c("TA", "HO", "TL", "ESC")) junta(paste0(a, "_semanal_tot_min"), "actividad y sueño", paste0("min_", a))
for (i in c(5, 7, 9, 11, 13, 15, 17))
  par23(paste0("actividad_4_", i), paste0("C2_AF_4_", i), paste0("C3_AF_4_", i), "actividad y sueño")

## 9. Escuela
for (v in intersect(c("EE_7_1", "EE_7_3", "EE_7_4", paste0("EE_7_2_", 1:10), sprintf("EE_7_5_%02d", 1:13)), names(r)))
  directa(v, "escuela")

## 10. Primera infancia y salud (solo lo que no es consecuencia del peso)
for (v in c("C2_SGN_1_3", "C2_SGN_1_4", "C2_SGN_1_7", "C2_SGN_1_9", "C2_SGN_1_11", "C2_SGN_1_12", "C3_SGA_1_3"))
  directa(v, "primera infancia y salud")

base <- as.data.table(X)
# fuera lo que casi no varía o casi no se respondió
sin_info <- names(base)[sapply(base, function(x) mean(!is.na(x)) < 0.10 || uniqueN(x[!is.na(x)]) < 2 ||
                                 max(table(x)) / sum(!is.na(x)) > 0.995)]
if (length(sin_info)) base[, (sin_info) := NULL]
FAMILIAS <- split(names(base), factor(unlist(familia[names(base)]), unique(unlist(familia[names(base)]))))

meta <- r[, .(id, upm = interaction(EUPM, UPM, drop = TRUE), estrato = factor(EUPM), peso = as.numeric(F_STG_calib),
              z = ZIMCE, exceso = as.integer(ifelse(Edadm < 60, ZIMCE > 2, ZIMCE > 1)),
              grupo = cut(Edadm, c(24, 72, 120, 216), right = FALSE, labels = c("2-5", "6-9", "10-17")))]
curada <- cbind(meta, base)

# Inventario de las 1830 columnas -----------------------------------------------
usadas <- unique(unlist(origen[names(base)]))
cubierta <- sapply(r, function(x) mean(!is.na(x)))
regla <- function(v) {
  if (v %in% usadas) return(c("entra", "predictora"))
  if (v %in% c("ZIMCE", "F_STG_calib", "EUPM", "UPM", "id")) return(c("diseño o respuesta", "no es predictora"))
  if (cubierta[[v]] == 0) return(c("fuera", "sin datos entre 2 y 17 años"))
  if (grepl("^(PESO|TALLA|IMC|ZPE|ZTE|PTZ|PxT|Talla_|Alerta|C2_A_8_[12]|C3_AAPC_8_[12])", v))
    return(c("fuera", "fuga: medida del propio chico"))
  if (grepl("^C3_AAPC_8_(8|9|1[0-3])$", v)) return(c("fuera", "consecuencia del peso: percepción, dieta o aviso médico"))
  if (grepl("SGN_1_[12]|SGA_1_[12]|SGN_1_1|SGA_1_1|_PC_3|celiaq|OMS_SAL|Enf_renal", v))
    return(c("fuera", "diagnósticos y salud percibida: posible consecuencia"))
  if (grepl("OtherS|_A_8_[13]A?$", v)) return(c("fuera", "texto libre"))
  if (grepl("caso_id|miembro_id|hogar_id|vivienda_id|_clave|MHDR|Srvyr|Duration|Upload|Status|VStart|VEnd|fecha|FECHA|fnac|Edadd|E_CUEST|SEXO|edad_salida|ES_Selec", v))
    return(c("fuera", "identificador o dato administrativo"))
  if (grepl("^(F_|FCA_|sueño_OMS|CS_tot|activo_OMS|hs_|HAC_5_(7|1[0-3])|EE_7_2_.*bis)", v))
    return(c("fuera", "resumen redundante de una variable que ya entra"))
  if (grepl("^I_[0-9]_|_(semanal|finde)_min|TA_|HO_|TL_|ESC_", v)) return(c("fuera", "detalle diario ya resumido en minutos totales"))
  if (grepl("^M(0[1-9]|10)_", v)) return(c("fuera", "ficha de miembro no resumida"))
  if (grepl("_O[2-9]$|_O1[0-9]$", v)) return(c("fuera", "segunda o posterior opción de respuesta múltiple"))
  c("fuera", "otro: baja relevancia para la pregunta o duplicado")
}
dec <- t(sapply(names(r), regla))
inventario <- data.table(columna = names(r), etiqueta = substr(etiq$V3[match(names(r), etiq$V1)], 1, 120),
                         pct_con_dato = round(100 * cubierta, 1), decision = dec[, 1], motivo = dec[, 2])
fwrite(inventario, "../outputs/inventario_variables.csv")
saveRDS(list(datos = curada, familias = FAMILIAS, sin_info = sin_info), "../outputs/base_modelo.rds")
