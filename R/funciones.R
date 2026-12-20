# Funciones comunes del TP (EEA 2026)
suppressMessages({library(data.table); library(quantreg); library(ggplot2)})

# Carga y curado de ENNyS 2 --------------------------------------------------
cargar_ennys <- function(ruta = "../data/raw/ennys2/ENNyS2_encuesta.csv") {
  cols <- c("id", "UPM", "EUPM", "F_STG_calib", "region", "Edadm", "antropo_sex", "ZIMCE",
            "Alerta_IMC", "E_CUEST", "C3_SGA_1_6", "Cobertura_salud", "Nivel_educ_C1_C3",
            "IngHog_UC_QUINT_imp", "SD_CANT_MIEMBROS",
            "F_FF", "F_V", "F_LYQ", "F_CR", "F_PESC", "F_BCA", "F_FAC", "F_COP", "F_GOL",
            "sueño_OMS_nn", "sueño_OMS_adol", "CS_tot_nn", "CS_tot_adol",
            "activo_OMS_nn", "activo_OMS_adol")
  fread(ruta, select = cols, encoding = "UTF-8", na.strings = c("", "NA"))
}

# Devuelve la base analítica (2 a 17 años) y el flujo de casos excluidos
curar <- function(crudo) {
  flujo <- data.table(paso = "Registros totales (todas las edades)", n = nrow(crudo))
  anotar <- function(d, paso) flujo <<- rbind(flujo, data.table(paso = paso, n = nrow(d)))
  d <- crudo[Edadm < 216];                     anotar(d, "0 a 17 años")
  d <- d[Edadm >= 24];                         anotar(d, "2 a 17 años (mismo núcleo de preguntas)")
  d <- d[!is.na(ZIMCE)];                       anotar(d, "Con z-score de IMC")
  lim <- Sys.getenv("LIMITE_Z")               # vacío: alerta OMS (±5); con valor: sensibilidad
  if (lim == "") { d <- d[is.na(Alerta_IMC)]; anotar(d, "Sin alerta OMS de valor implausible")
  } else { d <- d[abs(ZIMCE) <= as.numeric(lim)]; anotar(d, paste("|z| <=", lim)) }

  d <- d[!(C3_SGA_1_6 %in% "Sí")];              anotar(d, "Sin adolescentes embarazadas")

  # El cuestionario de 2-12 y el de 13-17 guardan las mismas preguntas en columnas distintas
  adol <- d$E_CUEST == "13 a 17 años"
  sueno <- ifelse(adol, d[["sueño_OMS_adol"]], d[["sueño_OMS_nn"]])
  sed   <- ifelse(adol, d$CS_tot_adol, d$CS_tot_nn)
  act   <- ifelse(adol, d$activo_OMS_adol, d$activo_OMS_nn)
  si_diario <- function(x) factor(ifelse(x == "Resto", "No", "Si"), levels = c("No", "Si"))

  d <- d[, .(
    id = id, upm = interaction(EUPM, UPM, drop = TRUE), estrato = factor(EUPM), peso = as.numeric(F_STG_calib),
    edad_m = Edadm, edad = Edadm / 12, sexo = factor(antropo_sex), z = ZIMCE,
    grupo = cut(Edadm, c(24, 72, 120, 216), right = FALSE, labels = c("2-5", "6-9", "10-17")),  # Edadm trae decimales
    # OMS: hasta los 59 meses exceso es z > 2; desde los 60, z > 1
    exceso = as.integer(ifelse(Edadm < 60, ZIMCE > 2, ZIMCE > 1)),
    region = relevel(factor(region), ref = "GBA"),
    quintil = factor(IngHog_UC_QUINT_imp, levels = 5:1, labels = c("Q5", "Q4", "Q3", "Q2", "Q1")),
    edu = factor(ifelse(Nivel_educ_C1_C3 == "Secundario completo o más", "Sec. completo o más", "Sec. incompleto"),
                 levels = c("Sec. completo o más", "Sec. incompleto")),
    cobertura = factor(Cobertura_salud, levels = c("Obra social o prepaga", "Solo pública")),
    miembros = pmin(SD_CANT_MIEMBROS, 8),
    fruta = si_diario(F_FF), verdura = si_diario(F_V), lacteos = si_diario(F_LYQ),
    carne = si_diario(F_CR), pescado = si_diario(F_PESC), bebidas = si_diario(F_BCA),
    facturas = si_diario(F_FAC), copetin = si_diario(F_COP), golosinas = si_diario(F_GOL))
  ][, `:=`(
    sueno = factor(sueno, levels = c("Recomendado", "Insuficiente", "Más de lo recomendado")),
    sedentario = factor(ifelse(grepl("^Más", sed), "3 h o más", "Menos de 3 h"), levels = c("Menos de 3 h", "3 h o más"))
                  ,
    activo = factor(act, levels = c("Activo", "Insuficiente")))]
  d[is.na(sed), sedentario := NA]
  d <- na.omit(d);                             anotar(d, "Casos completos en las covariables")
  list(datos = d, flujo = flujo)
}

# Bloques de determinantes ----------------------------------------------------
BLOQUES <- list(
  conductual = c("fruta", "verdura", "lacteos", "carne", "pescado", "bebidas", "facturas",
                 "copetin", "golosinas", "sueno", "sedentario", "activo"),
  familiar = c("edu", "miembros"),
  socioeconomico = c("quintil", "cobertura"),
  territorial = "region")
BASE <- c("sexo", "edad")
EDADES <- c("2-5", "6-9", "10-17")  # orden de los grupos en tablas y figuras
formula_de <- function(y, vars) reformulate(vars, response = y)

# Diseño muestral: bootstrap de Rao-Wu ----------------------------------------
# En cada estrato se sortean n_h - 1 conglomerados con reposición y se reescalan los pesos.
pesos_replicados <- function(d, B = 200, semilla = 2026) {
  set.seed(semilla)
  u <- unique(d[, .(estrato, upm)])
  por_estrato <- split(as.character(u$upm), u$estrato, drop = TRUE)
  idx <- as.character(d$upm)
  sapply(seq_len(B), function(b) {
    mult <- unlist(lapply(por_estrato, function(ids) {
      nh <- length(ids)
      if (nh < 2) return(setNames(1, ids))
      cuenta <- tabulate(sample.int(nh, nh - 1, replace = TRUE), nh)
      setNames(cuenta * nh / (nh - 1), ids)
    }), use.names = FALSE)
    names(mult) <- unlist(por_estrato, use.names = FALSE)
    d$peso * mult[idx]
  })
}

# Resumen de un estimador con sus réplicas
resumen_boot <- function(est, reps) {
  data.table(termino = names(est), est = unname(est), ee = apply(reps, 1, sd),
             li = apply(reps, 1, quantile, 0.025), ls = apply(reps, 1, quantile, 0.975))
}

# Validación cruzada sin partir conglomerados ---------------------------------
pliegues <- function(d, K = 10, semilla = 2026) {
  set.seed(semilla)
  u <- unique(d$upm)
  f <- setNames(sample(rep_len(1:K, length(u))), u)
  unname(f[as.character(d$upm)])
}

pinball <- function(y, q, tau) { r <- y - q; r * (tau - (r < 0)) }
devianza <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -2 * (y * log(p) + (1 - y) * log(1 - p)) }

auc_pond <- function(y, p, w) {
  o <- order(p); y <- y[o]; w <- w[o]; p <- p[o]
  neg <- w * (1 - y); acum <- cumsum(neg)
  # empates: se asigna la mitad del peso de los negativos empatados
  g <- rleid(p); tot <- tapply(neg, g, sum); antes <- cumsum(c(0, tot))[g]
  sum(w * y * (antes + tot[g] / 2)) / (sum(w * y) * sum(neg))
}

cuantil_pond <- function(x, w, p) { o <- order(x); cw <- cumsum(w[o]) / sum(w); unname(x[o][which(cw >= min(p, max(cw)))[1]]) }

.dir <- if (file.exists("R/estilo.R")) "R" else "../R"; source(file.path(.dir, "estilo.R"), encoding = "UTF-8")   # tema, paleta, mapa
