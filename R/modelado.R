# Herramientas de modelado compartidas ----------------------------------------
suppressMessages({library(glmnet); library(lightgbm); library(data.table)})

# data.frame a matriz. Con imputar = TRUE: mediana más una marca de faltante.
matriz <- function(x, imputar) {
  x <- as.data.frame(x); falta <- list()
  for (v in names(x)) {
    if (is.factor(x[[v]])) { x[[v]] <- addNA(x[[v]], ifany = TRUE); levels(x[[v]])[is.na(levels(x[[v]]))] <- "sin dato" }
    else if (imputar && anyNA(x[[v]])) {
      falta[[paste0(v, "_falta")]] <- as.numeric(is.na(x[[v]])); x[[v]][is.na(x[[v]])] <- median(x[[v]], na.rm = TRUE)
    }
  }
  op <- options(na.action = "na.pass"); on.exit(options(op))
  m <- model.matrix(~ ., x)[, -1, drop = FALSE]
  if (length(falta)) m <- cbind(m, do.call(cbind, falta))
  colnames(m) <- make.unique(gsub("[^A-Za-z0-9_]", "_", iconv(colnames(m), to = "ASCII//TRANSLIT")))
  m
}

boost <- function(x, y, w, bloque) {
  set.seed(1)
  val <- bloque %in% sample(unique(bloque), max(2, round(.2 * uniqueN(bloque))))
  p <- list(objective = "binary", learning_rate = .02, num_leaves = 7, min_data_in_leaf = 80, feature_fraction = .5,
            bagging_fraction = .8, bagging_freq = 1, lambda_l2 = 5, verbosity = -1, num_threads = 4, seed = 1)
  dtr <- lgb.Dataset(x[!val, , drop = FALSE], label = y[!val], weight = w[!val])
  dva <- lgb.Dataset.create.valid(dtr, x[val, , drop = FALSE], label = y[val], weight = w[val])
  lgb.train(p, dtr, nrounds = 4000, valids = list(v = dva), early_stopping_rounds = 100, verbose = -1)
}

# predicciones fuera de muestra: elastic net, boosting y su promedio
cruzar <- function(x, y, w, f) {
  Xi <- matriz(x, TRUE); Xb <- matriz(x, FALSE)
  P <- matrix(NA_real_, length(y), 2, dimnames = list(NULL, c("elastic net", "boosting")))
  for (k in sort(unique(f))) {
    tr <- f != k
    cv <- cv.glmnet(Xi[tr, ], y[tr], family = "binomial", weights = w[tr], alpha = .5, foldid = as.integer(factor(f[tr])))
    P[!tr, 1] <- predict(cv, Xi[!tr, ], s = "lambda.min", type = "response")
    P[!tr, 2] <- predict(boost(Xb[tr, ], y[tr], w[tr], f[tr]), Xb[!tr, , drop = FALSE])
  }
  cbind(P, promedio = rowMeans(P))
}
