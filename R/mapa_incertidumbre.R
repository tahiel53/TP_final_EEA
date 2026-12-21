# Mapa de la probabilidad estimada, con la incertidumbre de cada departamento ---------------
# Repite el modelo espacial del cuaderno 11 y guarda outputs/t11_mapa_ic.csv. Correr desde notebooks/.
q <- readLines("11_clima_predictor.qmd", encoding = "UTF-8")
ch <- list(); en <- FALSE
for (l in q) { if (grepl("^```\\{r", l)) { en <- TRUE; cur <- character(); next }; if (en && l == "```") { en <- FALSE; ch[[length(ch) + 1]] <- cur; next }; if (en) cur <- c(cur, l) }
i0 <- which(sapply(ch, function(x) any(grepl('cat\\("Chicos:"', x))))[1]
ie <- which(sapply(ch, function(x) any(grepl("^e0 <- bam", x))))[1]
ir <- which(sapply(ch, function(x) any(grepl("^ref <- k\\[rep", x))))[1]
cod <- c(unlist(ch[seq_len(i0)]), grep("^(fe|e0) <- ", ch[[ie]], value = TRUE),
         grep("^ref", ch[[ir]], value = TRUE))
eval(parse(text = cod))
p <- predict(e0, ref, type = "link", exclude = "s(dpto)", se.fit = TRUE)
mapa <- data.table(dpto = u$dpto, lon = pos$lon, lat = pos$lat, riesgo = 100 * plogis(p$fit),
                   li = 100 * plogis(p$fit - 1.96 * p$se.fit), ls = 100 * plogis(p$fit + 1.96 * p$se.fit),
                   n = as.vector(table(k$dpto)[u$dpto]))
fwrite(mapa, "../outputs/t11_mapa_ic.csv")
print(summary(mapa[, .(riesgo, li, ls, ancho = ls - li)]))
