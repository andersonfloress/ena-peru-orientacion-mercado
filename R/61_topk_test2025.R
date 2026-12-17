# Etapa 61: Desempeno de focalizacion (top-k) en Test 2025 para el paper.
# Lee las predicciones ya guardadas por R/42_evaluacion.R (no reentrena nada).
# Salida: results/60_figuras/tablas/61_tabla_topk_test2025.csv
# Uso: Rscript R/61_topk_test2025.R   (desde la raiz del proyecto)

suppressPackageStartupMessages({
  library(duckdb)
  library(DBI)
})

raiz <- here::here()
dir_pred <- file.path(raiz, "results", "42_evaluacion", "predicciones")
dir_out <- file.path(raiz, "results", "60_figuras", "tablas")
dir.create(dir_out, recursive = TRUE, showWarnings = FALSE)

modelos <- c(lightgbm = "42_ex_ante_lightgbm_pred_test2025.parquet",
             elasticnet = "42_ex_ante_elasticnet_pred_test2025.parquet")
ks <- c(0.10, 0.20, 0.30, 0.40, 0.50)
n_boot <- 1000L
semilla <- 42L

# Metrica ponderada: se selecciona el k % (de la masa ponderada, PESO) con mayor
# probabilidad calibrada; precision = proporcion ponderada de ventas dentro de lo
# seleccionado; cobertura = proporcion de las ventas totales que se captura.
topk_metricas <- function(y, p, w, ks) {
  o <- order(p, decreasing = TRUE)
  y <- y[o]; w <- w[o]
  cw <- cumsum(w) / sum(w)
  tot_y <- sum(w * y)
  vapply(ks, function(k) {
    sel <- cw <= k
    c(precision = sum(w[sel] * y[sel]) / sum(w[sel]),
      cobertura = sum(w[sel] * y[sel]) / tot_y)
  }, numeric(2))
}

filas <- list()
con <- dbConnect(duckdb::duckdb())
on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
for (m in names(modelos)) {
  f <- gsub("\\\\", "/", file.path(dir_pred, modelos[[m]]))
  df <- dbGetQuery(con, sprintf(
    "SELECT UPM_GRUPO, PESO, ORIENTACION_MERCADO AS y, prob_calibrada AS p FROM read_parquet('%s')", f))
  y <- as.numeric(df$y); p <- df$p; w <- df$PESO
  est <- topk_metricas(y, p, w, ks)
  idx_upm <- split(seq_len(nrow(df)), df$UPM_GRUPO)
  set.seed(semilla)
  bp <- matrix(NA_real_, n_boot, length(ks)); bc <- bp
  for (b in seq_len(n_boot)) {
    ii <- unlist(idx_upm[sample.int(length(idx_upm), replace = TRUE)], use.names = FALSE)
    r <- topk_metricas(y[ii], p[ii], w[ii], ks)
    bp[b, ] <- r["precision", ]; bc[b, ] <- r["cobertura", ]
  }
  prev <- sum(w * y) / sum(w)
  for (j in seq_along(ks)) {
    filas[[length(filas) + 1L]] <- data.frame(
      modelo = m, escenario = "ex_ante", k = ks[j],
      precision = est["precision", j],
      precision_ic95_inf = unname(quantile(bp[, j], 0.025, na.rm = TRUE)),
      precision_ic95_sup = unname(quantile(bp[, j], 0.975, na.rm = TRUE)),
      cobertura = est["cobertura", j],
      cobertura_ic95_inf = unname(quantile(bc[, j], 0.025, na.rm = TRUE)),
      cobertura_ic95_sup = unname(quantile(bc[, j], 0.975, na.rm = TRUE)),
      prevalencia_pond = prev, lift = est["precision", j] / prev,
      n_filas = nrow(df), n_upms = length(idx_upm), n_boot = n_boot,
      stringsAsFactors = FALSE
    )
  }
}
res <- do.call(rbind, filas)
utils::write.csv(res, file.path(dir_out, "61_tabla_topk_test2025.csv"), row.names = FALSE)
print(res, digits = 4)
