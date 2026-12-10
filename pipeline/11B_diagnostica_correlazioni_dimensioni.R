# 11B - Diagnostica delle correlazioni STAY, MOVE, VISIT, ACCESS
# Analisi descrittiva di Spearman, non validazione predittiva della domanda.
# Eseguire dalla directory principale del progetto location_intelligence.

library(sf)

input_model <- "data/processed/hex_location_intelligence_FINAL_palermo.rds"
input_candidates <- "data/processed/hex_decision_candidates_FINAL_palermo.rds"
out_dir <- "outputs/tables"

if (!file.exists(input_model) || !file.exists(input_candidates)) {
  stop("File RDS non trovati: eseguire dalla root del progetto; controllare getwd().")
}
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

hex_model <- readRDS(input_model)
hex_candidates <- readRDS(input_candidates)

vars <- c("pct_stay", "pct_move", "pct_visit", "pct_access")
labels <- c("STAY", "MOVE", "VISIT", "ACCESS")

stopifnot(
  inherits(hex_model, "sf"), inherits(hex_candidates, "sf"),
  nrow(hex_model) == 2254L, nrow(hex_candidates) > 0L,
  all(c("hex_id", vars) %in% names(hex_model)),
  all(c("hex_id", vars) %in% names(hex_candidates)),
  !anyDuplicated(hex_model$hex_id),
  !anyDuplicated(hex_candidates$hex_id),
  all(hex_candidates$hex_id %in% hex_model$hex_id)
)

prepara <- function(x) {
  z <- sf::st_drop_geometry(x)[, vars, drop = FALSE]
  names(z) <- labels
  stopifnot(all(vapply(z, is.numeric, logical(1))), !anyNA(z))
  z
}

cor_all <- cor(prepara(hex_model), method = "spearman")
cor_candidati <- cor(prepara(hex_candidates), method = "spearman")
cor_delta <- cor_candidati - cor_all

write.csv(cor_all, file.path(out_dir, "01_cor_territorio.csv"))
write.csv(cor_candidati, file.path(out_dir, "02_cor_candidati.csv"))
write.csv(cor_delta, file.path(out_dir, "03_cor_differenze.csv"))

coppie <- t(combn(labels, 2))
tabella_tesi <- data.frame(
  dimensioni = paste(coppie[, 1], coppie[, 2], sep = " - "),
  territorio_2254 = vapply(seq_len(nrow(coppie)), function(i) cor_all[coppie[i,1], coppie[i,2]], numeric(1)),
  candidati = vapply(seq_len(nrow(coppie)), function(i) cor_candidati[coppie[i,1], coppie[i,2]], numeric(1))
)
write.csv(tabella_tesi, file.path(out_dir, "04_tabella_correlazioni_tesi.csv"), row.names = FALSE)

cat("\n=== CORRELAZIONI SPEARMAN: INTERO TERRITORIO (n=2254) ===\n")
print(round(cor_all, 3))
cat("\n=== CORRELAZIONI SPEARMAN: CANDIDATI (n=", nrow(hex_candidates), ") ===\n", sep = "")
print(round(cor_candidati, 3))
cat("\n=== TABELLA PER LA TESI ===\n")
print(transform(tabella_tesi,
                territorio_2254 = round(territorio_2254, 3),
                candidati = round(candidati, 3)), row.names = FALSE)
cat("\nOutput salvati in:", normalizePath(out_dir), "\n")

