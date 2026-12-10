# ============================================================
# 99_confronto_baseline.R
# Confronta gli output attuali con la fotografia in baseline/.
# Da eseguire dopo ogni modifica alla pipeline.
# ============================================================

library(readr)
library(sf)

# 1. Tabelle
tabelle <- list.files("baseline/tables", pattern = "\\.csv$")

esito_tabelle <- sapply(tabelle, function(f) {
  nuovo <- file.path("outputs/tables", f)
  if (!file.exists(nuovo)) return(FALSE)
  x <- read_csv(file.path("baseline/tables", f), show_col_types = FALSE)
  y <- read_csv(nuovo, show_col_types = FALSE)
  isTRUE(all.equal(x, y, check.attributes = FALSE))
})

# 2. Dataset principali
dataset <- c("hex_master_300m_palermo.rds",
             "hex_location_intelligence_FINAL_palermo.rds",
             "hex_decision_candidates_FINAL_palermo.rds")

esito_dataset <- sapply(dataset, function(f) {
  x <- readRDS(file.path("baseline", f))
  y <- readRDS(file.path("data/processed", f))
  isTRUE(all.equal(st_drop_geometry(x), st_drop_geometry(y),
                   check.attributes = FALSE)) &&
    isTRUE(all.equal(st_geometry(x), st_geometry(y),
                     check.attributes = FALSE))
})

# 3. Esito, con controllo di rigenerazione
file_nuovi <- c(file.path("outputs/tables", tabelle),
                file.path("data/processed", dataset))
rigenerato <- if (exists("inizio_run")) file.mtime(file_nuovi) >= inizio_run else NA

esito <- c(esito_tabelle, esito_dataset)
print(data.frame(file = names(esito), identico = esito,
                 rigenerato = rigenerato, row.names = NULL))

if (all(esito) && all(rigenerato %in% TRUE)) {
  cat("\nOK: output rigenerati in questo run e identici al baseline.\n")
} else {
  stop("Output diversi dal baseline o non rigenerati: DSS NON aggiornato.")
}