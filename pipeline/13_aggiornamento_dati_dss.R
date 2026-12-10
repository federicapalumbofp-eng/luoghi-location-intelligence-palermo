# ============================================================
# 13_aggiornamento_dati_dss.R
# Copia nella cartella dell'app Shiny i dati prodotti dalla pipeline.
# Da eseguire dopo 00_run_all.R (con confronto baseline OK)
# e prima di ripubblicare l'app con Publish.
# ============================================================

# Cartella dell'app Shiny nel repository
dss_dir <- "app"
stopifnot(dir.exists(dss_dir))

# File da copiare: stesso percorso relativo nel progetto e nell'app
file_dss <- c(
  "data/processed/hex_location_intelligence_FINAL_palermo.rds",
  "data/processed/hex_decision_candidates_FINAL_palermo.rds",
  "data/processed/visit_poi_final_palermo.rds",
  "data/processed/travel_interfaces_palermo.rds",
  "data/raw/competitors_palermo_verifica_supply_4.csv"
)
destinazioni <- file.path(dss_dir, file_dss)

stopifnot(all(file.exists(file_dss)))

copiati <- file.copy(file_dss, destinazioni, overwrite = TRUE)
stopifnot(all(copiati))

# Verifica: impronta digitale (MD5) identica tra origine e copia
identici <- unname(tools::md5sum(file_dss)) == unname(tools::md5sum(destinazioni))
print(data.frame(file = basename(file_dss), identico = identici))
stopifnot(all(identici))

cat("\nDati DSS aggiornati. Ora: Run App in locale, poi Publish sull'app esistente.\n")
