# ============================================================
# 99B_aggiorna_baseline.R
# Da eseguire SOLO dopo una modifica voluta ai dati
# (es. correzione coordinate VISIT del 09/11/2026), quando
# 99_confronto_baseline.R segnala differenze attese.
#
# 1. archivia il baseline attuale in baseline_archivio/<data>/
# 2. copia gli output appena rigenerati come nuovo baseline
# ============================================================

etichetta_vecchio <- "2026-11-08_prima_correzione_visit"
dir_archivio <- file.path("baseline_archivio", etichetta_vecchio)

stopifnot(dir.exists("baseline"), !dir.exists(dir_archivio))

# 1. Archivio del baseline precedente (nulla viene cancellato)
dir.create(dir_archivio, recursive = TRUE)
ok_arch <- file.copy(list.files("baseline", full.names = TRUE),
                     dir_archivio, recursive = TRUE)
stopifnot(all(ok_arch))
cat("Baseline precedente archiviato in:", dir_archivio, "\n")

# 2. Nuovo baseline: stessi file controllati da 99_confronto_baseline.R
tabelle <- list.files("baseline/tables", pattern = "\\.csv$")
dataset <- c("hex_master_300m_palermo.rds",
             "hex_location_intelligence_FINAL_palermo.rds",
             "hex_decision_candidates_FINAL_palermo.rds")

origine <- c(file.path("outputs/tables", tabelle), file.path("data/processed", dataset))
destinazione <- c(file.path("baseline/tables", tabelle), file.path("baseline", dataset))
stopifnot(all(file.exists(origine)))

ok <- file.copy(origine, destinazione, overwrite = TRUE)
stopifnot(all(ok))
stopifnot(all(unname(tools::md5sum(origine)) == unname(tools::md5sum(destinazione))))

cat("Nuovo baseline salvato (", length(origine), "file ).\n")
cat("Ora: source('pipeline/99_confronto_baseline.R') deve dare OK,\n")
cat("poi source('pipeline/13_aggiornamento_dati_dss.R').\n")
