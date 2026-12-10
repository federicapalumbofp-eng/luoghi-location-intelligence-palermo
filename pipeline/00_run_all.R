# ============================================================
# 00_run_all.R
# Pipeline Location Intelligence - Palermo
# ============================================================
inizio_run <- Sys.time()
options(warn = 1)   # mostra ogni avviso subito, sotto lo script che lo genera
# ------------------------------------------------------------
# STILE GRAFICO COMUNE
# ------------------------------------------------------------

source("pipeline/00_stile_grafici.R")

# ------------------------------------------------------------
# CONFIGURAZIONE
# ------------------------------------------------------------

RUN_PREPARAZIONE <- FALSE #se si aggiornano le fonti cambiare in TRUE


# ============================================================
# A. PREPARAZIONE DATI
# Eseguire solo quando cambiano le fonti a monte
# ============================================================

if (RUN_PREPARAZIONE) {
  
  cat("\n=== PREPARAZIONE DATI ===\n")
  
  source("pipeline/P01_preparazione_geografia_istat.R")
  source("pipeline/P02_preparazione_censimento_istat.R")
  source("pipeline/P03_unione_geografia_censimento.R")
  source("pipeline/P04_preparazione_ricettivita.R")
  source("pipeline/P05_preparazione_osm.R")
  source("pipeline/P06_preparazione_visit.R")
  source("pipeline/P07_preparazione_omi.R")
  
} else {
  
  cat("\n=== PREPARAZIONE DATI: NON ESEGUITA ===\n")
  cat("Uso degli input preparati esistenti.\n")
  
}


# ============================================================
# B. PIPELINE TERRITORIALE
# ============================================================

source("pipeline/01_base_spaziale_griglia_esagonale.R")
source("pipeline/02_integrazione_ricettivita.R")
source("pipeline/03_integrazione_interfacce_viaggio.R")
source("pipeline/04_integrazione_visit.R")
source("pipeline/05_integrazione_trasporto_pubblico.R")
source("pipeline/06_integrazione_popolazione.R")
source("pipeline/07_integrazione_contesto_socioeconomico.R")
source("pipeline/08_integrazione_offerta_competitor.R")
source("pipeline/09_integrazione_omi.R")


# ============================================================
# C. DIGITAL TWIN E MODELLO DECISIONALE
# ============================================================

source("pipeline/10_costruzione_master_territoriale.R")
source("pipeline/11_costruzione_modello_decisionale.R")
source("pipeline/11B_diagnostica_correlazioni_dimensioni.R")
source("pipeline/11C_profilo_nodi_rete.R")
source("pipeline/11D_offerta_vs_modello.R")


# ============================================================
# D. CONFRONTO BASELINE (aggiornato il 09.11.2026 dopo la correzione VISIT)
# ============================================================

source("pipeline/99_confronto_baseline.R")

# ============================================================
# E. AGGIORNAMENTO DSS
# ============================================================
source("pipeline/13_aggiornamento_dati_dss.R")

# ============================================================
# FINE
# ============================================================

cat("\n========================================\n")
cat("PIPELINE COMPLETATA\n")
cat("========================================\n")
