# ============================================================
# 04_integrazione_visit.R
# ============================================================
# TESI - Location Intelligence per Smart Locker urbani
# Caso studio: Palermo
#
# DIMENSIONE TERRITORIALE: VISIT
#
# OBIETTIVO
# Integrare nel Digital Twin territoriale le principali
# destinazioni urbane associate a occasioni di visita,
# permanenza temporanea e fruizione della città.
#
# VISIT non viene ricostruito direttamente dai POI OSM.
# L'input è il master istituzionale consolidato e già
# georiferito/validato costruito nella fase preparatoria.
#
# Per il caso Smart Locker vengono utilizzati esclusivamente
# i POI con:
#
#   keep_score_locker == "SI"
#
# e coordinate disponibili.
#
# Le sei famiglie VISIT definitive sono:
#
#   1. CULTURA_HERITAGE
#   2. SPETTACOLO
#   3. URBAN_LEISURE
#   4. MARE_COSTA
#   5. MERCATI_STORICI
#   6. RETAIL_DESTINATION
#
# Per ogni esagono vengono calcolate:
#
#   - distanza dalla destinazione più vicina per famiglia;
#   - distanza VISIT minima complessiva;
#   - numero di famiglie entro 300 m;
#   - numero di famiglie entro 500 m;
#   - numero di famiglie entro 800 m;
#   - numero di destinazioni entro 500 m per ciascuna famiglia;
#   - numero totale di destinazioni VISIT entro 500 m.
#
# REGOLA CENTRALE
#
#   visit_present_500m = TRUE
#
# quando almeno una destinazione VISIT è presente entro 500 m
# dal punto rappresentativo dell'esagono.
#
# Per compatibilità con gli script downstream viene mantenuto
# anche visit_500m come alias della stessa condizione.
#
# IMPORTANTE
# Questo script NON costruisce punteggi VISIT normalizzati:
# intensità, diversità e pct_visit vengono definiti nello
# script 11_costruzione_modello_decisionale.R.
#
# Le soglie 300 m e 800 m sono utilizzate come controllo
# di sensibilità e NON sostituiscono la soglia principale
# di 500 m.
#
# IMPORTANTE
# Questo script costruisce esclusivamente VISIT.
# NON ricalcola STAY, MOVE, ACCESS, screening, ranking
# o shortlist.
#
# INPUT
# data/processed/visit_master_georeferenced.rds
# data/processed/hex_grid_300m_palermo.rds
#
# OUTPUT DATI
# data/processed/visit_poi_final_palermo.rds
# data/processed/hex_visit_final_300m_palermo.rds
#
# OUTPUT AUDIT
# data/audit/qc_visit_soglie_final.csv
# data/audit/qc_visit_famiglie_final.csv
#
# OUTPUT TABELLE TESI
# outputs/tables/tab_6_visit_famiglie.csv
# outputs/tables/tab_6_visit_sensibilita.csv
# outputs/tables/tab_6_visit_distanze.csv
#
# OUTPUT FIGURE
# outputs/figures/fig_6_visit_destinazioni_palermo.jpg
# outputs/figures/fig_6_visit_copertura_500m_palermo.jpg
#
# CRS
# coordinate input POI: EPSG:4326
# analisi metrica: EPSG:32633
# ============================================================


# ============================================================
# 0. IMPOSTAZIONI
# ============================================================

# Cartella di lavoro: la radice del progetto (aprire il file .Rproj in RStudio)

library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

source("pipeline/00_stile_grafici.R")

options(scipen = 999)

CRS_GEO <- 4326
CRS_METRICO <- 32633

path_visit <-
  "data/processed/visit_master_georeferenced.rds"

path_hex <-
  "data/processed/hex_grid_300m_palermo.rds"

dir.create(
  "data/audit",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

stopifnot(
  file.exists(path_visit),
  file.exists(path_hex)
)


# ============================================================
# 1. CARICAMENTO DEL MASTER VISIT VALIDATO
# ============================================================
#
# Il master georiferito è il risultato della precedente fase
# di costruzione e validazione dell'anagrafica VISIT.
#
# In quella fase sono state integrate fonti istituzionali,
# OSM, matching, geocodifica e controlli manuali.
#
# Qui NON viene ripetuto il geocoding:
# utilizziamo l'anagrafica consolidata come input stabile.
# ============================================================

visit_finale <- readRDS(path_visit)

stopifnot(
  is.data.frame(visit_finale),
  all(
    c(
      "id_visit",
      "nome",
      "macro_famiglia",
      "keep_score_locker",
      "lat",
      "lon"
    ) %in% names(visit_finale)
  )
)

cat("\n========================================\n")
cat("MASTER VISIT VALIDATO\n")
cat("========================================\n")

cat(
  "Record complessivi:",
  nrow(visit_finale),
  "\n"
)

cat(
  "ID univoci:",
  n_distinct(visit_finale$id_visit),
  "\n"
)

stopifnot(
  !anyDuplicated(visit_finale$id_visit)
)


# ============================================================
# 1B. CORREZIONE DOCUMENTATA DI COORDINATE ERRATE
# ============================================================
#
# Verifica del 09/11/2026: le 150 destinazioni sono state
# confrontate con gli oggetti omonimi di OpenStreetMap.
# Sette punti, geocodificati dall'indirizzo, risultavano
# spostati di 700-1.700 m rispetto alla posizione reale.
#
# Le coordinate corrette, con la fonte di ciascuna, sono in:
#   data/raw/visit_correzioni_coordinate.csv
#
# Il master originale non viene modificato: la correzione
# è applicata qui, in modo esplicito e ripetibile.
# ============================================================

path_correzioni <- "data/raw/visit_correzioni_coordinate.csv"
stopifnot(file.exists(path_correzioni))

correzioni_visit <- read.csv(
  path_correzioni,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8"
)

stopifnot(
  all(correzioni_visit$id_visit %in% visit_finale$id_visit),
  !anyDuplicated(correzioni_visit$id_visit)
)

idx_corr <- match(correzioni_visit$id_visit, visit_finale$id_visit)

# controllo: la coordinata da correggere è quella attesa
stopifnot(
  all(abs(visit_finale$lat[idx_corr] - correzioni_visit$lat_originale) < 1e-6),
  all(abs(visit_finale$lon[idx_corr] - correzioni_visit$lon_originale) < 1e-6)
)

visit_finale$lat[idx_corr] <- correzioni_visit$lat_corretta
visit_finale$lon[idx_corr] <- correzioni_visit$lon_corretta

if ("fonte_coordinate" %in% names(visit_finale))
  visit_finale$fonte_coordinate[idx_corr] <- "CORREZIONE_OSM"
if ("metodo_georef" %in% names(visit_finale))
  visit_finale$metodo_georef[idx_corr] <- "VERIFICA_OSM_2026-11-09"
if ("qc_coordinate" %in% names(visit_finale))
  visit_finale$qc_coordinate[idx_corr] <- "CORRETTA"

cat("\n========================================\n")
cat("COORDINATE VISIT CORRETTE\n")
cat("========================================\n")
print(correzioni_visit[, c("id_visit", "nome", "spostamento_m")])


# ============================================================
# 2. SELEZIONE DEI POI RILEVANTI PER LO SMART LOCKER
# ============================================================
#
# Non tutte le destinazioni presenti nel Digital Twin
# contribuiscono necessariamente alla dimensione VISIT
# utilizzata per la localizzazione degli Smart Locker.
#
# La selezione è già codificata nel master tramite
# keep_score_locker.
#
# Manteniamo quindi:
#
#   keep_score_locker == "SI"
#
# e POI dotati di coordinate geografiche.
# ============================================================

visit_score <- visit_finale %>%
  filter(
    keep_score_locker == "SI",
    !is.na(lat),
    !is.na(lon)
  )

cat("\n========================================\n")
cat("VISIT UTILIZZATO NELL'ANALISI\n")
cat("========================================\n")

cat(
  "POI georiferiti utilizzati:",
  nrow(visit_score),
  "\n"
)

tab_famiglie_input <- visit_score %>%
  count(
    macro_famiglia,
    name = "n_poi",
    sort = TRUE
  )

print(tab_famiglie_input)

# ============================================================
# ETICHETTE DESCRITTIVE DELLE FAMIGLIE VISIT
# ============================================================

visit_labels <- c(
  CULTURA_HERITAGE =
    "Cultura e patrimonio",
  SPETTACOLO =
    "Spettacolo",
  URBAN_LEISURE =
    "Parchi e spazi verdi urbani",
  MARE_COSTA =
    "Mare e costa",
  MERCATI_STORICI =
    "Mercati storici",
  RETAIL_DESTINATION =
    "Destinazioni commerciali"
)

# ============================================================
# 3. CONTROLLO DELLE SEI FAMIGLIE VISIT
# ============================================================

famiglie_visit <- c(
  "CULTURA_HERITAGE",
  "SPETTACOLO",
  "URBAN_LEISURE",
  "MARE_COSTA",
  "MERCATI_STORICI",
  "RETAIL_DESTINATION"
)

famiglie_presenti <-
  sort(unique(visit_score$macro_famiglia))

famiglie_mancanti <-
  setdiff(
    famiglie_visit,
    famiglie_presenti
  )

cat("\nFamiglie VISIT attese:\n")
print(famiglie_visit)

cat("\nFamiglie mancanti:\n")
print(famiglie_mancanti)

stopifnot(
  length(famiglie_mancanti) == 0
)


# ============================================================
# 4. CARICAMENTO DELLA BASE SPAZIALE
# ============================================================

hex_grid <- readRDS(path_hex)

stopifnot(
  inherits(hex_grid, "sf"),
  "hex_id" %in% names(hex_grid),
  nrow(hex_grid) > 0,
  !anyDuplicated(hex_grid$hex_id)
)

hex_grid <- hex_grid %>%
  st_make_valid() %>%
  st_transform(CRS_METRICO)

cat("\n========================================\n")
cat("BASE SPAZIALE\n")
cat("========================================\n")

cat("Esagoni:", nrow(hex_grid), "\n")
cat("EPSG:", st_crs(hex_grid)$epsg, "\n")


# ============================================================
# 5. CONVERSIONE DEI POI VISIT IN OGGETTO SPAZIALE
# ============================================================

visit_sf <- visit_score %>%
  st_as_sf(
    coords = c("lon", "lat"),
    crs = CRS_GEO,
    remove = FALSE
  ) %>%
  st_transform(CRS_METRICO)

stopifnot(
  st_crs(visit_sf)$epsg == CRS_METRICO,
  all(st_is_valid(visit_sf)),
  !any(st_is_empty(visit_sf))
)

cat(
  "EPSG VISIT:",
  st_crs(visit_sf)$epsg,
  "\n"
)


# ============================================================
# 6. QC SPAZIALE - AREA DI STUDIO
# ============================================================
#
# Il territorio di riferimento è ricostruito come unione
# degli esagoni della griglia comunale.
#
# Il controllo serve a identificare eventuali POI validati
# che ricadano fuori dall'area di studio.
#
# Il QC NON modifica automaticamente l'anagrafica:
# eventuali casi esterni restano visibili e verificabili.
# ============================================================

palermo_area <- hex_grid %>%
  summarise(
    geometry = st_union(geometry)
  )

visit_sf <- visit_sf %>%
  mutate(
    dentro_area_studio =
      lengths(
        st_intersects(
          geometry,
          palermo_area
        )
      ) > 0
  )

qc_area_studio <- visit_sf %>%
  st_drop_geometry() %>%
  count(
    dentro_area_studio,
    name = "n_poi"
  )

cat("\n========================================\n")
cat("QC AREA DI STUDIO\n")
cat("========================================\n")

print(qc_area_studio)

visit_fuori_area <- visit_sf %>%
  filter(!dentro_area_studio) %>%
  st_drop_geometry() %>%
  select(
    any_of(
      c(
        "id_visit",
        "nome",
        "macro_famiglia",
        "lat",
        "lon",
        "fonte_coordinate",
        "metodo_georef",
        "qc_coordinate"
      )
    )
  )

if (nrow(visit_fuori_area) > 0) {
  
  cat(
    "\nPOI VISIT fuori dall'area di studio:",
    nrow(visit_fuori_area),
    "\n"
  )
  
  print(
    as.data.frame(visit_fuori_area)
  )
}


# ============================================================
# 7. PUNTO RAPPRESENTATIVO DEGLI ESAGONI
# ============================================================
#
# Per misurare la prossimità territoriale utilizziamo un
# punto garantito all'interno di ciascun esagono.
#
# st_point_on_surface() evita che il punto rappresentativo
# cada all'esterno di geometrie eventualmente tagliate lungo
# il confine comunale.
# ============================================================

hex_centri <- hex_grid %>%
  select(
    hex_id,
    geometry
  ) %>%
  st_point_on_surface()


# ============================================================
# 8. FUNZIONE DI DISTANZA PER FAMIGLIA
# ============================================================
#
# Per ogni esagono:
#
# 1. selezioniamo i POI appartenenti a una famiglia VISIT;
# 2. individuiamo il POI più vicino;
# 3. calcoliamo la distanza in metri.
#
# Il CRS metrico EPSG:32633 permette di interpretare
# direttamente le distanze in metri.
# ============================================================

distanza_famiglia <- function(
    centri,
    punti,
    famiglia
) {
  
  target <- punti %>%
    filter(
      macro_famiglia == famiglia
    )
  
  if (nrow(target) == 0) {
    stop(
      paste(
        "Nessun POI disponibile per la famiglia:",
        famiglia
      )
    )
  }
  
  idx <- st_nearest_feature(
    centri,
    target
  )
  
  as.numeric(
    st_distance(
      centri,
      target[idx, ],
      by_element = TRUE
    )
  )
}


# ============================================================
# 8B. FUNZIONE DI CONTEGGIO ENTRO 500 M PER FAMIGLIA
# ============================================================
#
# Conta il numero di destinazioni della singola famiglia
# entro 500 m dal punto rappresentativo di ciascun esagono.
#
# Questi conteggi sono variabili territoriali grezze:
# NON sono ancora punteggi o normalizzazioni.
# ============================================================

conteggio_famiglia_entro <- function(
    centri,
    punti,
    famiglia,
    soglia_m = 500
) {

  target <- punti %>%
    filter(
      macro_famiglia == famiglia
    )

  if (nrow(target) == 0) {
    stop(
      paste(
        "Nessun POI disponibile per la famiglia:",
        famiglia
      )
    )
  }

  lengths(
    st_is_within_distance(
      centri,
      target,
      dist = soglia_m
    )
  )
}


# ============================================================
# 9. DISTANZE DALLE SEI FAMIGLIE VISIT
# ============================================================

hex_visit <- hex_grid %>%
  mutate(
    
    dist_cultura_heritage_m =
      distanza_famiglia(
        hex_centri,
        visit_sf,
        "CULTURA_HERITAGE"
      ),
    
    dist_spettacolo_m =
      distanza_famiglia(
        hex_centri,
        visit_sf,
        "SPETTACOLO"
      ),
    
    dist_urban_leisure_m =
      distanza_famiglia(
        hex_centri,
        visit_sf,
        "URBAN_LEISURE"
      ),
    
    dist_mare_costa_m =
      distanza_famiglia(
        hex_centri,
        visit_sf,
        "MARE_COSTA"
      ),
    
    dist_mercati_storici_m =
      distanza_famiglia(
        hex_centri,
        visit_sf,
        "MERCATI_STORICI"
      ),
    
    dist_retail_destination_m =
      distanza_famiglia(
        hex_centri,
        visit_sf,
        "RETAIL_DESTINATION"
      )
  )


# ============================================================
# 10. INDICATORI DI PROSSIMITÀ VISIT
# ============================================================
#
# dist_visit_nearest_m
# --------------------
# Distanza dalla destinazione VISIT più vicina,
# indipendentemente dalla famiglia.
#
# n_visit_family_300m / 500m / 800m
# ---------------------------------
# Numero di famiglie diverse che presentano almeno una
# destinazione entro la rispettiva soglia.
#
# n_visit_*_500m / n_visit_poi_500m
# -----------------------------------
# Conteggi grezzi delle destinazioni entro 500 m, per famiglia
# e nel complesso. Servono allo script 11 per costruire il
# punteggio VISIT senza introdurre scoring in questo layer.
#
# visit_present_500m
# ------------------
# TRUE se almeno una destinazione VISIT è presente entro 500 m.
# È una condizione di presenza territoriale, non un indicatore
# di domanda "alta".
#
# visit_500m
# ----------
# Alias di visit_present_500m mantenuto per retrocompatibilità.
#
# 300 m e 800 m vengono mantenuti come sensitivity check.
# ============================================================

hex_visit <- hex_visit %>%
  mutate(
    
    dist_visit_nearest_m = pmin(
      dist_cultura_heritage_m,
      dist_spettacolo_m,
      dist_urban_leisure_m,
      dist_mare_costa_m,
      dist_mercati_storici_m,
      dist_retail_destination_m,
      na.rm = TRUE
    ),
    
    n_visit_family_300m =
      (dist_cultura_heritage_m <= 300) +
      (dist_spettacolo_m <= 300) +
      (dist_urban_leisure_m <= 300) +
      (dist_mare_costa_m <= 300) +
      (dist_mercati_storici_m <= 300) +
      (dist_retail_destination_m <= 300),
    
    n_visit_family_500m =
      (dist_cultura_heritage_m <= 500) +
      (dist_spettacolo_m <= 500) +
      (dist_urban_leisure_m <= 500) +
      (dist_mare_costa_m <= 500) +
      (dist_mercati_storici_m <= 500) +
      (dist_retail_destination_m <= 500),
    
    n_visit_family_800m =
      (dist_cultura_heritage_m <= 800) +
      (dist_spettacolo_m <= 800) +
      (dist_urban_leisure_m <= 800) +
      (dist_mare_costa_m <= 800) +
      (dist_mercati_storici_m <= 800) +
      (dist_retail_destination_m <= 800),
    
    # Conteggi grezzi delle destinazioni entro 500 m
    n_visit_cultura_heritage_500m =
      conteggio_famiglia_entro(
        hex_centri,
        visit_sf,
        "CULTURA_HERITAGE",
        500
      ),

    n_visit_spettacolo_500m =
      conteggio_famiglia_entro(
        hex_centri,
        visit_sf,
        "SPETTACOLO",
        500
      ),

    n_visit_urban_leisure_500m =
      conteggio_famiglia_entro(
        hex_centri,
        visit_sf,
        "URBAN_LEISURE",
        500
      ),

    n_visit_mare_costa_500m =
      conteggio_famiglia_entro(
        hex_centri,
        visit_sf,
        "MARE_COSTA",
        500
      ),

    n_visit_mercati_storici_500m =
      conteggio_famiglia_entro(
        hex_centri,
        visit_sf,
        "MERCATI_STORICI",
        500
      ),

    n_visit_retail_destination_500m =
      conteggio_famiglia_entro(
        hex_centri,
        visit_sf,
        "RETAIL_DESTINATION",
        500
      ),

    n_visit_poi_500m =
      n_visit_cultura_heritage_500m +
      n_visit_spettacolo_500m +
      n_visit_urban_leisure_500m +
      n_visit_mare_costa_500m +
      n_visit_mercati_storici_500m +
      n_visit_retail_destination_500m,

    # Presenza territoriale VISIT usata nello screening.
    # Non rappresenta un livello "alto" di domanda.
    visit_present_500m =
      n_visit_poi_500m >= 1,

    # Alias mantenuto per compatibilità con 10/11/12
    visit_500m =
      visit_present_500m
  )


# ============================================================
# 10B. QC CONTEGGI VISIT ENTRO 500 M
# ============================================================

variabili_conteggio_visit_500m <- c(
  "n_visit_cultura_heritage_500m",
  "n_visit_spettacolo_500m",
  "n_visit_urban_leisure_500m",
  "n_visit_mare_costa_500m",
  "n_visit_mercati_storici_500m",
  "n_visit_retail_destination_500m"
)

qc_conteggi_visit <- hex_visit %>%
  st_drop_geometry() %>%
  summarise(
    across(
      all_of(variabili_conteggio_visit_500m),
      list(
        hex_positivi = ~ sum(.x > 0),
        massimo = ~ max(.x)
      )
    ),
    n_hex_visit_presenti =
      sum(visit_present_500m),
    max_poi_500m =
      max(n_visit_poi_500m)
  )

cat("\n========================================\n")
cat("QC CONTEGGI VISIT ENTRO 500 M\n")
cat("========================================\n")

print(
  as.data.frame(qc_conteggi_visit)
)

stopifnot(
  all(
    hex_visit$n_visit_poi_500m ==
      rowSums(
        st_drop_geometry(hex_visit)[
          variabili_conteggio_visit_500m
        ]
      )
  ),
  all(
    hex_visit$n_visit_family_500m ==
      rowSums(
        st_drop_geometry(hex_visit)[
          variabili_conteggio_visit_500m
        ] > 0
      )
  ),
  all(
    hex_visit$visit_present_500m ==
      (hex_visit$n_visit_poi_500m >= 1)
  ),
  identical(
    hex_visit$visit_500m,
    hex_visit$visit_present_500m
  )
)


# ============================================================
# 11. QC DELLE DISTANZE
# ============================================================

variabili_distanza_visit <- c(
  "dist_cultura_heritage_m",
  "dist_spettacolo_m",
  "dist_urban_leisure_m",
  "dist_mare_costa_m",
  "dist_mercati_storici_m",
  "dist_retail_destination_m"
)

qc_na_distanze <- hex_visit %>%
  st_drop_geometry() %>%
  summarise(
    across(
      all_of(variabili_distanza_visit),
      ~ sum(is.na(.x))
    )
  )

cat("\n========================================\n")
cat("QC DISTANZE VISIT\n")
cat("========================================\n")

print(
  as.data.frame(qc_na_distanze)
)

stopifnot(
  sum(
    is.na(
      hex_visit$dist_visit_nearest_m
    )
  ) == 0
)


# ============================================================
# 12. QC COERENZA DELLA DISTANZA VISIT COMPLESSIVA
# ============================================================
#
# dist_visit_nearest_m deve coincidere con il minimo delle
# sei distanze per famiglia.
# ============================================================

qc_coerenza_visit <- hex_visit %>%
  st_drop_geometry() %>%
  mutate(
    
    dist_min_6_famiglie = pmin(
      dist_cultura_heritage_m,
      dist_spettacolo_m,
      dist_urban_leisure_m,
      dist_mare_costa_m,
      dist_mercati_storici_m,
      dist_retail_destination_m,
      na.rm = TRUE
    ),
    
    differenza = abs(
      dist_visit_nearest_m -
        dist_min_6_famiglie
    )
  )

differenza_max_visit <- max(
  qc_coerenza_visit$differenza,
  na.rm = TRUE
)

cat(
  "\nDifferenza massima distanza VISIT:",
  differenza_max_visit,
  "m\n"
)

stopifnot(
  differenza_max_visit <= 0.001
)


# ============================================================
# 13. SENSITIVITY CHECK 300 / 500 / 800 M
# ============================================================
#
# La soglia principale resta 500 m.
#
# 300 m e 800 m servono a verificare quanto la copertura
# territoriale cambi adottando un raggio più restrittivo
# o più ampio.
# ============================================================

tab_visit_sensibilita <- tibble(
  soglia = c(
    "300 m",
    "500 m",
    "800 m"
  ),
  
  n_hex = c(
    sum(
      hex_visit$n_visit_family_300m >= 1,
      na.rm = TRUE
    ),
    
    sum(
      hex_visit$n_visit_family_500m >= 1,
      na.rm = TRUE
    ),
    
    sum(
      hex_visit$n_visit_family_800m >= 1,
      na.rm = TRUE
    )
  )
) %>%
  mutate(
    pct_hex = round(
      100 * n_hex / nrow(hex_visit),
      1
    )
  )

cat("\n========================================\n")
cat("SENSITIVITY CHECK VISIT\n")
cat("========================================\n")

print(tab_visit_sensibilita)


# ============================================================
# 14. COPERTURA TERRITORIALE DELLE SEI FAMIGLIE
# ============================================================

tab_visit_famiglie <- visit_sf %>%
  st_drop_geometry() %>%
  count(
    macro_famiglia,
    name = "n_destinazioni"
  ) %>%
  mutate(
    famiglia_descrizione =
      unname(
        visit_labels[macro_famiglia]
      )
  ) %>%
  select(
    macro_famiglia,
    famiglia_descrizione,
    n_destinazioni
  ) %>%
  arrange(
    desc(n_destinazioni)
  )

write.csv(
  tab_visit_famiglie,
  "data/audit/qc_visit_famiglie_final.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\n========================================\n")
cat("COPERTURA DELLE FAMIGLIE VISIT\n")
cat("========================================\n")

print(tab_visit_famiglie)


# ============================================================
# 15. DISTRIBUZIONE DELLE DISTANZE
# ============================================================

tab_visit_distanze <- hex_visit %>%
  st_drop_geometry() %>%
  summarise(
    across(
      all_of(
        c(
          variabili_distanza_visit,
          "dist_visit_nearest_m"
        )
      ),
      list(
        min = ~ min(.x, na.rm = TRUE),
        mediana = ~ median(.x, na.rm = TRUE),
        media = ~ mean(.x, na.rm = TRUE),
        max = ~ max(.x, na.rm = TRUE)
      )
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = c(
      "indicatore",
      ".value"
    ),
    names_pattern =
      "(.+)_(min|mediana|media|max)$"
  ) %>%
  mutate(
    across(
      c(
        min,
        mediana,
        media,
        max
      ),
      ~ round(.x, 1)
    )
  )

cat("\n========================================\n")
cat("DISTRIBUZIONE DISTANZE VISIT\n")
cat("========================================\n")

print(
  as.data.frame(tab_visit_distanze)
)


# ============================================================
# 16. QC NUMERO DI FAMIGLIE ENTRO 500 M
# ============================================================

tab_n_famiglie_500 <- hex_visit %>%
  st_drop_geometry() %>%
  count(
    n_visit_family_500m,
    name = "n_hex"
  ) %>%
  arrange(
    n_visit_family_500m
  ) %>%
  mutate(
    pct_hex = round(
      100 * n_hex / sum(n_hex),
      1
    )
  )

cat("\n--- NUMERO DI FAMIGLIE ENTRO 500 M ---\n")

print(tab_n_famiglie_500)


# ============================================================
# 17. SALVATAGGIO TABELLE
# ============================================================

write.csv(
  tab_visit_famiglie,
  "outputs/tables/tab_6_visit_famiglie.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  tab_visit_sensibilita,
  "outputs/tables/tab_6_visit_sensibilita.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  tab_visit_distanze,
  "outputs/tables/tab_6_visit_distanze.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Manteniamo anche gli output di audit già utilizzati
# dalla precedente pipeline.

write.csv(
  tab_visit_sensibilita,
  "data/audit/qc_visit_soglie_final.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


write.csv(
  tab_visit_famiglie,
  "data/audit/qc_visit_famiglie_final.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# ============================================================
# 18. SALVATAGGIO LAYER VISIT
# ============================================================

saveRDS(
  visit_sf,
  "data/processed/visit_poi_final_palermo.rds"
)

saveRDS(
  hex_visit,
  "data/processed/hex_visit_final_300m_palermo.rds"
)
# Confine dell'area di studio ricostruito dalla griglia
confine_palermo_m <- hex_grid %>%
  summarise(
    geometry = st_union(geometry)
  )

# ============================================================
# 19. FIGURA 6.5 - DESTINAZIONI VISIT
# ============================================================
#
# Rappresentazione delle destinazioni urbane utilizzate
# nella dimensione VISIT.
#
# Le sei famiglie sono distinte cromaticamente.
# Il pannello laterale sintetizza:
#
# - numero complessivo di destinazioni VISIT;
# - numerosità delle sei famiglie.
#
# Nessuna modifica alla costruzione metodologica di VISIT:
# questa sezione riguarda esclusivamente la rappresentazione.
# ============================================================


# ------------------------------------------------------------
# 19.1 KPI
# ------------------------------------------------------------

kpi_visit_totale <-
  nrow(visit_sf)

kpi_visit_cultura <-
  sum(
    visit_sf$macro_famiglia == "CULTURA_HERITAGE",
    na.rm = TRUE
  )

kpi_visit_spettacolo <-
  sum(
    visit_sf$macro_famiglia == "SPETTACOLO",
    na.rm = TRUE
  )

kpi_visit_leisure <-
  sum(
    visit_sf$macro_famiglia == "URBAN_LEISURE",
    na.rm = TRUE
  )

kpi_visit_mare <-
  sum(
    visit_sf$macro_famiglia == "MARE_COSTA",
    na.rm = TRUE
  )

kpi_visit_mercati <-
  sum(
    visit_sf$macro_famiglia == "MERCATI_STORICI",
    na.rm = TRUE
  )

kpi_visit_retail <-
  sum(
    visit_sf$macro_famiglia == "RETAIL_DESTINATION",
    na.rm = TRUE
  )


# ------------------------------------------------------------
# 19.2 COLORI DELLE SEI FAMIGLIE VISIT
# ------------------------------------------------------------
#
# Palette distinta ma coerente con la grammatica grafica
# generale della tesi.
#
# VISIT mantiene come colore identitario l'arancio.
# Le singole famiglie sono differenziate per rendere
# immediatamente leggibile la composizione territoriale.
# ------------------------------------------------------------

COL_VISIT_CULTURA <-
  "#FF2D95"

COL_VISIT_SPETTACOLO <-
  "#A3155E"

COL_VISIT_LEISURE <-
  "#FF8CC6"

COL_VISIT_MARE <-
  "#FF8CC6"

COL_VISIT_MERCATI <-
  "#A3155E"

COL_VISIT_RETAIL <-
  "#FF2D95"


# ------------------------------------------------------------
# 19.3 MAPPA VISIT
# ------------------------------------------------------------

fig_mappa_visit <-
  ggplot() +
  
  # ----------------------------------------------------------
# TERRITORIO / GRIGLIA STANDARD
# ----------------------------------------------------------

geom_sf(
  data = hex_grid,
  fill = "#FCFCFD",
  color = "#C7CDD2",
  linewidth = 0.16
) +
  
  
  # ----------------------------------------------------------
# DESTINAZIONI VISIT
# ----------------------------------------------------------

geom_sf(
  data = visit_sf,
  aes(
    color = macro_famiglia,
    shape = macro_famiglia
  ),
  size = 2.7,
  stroke = 0.9,
  alpha = 0.95
) +

# forme: distinguono le famiglie dentro la stessa famiglia di colore (magenta)
scale_shape_manual(
  values = c(
    CULTURA_HERITAGE = 16,
    SPETTACOLO = 15,
    URBAN_LEISURE = 17,
    MARE_COSTA = 18,
    MERCATI_STORICI = 18,
    RETAIL_DESTINATION = 1
  ),
  breaks = c(
    "CULTURA_HERITAGE",
    "SPETTACOLO",
    "URBAN_LEISURE",
    "MARE_COSTA",
    "MERCATI_STORICI",
    "RETAIL_DESTINATION"
  ),
  labels = visit_labels,
  name = "Famiglia VISIT"
) +
  
  
  # ----------------------------------------------------------
# COLORI PER FAMIGLIA
# ----------------------------------------------------------

scale_color_manual(
  
  values = c(
    CULTURA_HERITAGE =
      COL_VISIT_CULTURA,
    
    SPETTACOLO =
      COL_VISIT_SPETTACOLO,
    
    URBAN_LEISURE =
      COL_VISIT_LEISURE,
    
    MARE_COSTA =
      COL_VISIT_MARE,
    
    MERCATI_STORICI =
      COL_VISIT_MERCATI,
    
    RETAIL_DESTINATION =
      COL_VISIT_RETAIL
  ),
  
  breaks = c(
    "CULTURA_HERITAGE",
    "SPETTACOLO",
    "URBAN_LEISURE",
    "MARE_COSTA",
    "MERCATI_STORICI",
    "RETAIL_DESTINATION"
  ),
  
  labels = visit_labels,
  
  name = "Famiglia VISIT"
) +
  
  
  # ----------------------------------------------------------
# CONTORNO COMUNALE
# ----------------------------------------------------------

geom_sf(
  data = confine_palermo_m,
  fill = NA,
  color = "#34414A",
  linewidth = 0.32
) +
  
  
  # ----------------------------------------------------------
# COORDINATE
# ----------------------------------------------------------

coord_sf(
  datum = NA,
  expand = FALSE
) +
  
  
  # ----------------------------------------------------------
# STILE
# ----------------------------------------------------------

theme_void(
  base_family = FONT_FAMILY
) +
  
  theme(
    
    plot.background =
      element_rect(
        fill = COL_BACKGROUND,
        color = NA
      ),
    
    panel.background =
      element_rect(
        fill = COL_BACKGROUND,
        color = NA
      ),
    
    legend.position =
      "right",
    
    legend.title =
      element_text(
        family = FONT_FAMILY,
        size = 9.5,
        face = "bold",
        color = COL_TEXT
      ),
    
    legend.text =
      element_text(
        family = FONT_FAMILY,
        size = 8.2,
        color = COL_TEXT_SECONDARY
      ),
    
    legend.key.height =
      unit(
        5.5,
        "mm"
      ),
    
    legend.key.width =
      unit(
        5,
        "mm"
      ),
    
    legend.spacing.y =
      unit(
        1,
        "mm"
      ),
    
    plot.margin =
      margin(
        t = 2,
        r = 4,
        b = 2,
        l = 0
      )
  )


# ------------------------------------------------------------
# 19.4 FUNZIONE DI SUPPORTO PER IL PANNELLO KPI
# ------------------------------------------------------------

kpi_visit_df <-
  tibble(
    
    valore = c(
      kpi_visit_cultura,
      kpi_visit_spettacolo,
      kpi_visit_leisure,
      kpi_visit_mare,
      kpi_visit_mercati,
      kpi_visit_retail
    ),
    
    etichetta = c(
      "cultura e patrimonio",
      "spettacolo",
      "parchi e spazi verdi",
      "mare e costa",
      "mercati storici",
      "destinazioni commerciali"
    ),
    
    colore = c(
      COL_VISIT_CULTURA,
      COL_VISIT_SPETTACOLO,
      COL_VISIT_LEISURE,
      COL_VISIT_MARE,
      COL_VISIT_MERCATI,
      COL_VISIT_RETAIL
    )
  )


# ------------------------------------------------------------
# 19.5 PANNELLO KPI
# ------------------------------------------------------------

fig_kpi_visit <-
  ggplot() +
  
  # ----------------------------------------------------------
# KPI PRINCIPALE
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.94,
  label = format(
    kpi_visit_totale,
    big.mark = ".",
    decimal.mark = ","
  ),
  hjust = 0,
  family = FONT_FAMILY,
  fontface = "bold",
  size = 8,
  color = COL_TEXT
) +
  
  annotate(
    "text",
    x = 0,
    y = 0.895,
    label = "destinazioni VISIT",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.8,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.855,
    label = "6 famiglie territoriali",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.1,
    color = COL_TEXT_CAPTION
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 0.85,
    y = 0.81,
    yend = 0.81,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # ----------------------------------------------------------
# KPI DELLE SEI FAMIGLIE
# ----------------------------------------------------------

geom_text(
  data =
    kpi_visit_df %>%
    mutate(
      y = c(
        0.73,
        0.61,
        0.49,
        0.37,
        0.25,
        0.13
      )
    ),
  aes(
    x = 0,
    y = y,
    label = valore,
    color = colore
  ),
  hjust = 0,
  family = FONT_FAMILY,
  fontface = "bold",
  size = 6.2,
  show.legend = FALSE
) +
  
  geom_text(
    data =
      kpi_visit_df %>%
      mutate(
        y = c(
          0.73,
          0.61,
          0.49,
          0.37,
          0.25,
          0.13
        )
      ),
    aes(
      x = 0,
      y = y - 0.045,
      label = etichetta
    ),
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.25,
    color = COL_TEXT_SECONDARY
  ) +
  
  
  # ----------------------------------------------------------
# SEPARATORI
# ----------------------------------------------------------

annotate(
  "segment",
  x = 0,
  xend = 0.85,
  y = 0.655,
  yend = 0.655,
  linewidth = 0.3,
  color = "#D9DEE2"
) +
  
  annotate(
    "segment",
    x = 0,
    xend = 0.85,
    y = 0.535,
    yend = 0.535,
    linewidth = 0.3,
    color = "#D9DEE2"
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 0.85,
    y = 0.415,
    yend = 0.415,
    linewidth = 0.3,
    color = "#D9DEE2"
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 0.85,
    y = 0.295,
    yend = 0.295,
    linewidth = 0.3,
    color = "#D9DEE2"
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 0.85,
    y = 0.175,
    yend = 0.175,
    linewidth = 0.3,
    color = "#D9DEE2"
  ) +
  
  
  # ----------------------------------------------------------
# SPAZIO GRAFICO
# ----------------------------------------------------------

scale_color_identity() +
  
  coord_cartesian(
    xlim = c(0, 1),
    ylim = c(0, 1),
    clip = "off"
  ) +
  
  theme_void(
    base_family = FONT_FAMILY
  ) +
  
  theme(
    
    plot.background =
      element_rect(
        fill = COL_BACKGROUND,
        color = NA
      ),
    
    plot.margin =
      margin(
        t = 5,
        r = 5,
        b = 5,
        l = 10
      )
  )


# ------------------------------------------------------------
# 19.6 COMPOSIZIONE PATCHWORK
# ------------------------------------------------------------

fig_visit_poi <-
  
  (
    fig_mappa_visit |
      fig_kpi_visit
  ) +
  
  patchwork::plot_layout(
    widths = c(
      3.15,
      1
    )
  ) +
  
  patchwork::plot_annotation(
    
    title =
      "Destinazioni VISIT",
    
    subtitle =
      paste0(
        "Attrattori territoriali considerati ",
        "nella dimensione VISIT"
      ),
    
    theme =
      theme(
        
        plot.background =
          element_rect(
            fill = COL_BACKGROUND,
            color = NA
          ),
        
        plot.title =
          element_text(
            family = FONT_FAMILY,
            size = TITLE_SIZE,
            face = "bold",
            color = COL_TEXT,
            hjust = 0,
            margin = margin(
              b = 5
            )
          ),
        
        plot.subtitle =
          element_text(
            family = FONT_FAMILY,
            size = SUBTITLE_SIZE,
            color = COL_TEXT_SECONDARY,
            hjust = 0,
            margin = margin(
              b = 10
            )
          ),
        
        plot.margin =
          margin(
            t = 14,
            r = 16,
            b = 14,
            l = 16
          )
      )
  )


# ------------------------------------------------------------
# 19.7 ESPORTAZIONE FIGURA PRINCIPALE
# ------------------------------------------------------------

path_fig_visit <-
  "outputs/figures/fig_05_visit_destinazioni_palermo.jpg"


salva_figura_tesi(
  plot = fig_visit_poi,
  filename = path_fig_visit,
  width = FIG_WIDTH,
  height = FIG_HEIGHT
)


# ============================================================
# 20. FIGURA SECONDARIA - COPERTURA VISIT ENTRO 500 M
# ============================================================
#
# Output mantenuto per documentazione / appendice.
#
# Rappresenta la regola:
#
#   almeno una destinazione VISIT entro 500 m.
#
# NON rappresenta lo screening finale.
# ============================================================


fig_visit_500 <-
  ggplot() +
  
  # ----------------------------------------------------------
# GRIGLIA NEUTRA
# ----------------------------------------------------------

geom_sf(
  data = hex_visit,
  fill = "#FCFCFD",
  color = "#C7CDD2",
  linewidth = 0.16
) +
  
  
  # ----------------------------------------------------------
# ESAGONI CON PRESENZA VISIT
# ----------------------------------------------------------

geom_sf(
  data =
    hex_visit %>%
    filter(
      visit_present_500m
    ),
  fill = COL_VISIT,
  color = "#FFFFFF",
  linewidth = 0.05
) +
  
  
  # ----------------------------------------------------------
# CONTORNO COMUNALE
# ----------------------------------------------------------

geom_sf(
  data = confine_palermo_m,
  fill = NA,
  color = "#34414A",
  linewidth = 0.32
) +
  
  
  # ----------------------------------------------------------
# COORDINATE
# ----------------------------------------------------------

coord_sf(
  datum = NA,
  expand = FALSE
) +
  
  
  # ----------------------------------------------------------
# TESTI
# ----------------------------------------------------------

labs(
  
  title =
    "Copertura territoriale VISIT",
  
  subtitle =
    paste0(
      "Esagoni con almeno una destinazione ",
      "VISIT entro 500 m"
    )
) +
  
  
  # ----------------------------------------------------------
# STILE
# ----------------------------------------------------------

theme_void(
  base_family = FONT_FAMILY
) +
  
  theme(
    
    plot.background =
      element_rect(
        fill = COL_BACKGROUND,
        color = NA
      ),
    
    panel.background =
      element_rect(
        fill = COL_BACKGROUND,
        color = NA
      ),
    
    plot.title =
      element_text(
        family = FONT_FAMILY,
        size = TITLE_SIZE,
        face = "bold",
        color = COL_TEXT,
        hjust = 0,
        margin = margin(
          b = 5
        )
      ),
    
    plot.subtitle =
      element_text(
        family = FONT_FAMILY,
        size = SUBTITLE_SIZE,
        color = COL_TEXT_SECONDARY,
        hjust = 0,
        margin = margin(
          b = 10
        )
      ),
    
    plot.margin =
      margin(
        t = 14,
        r = 16,
        b = 14,
        l = 16
      )
  )


path_fig_visit_500 <-
  "outputs/figures/fig_visit_copertura_500m_palermo.jpg"


salva_figura_tesi(
  plot = fig_visit_500,
  filename = path_fig_visit_500,
  width = FIG_WIDTH,
  height = FIG_HEIGHT
)


# ------------------------------------------------------------
# 20.1 CONTROLLO FIGURE
# ------------------------------------------------------------

cat(
  "\nFigura VISIT principale:",
  file.exists(path_fig_visit),
  "\n"
)

cat(
  "Figura VISIT copertura:",
  file.exists(path_fig_visit_500),
  "\n"
)

cat(
  "Destinazioni VISIT:",
  kpi_visit_totale,
  "\n"
)

cat(
  "Cultura e patrimonio:",
  kpi_visit_cultura,
  "\n"
)

cat(
  "Spettacolo:",
  kpi_visit_spettacolo,
  "\n"
)

cat(
  "Parchi e spazi verdi:",
  kpi_visit_leisure,
  "\n"
)

cat(
  "Mare e costa:",
  kpi_visit_mare,
  "\n"
)

cat(
  "Mercati storici:",
  kpi_visit_mercati,
  "\n"
)

cat(
  "Destinazioni commerciali:",
  kpi_visit_retail,
  "\n"
)


# ============================================================
# 21. QC FINALE
# ============================================================

stopifnot(
  nrow(hex_visit) == nrow(hex_grid),
  !anyDuplicated(hex_visit$hex_id),
  all(st_is_valid(hex_visit)),
  st_crs(hex_visit)$epsg == CRS_METRICO,
  all(
    hex_visit$n_visit_family_300m >= 0 &
      hex_visit$n_visit_family_300m <= 6
  ),
  all(
    hex_visit$n_visit_family_500m >= 0 &
      hex_visit$n_visit_family_500m <= 6
  ),
  all(
    hex_visit$n_visit_family_800m >= 0 &
      hex_visit$n_visit_family_800m <= 6
  ),
  all(
    hex_visit$n_visit_poi_500m >= 0
  ),
  all(
    hex_visit$n_visit_family_500m ==
      rowSums(
        st_drop_geometry(hex_visit)[
          variabili_conteggio_visit_500m
        ] > 0
      )
  ),
  identical(
    hex_visit$visit_500m,
    hex_visit$visit_present_500m
  )
)

file_output <- c(
  "data/processed/visit_poi_final_palermo.rds",
  "data/processed/hex_visit_final_300m_palermo.rds",
  "data/audit/qc_visit_soglie_final.csv",
  "data/audit/qc_visit_famiglie_final.csv",
  "outputs/tables/tab_6_visit_famiglie.csv",
  "outputs/tables/tab_6_visit_sensibilita.csv",
  "outputs/tables/tab_6_visit_distanze.csv",
  "outputs/figures/fig_05_visit_destinazioni_palermo.jpg",
  "outputs/figures/fig_visit_copertura_500m_palermo.jpg"
)

cat("\n========================================\n")
cat("QC FINALE VISIT\n")
cat("========================================\n")

cat(
  "POI utilizzati:",
  nrow(visit_sf),
  "\n"
)

cat(
  "Esagoni:",
  nrow(hex_visit),
  "\n"
)

cat(
  "Esagoni con presenza VISIT a 500 m:",
  sum(
    hex_visit$visit_500m,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Quota esagoni VISIT:",
  round(
    100 *
      mean(
        hex_visit$visit_500m,
        na.rm = TRUE
      ),
    1
  ),
  "%\n"
)

cat(
  "EPSG:",
  st_crs(hex_visit)$epsg,
  "\n"
)

cat(
  "Geometrie valide:",
  all(st_is_valid(hex_visit)),
  "\n"
)

print(
  data.frame(
    file = file_output,
    esiste = file.exists(file_output)
  )
)

cat(
  "\n04_integrazione_visit.R COMPLETATO.\n"
)

