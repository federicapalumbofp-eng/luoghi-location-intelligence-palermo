## ============================================================
## P03_unione_geografia_censimento.R
##
## Unione tra:
##   - geometrie delle sezioni di censimento 2021;
##   - variabili e indicatori censuari ISTAT 2023.
##
## INPUT:
##   data/processed/master_geo_sezioni_palermo.rds
##   data/processed/census_features_2023_palermo.rds
##
## OUTPUT:
##   data/processed/master_geo_census_2023_palermo.rds
##   data/processed/master_geo_census_2023_palermo.geojson
##   data/processed/master_geo_census_2023_palermo.csv
##   data/processed/controllo_sezioni_senza_dati_2023.csv
##
## Unità di analisi:
##   una riga = una sezione di censimento ISTAT 2021
##
## Chiave di unione:
##   geo_id_sezione
## ============================================================


## ------------------------------------------------------------
## 1. PACCHETTI
## ------------------------------------------------------------

library(sf)
library(dplyr)
library(readr)
library(stringr)


## ------------------------------------------------------------
## 2. PERCORSI
## ------------------------------------------------------------

output_dir <- "data/processed"

path_geo <- file.path(
  output_dir,
  "master_geo_sezioni_palermo.rds"
)

path_census <- file.path(
  output_dir,
  "census_features_2023_palermo.rds"
)

if (!dir.exists(output_dir)) {
  dir.create(
    output_dir,
    recursive = TRUE
  )
}

if (!file.exists(path_geo)) {
  stop(
    paste0(
      "File geografico non trovato:\n",
      normalizePath(
        path_geo,
        mustWork = FALSE
      ),
      "\n\nEsegui prima lo script P01_preparazione_geografia_istat.R."
    )
  )
}

if (!file.exists(path_census)) {
  stop(
    paste0(
      "File censuario non trovato:\n",
      normalizePath(
        path_census,
        mustWork = FALSE
      ),
      "\n\nEsegui prima lo script P02_preparazione_censimento_istat.R."
    )
  )
}


## ------------------------------------------------------------
## 3. LETTURA DEI DATASET
## ------------------------------------------------------------

master_geo <- readRDS(
  path_geo
)

census_features <- readRDS(
  path_census
)

if (!inherits(master_geo, "sf")) {
  stop(
    paste0(
      "Il file geografico non è un oggetto sf:\n",
      path_geo
    )
  )
}

if (inherits(census_features, "sf")) {
  warning(
    paste0(
      "Il dataset censuario contiene una geometria. ",
      "La geometria verrà rimossa prima del join."
    )
  )
  
  census_features <- census_features %>%
    st_drop_geometry()
}

message(
  "Sezioni nel dataset geografico: ",
  nrow(master_geo)
)

message(
  "Sezioni nel dataset censuario: ",
  nrow(census_features)
)

message(
  "Variabili nel dataset geografico: ",
  ncol(master_geo)
)

message(
  "Variabili nel dataset censuario: ",
  ncol(census_features)
)


## ------------------------------------------------------------
## 4. FUNZIONI DI SUPPORTO
## ------------------------------------------------------------

normalizza_id <- function(x) {
  
  x %>%
    as.character() %>%
    str_remove("\\.0$") %>%
    str_trim()
}


divisione_sicura <- function(numeratore, denominatore) {
  
  ifelse(
    is.na(numeratore) |
      is.na(denominatore) |
      denominatore <= 0,
    NA_real_,
    numeratore / denominatore
  )
}


## ------------------------------------------------------------
## 5. CONTROLLO DELLA CHIAVE DI JOIN
## ------------------------------------------------------------

chiave_join <- "geo_id_sezione"

if (!chiave_join %in% names(master_geo)) {
  stop(
    paste0(
      "La chiave ",
      chiave_join,
      " non è presente nel dataset geografico.\n\n",
      "Colonne disponibili:\n",
      paste(
        names(master_geo),
        collapse = ", "
      )
    )
  )
}

if (!chiave_join %in% names(census_features)) {
  stop(
    paste0(
      "La chiave ",
      chiave_join,
      " non è presente nel dataset censuario.\n\n",
      "Colonne disponibili:\n",
      paste(
        names(census_features),
        collapse = ", "
      )
    )
  )
}


## ------------------------------------------------------------
## 6. NORMALIZZAZIONE DELLA CHIAVE
## ------------------------------------------------------------

master_geo <- master_geo %>%
  mutate(
    geo_id_sezione = normalizza_id(
      geo_id_sezione
    )
  )

census_features <- census_features %>%
  mutate(
    geo_id_sezione = normalizza_id(
      geo_id_sezione
    )
  )


## ------------------------------------------------------------
## 7. CONTROLLO DEGLI ID MANCANTI
## ------------------------------------------------------------

id_geo_mancanti <- master_geo %>%
  st_drop_geometry() %>%
  filter(
    is.na(geo_id_sezione) |
      geo_id_sezione == ""
  )

id_census_mancanti <- census_features %>%
  filter(
    is.na(geo_id_sezione) |
      geo_id_sezione == ""
  )

if (nrow(id_geo_mancanti) > 0) {
  stop(
    paste0(
      "Sono presenti ",
      nrow(id_geo_mancanti),
      " righe senza geo_id_sezione nel dataset geografico."
    )
  )
}

if (nrow(id_census_mancanti) > 0) {
  stop(
    paste0(
      "Sono presenti ",
      nrow(id_census_mancanti),
      " righe senza geo_id_sezione nel dataset censuario."
    )
  )
}


## ------------------------------------------------------------
## 8. CONTROLLO DEGLI ID DUPLICATI
## ------------------------------------------------------------

duplicati_geo <- master_geo %>%
  st_drop_geometry() %>%
  count(
    geo_id_sezione,
    name = "numero_occorrenze"
  ) %>%
  filter(
    numero_occorrenze > 1
  )

duplicati_census <- census_features %>%
  count(
    geo_id_sezione,
    name = "numero_occorrenze"
  ) %>%
  filter(
    numero_occorrenze > 1
  )

if (nrow(duplicati_geo) > 0) {
  
  print(
    duplicati_geo
  )
  
  stop(
    paste0(
      "Sono presenti ",
      nrow(duplicati_geo),
      " geo_id_sezione duplicati nel dataset geografico."
    )
  )
}

if (nrow(duplicati_census) > 0) {
  
  print(
    duplicati_census
  )
  
  stop(
    paste0(
      "Sono presenti ",
      nrow(duplicati_census),
      " geo_id_sezione duplicati nel dataset censuario."
    )
  )
}

message(
  "Controllo duplicati completato: le chiavi sono univoche."
)


## ------------------------------------------------------------
## 9. CONTROLLO PRELIMINARE DELLE CORRISPONDENZE
## ------------------------------------------------------------

id_geo_senza_census <- master_geo %>%
  st_drop_geometry() %>%
  select(
    geo_id_sezione
  ) %>%
  anti_join(
    census_features %>%
      select(
        geo_id_sezione
      ),
    by = "geo_id_sezione"
  )

id_census_senza_geo <- census_features %>%
  select(
    geo_id_sezione
  ) %>%
  anti_join(
    master_geo %>%
      st_drop_geometry() %>%
      select(
        geo_id_sezione
      ),
    by = "geo_id_sezione"
  )

message(
  "Sezioni geografiche senza riga censuaria: ",
  nrow(id_geo_senza_census)
)

message(
  "Righe censuarie senza geometria: ",
  nrow(id_census_senza_geo)
)


## ------------------------------------------------------------
## 10. CONTROLLO DELLE COLONNE OMONIME
## ------------------------------------------------------------

colonne_comuni <- intersect(
  setdiff(
    names(master_geo),
    c(
      "geo_id_sezione",
      attr(master_geo, "sf_column")
    )
  ),
  setdiff(
    names(census_features),
    "geo_id_sezione"
  )
)

if (length(colonne_comuni) > 0) {
  stop(
    paste0(
      "I due dataset contengono colonne omonime oltre alla chiave di join:\n",
      paste(
        colonne_comuni,
        collapse = ", "
      ),
      "\n\nRinomina o rimuovi queste colonne prima di eseguire il join."
    )
  )
}


## ------------------------------------------------------------
## 11. JOIN GEOGRAFIA + CENSIMENTO
## ------------------------------------------------------------

numero_righe_geo_prima_join <- nrow(
  master_geo
)

master_geo_census <- master_geo %>%
  left_join(
    census_features,
    by = "geo_id_sezione"
  )

if (nrow(master_geo_census) != numero_righe_geo_prima_join) {
  stop(
    paste0(
      "Il numero di righe è cambiato dopo il join.\n",
      "Prima del join: ",
      numero_righe_geo_prima_join,
      "\n",
      "Dopo il join: ",
      nrow(master_geo_census),
      "\n\nControlla l'univocità della chiave geo_id_sezione."
    )
  )
}

message(
  "Join completato: ",
  nrow(master_geo_census),
  " sezioni."
)


## ------------------------------------------------------------
## 12. CONTROLLO DELLE VARIABILI NECESSARIE
## ------------------------------------------------------------

variabili_necessarie <- c(
  "demo_popolazione_totale",
  "fam_famiglie_totali",
  "house_abitazioni_totali",
  "geo_superficie_km2"
)

variabili_necessarie_mancanti <- setdiff(
  variabili_necessarie,
  names(master_geo_census)
)

if (length(variabili_necessarie_mancanti) > 0) {
  stop(
    paste0(
      "Nel dataset unito mancano le seguenti variabili necessarie:\n",
      paste(
        variabili_necessarie_mancanti,
        collapse = ", "
      )
    )
  )
}


## ------------------------------------------------------------
## 13. DISPONIBILITÀ DEI DATI CENSUARI
## ------------------------------------------------------------

master_geo_census <- master_geo_census %>%
  mutate(
    
    census_dati_2023_disponibili =
      !is.na(
        demo_popolazione_totale
      ),
    
    census_stato_disponibilita = case_when(
      
      census_dati_2023_disponibili ~
        "Dati censuari 2023 disponibili",
      
      !census_dati_2023_disponibili ~
        "Dati censuari 2023 non disponibili",
      
      TRUE ~
        "Da verificare"
    )
  )


## ------------------------------------------------------------
## 14. INDICATORI DI DENSITÀ
## ------------------------------------------------------------

master_geo_census <- master_geo_census %>%
  mutate(
    
    demo_densita_popolazione_km2 =
      divisione_sicura(
        demo_popolazione_totale,
        geo_superficie_km2
      ),
    
    fam_densita_famiglie_km2 =
      divisione_sicura(
        fam_famiglie_totali,
        geo_superficie_km2
      ),
    
    house_densita_abitazioni_km2 =
      divisione_sicura(
        house_abitazioni_totali,
        geo_superficie_km2
      )
  )


## ------------------------------------------------------------
## 15. CONTROLLO DEGLI INDICATORI DI DENSITÀ
## ------------------------------------------------------------

densita_negative <- master_geo_census %>%
  st_drop_geometry() %>%
  filter(
    demo_densita_popolazione_km2 < 0 |
      fam_densita_famiglie_km2 < 0 |
      house_densita_abitazioni_km2 < 0
  )

if (nrow(densita_negative) > 0) {
  warning(
    paste0(
      "Sono presenti ",
      nrow(densita_negative),
      " sezioni con almeno un indicatore di densità negativo."
    )
  )
}


## ------------------------------------------------------------
## 16. ORDINAMENTO DELLE COLONNE
## ------------------------------------------------------------

master_geo_census <- master_geo_census %>%
  select(
    
    ## Chiave territoriale
    geo_id_sezione,
    
    ## Identificativi geografici
    any_of(
      c(
        "geo_numero_sezione",
        "geo_codice_comune_istat",
        "geo_comune",
        "geo_codice_subarea_1",
        "geo_codice_subarea_2",
        "geo_codice_subarea_3"
      )
    ),
    
    ## Metadati geografici
    any_of(
      c(
        "geo_fonte",
        "geo_anno_riferimento"
      )
    ),
    
    ## Informazioni geografiche
    any_of(
      c(
        "geo_superficie_m2",
        "geo_superficie_km2",
        "geo_punto_interno_lon",
        "geo_punto_interno_lat",
        "geo_centroide_lon",
        "geo_centroide_lat"
      )
    ),
    
    ## Metadati censuari
    any_of(
      c(
        "census_fonte",
        "census_anno_riferimento",
        "census_anno_geometria"
      )
    ),
    
    ## Disponibilità dei dati
    census_dati_2023_disponibili,
    census_stato_disponibilita,
    
    ## Densità territoriali
    demo_densita_popolazione_km2,
    fam_densita_famiglie_km2,
    house_densita_abitazioni_km2,
    
    ## Popolazione
    starts_with(
      "demo_"
    ),
    
    ## Famiglie
    starts_with(
      "fam_"
    ),
    
    ## Istruzione
    starts_with(
      "edu_"
    ),
    
    ## Lavoro
    starts_with(
      "lav_"
    ),
    
    ## Abitazioni
    starts_with(
      "house_"
    ),
    
    ## Mobilità privata
    starts_with(
      "mob_"
    ),
    
    ## Stranieri
    starts_with(
      "str_"
    ),
    
    ## Eventuali variabili non ancora classificate
    everything(),
    
    ## Geometria sempre alla fine
    geometry
  ) %>%
  arrange(
    geo_id_sezione
  )


## ------------------------------------------------------------
## 17. CONTROLLO DEL CRS E DELLE GEOMETRIE
## ------------------------------------------------------------

if (is.na(st_crs(master_geo_census))) {
  stop(
    "Il dataset unito non possiede un sistema di riferimento geografico."
  )
}

geometrie_vuote <- sum(
  st_is_empty(master_geo_census)
)

geometrie_non_valide <- sum(
  !st_is_valid(master_geo_census),
  na.rm = TRUE
)

message(
  "CRS del dataset finale: EPSG ",
  st_crs(master_geo_census)$epsg
)

message(
  "Geometrie vuote: ",
  geometrie_vuote
)

message(
  "Geometrie non valide: ",
  geometrie_non_valide
)

if (geometrie_non_valide > 0) {
  
  warning(
    paste0(
      "Sono presenti ",
      geometrie_non_valide,
      " geometrie non valide. ",
      "Verranno corrette con st_make_valid()."
    )
  )
  
  master_geo_census <- master_geo_census %>%
    st_make_valid()
}


## ------------------------------------------------------------
## 18. CONTROLLI FINALI DEL JOIN
## ------------------------------------------------------------

controlli_join <- master_geo_census %>%
  st_drop_geometry() %>%
  summarise(
    
    numero_sezioni = n(),
    
    sezioni_con_dati_2023 = sum(
      census_dati_2023_disponibili,
      na.rm = TRUE
    ),
    
    sezioni_senza_dati_2023 = sum(
      !census_dati_2023_disponibili,
      na.rm = TRUE
    ),
    
    percentuale_corrispondenza = mean(
      census_dati_2023_disponibili,
      na.rm = TRUE
    ) * 100,
    
    sezioni_con_popolazione_zero = sum(
      demo_popolazione_totale == 0,
      na.rm = TRUE
    ),
    
    popolazione_totale_2023 = sum(
      demo_popolazione_totale,
      na.rm = TRUE
    ),
    
    famiglie_totali_2023 = sum(
      fam_famiglie_totali,
      na.rm = TRUE
    ),
    
    abitazioni_totali_2023 = sum(
      house_abitazioni_totali,
      na.rm = TRUE
    ),
    
    superficie_totale_km2 = sum(
      geo_superficie_km2,
      na.rm = TRUE
    )
  )


cat(
  "\n",
  "============================================================\n",
  "JOIN GEOGRAFIA 2021 + CENSIMENTO ISTAT 2023\n",
  "============================================================\n",
  sep = ""
)

print(
  controlli_join
)

cat(
  "============================================================\n"
)


## ------------------------------------------------------------
## 19. ELENCO DELLE SEZIONI SENZA DATI CENSUARI
## ------------------------------------------------------------

sezioni_senza_dati <- master_geo_census %>%
  filter(
    !census_dati_2023_disponibili
  ) %>%
  st_drop_geometry() %>%
  select(
    
    geo_id_sezione,
    
    any_of(
      c(
        "geo_numero_sezione",
        "geo_codice_comune_istat",
        "geo_comune",
        "geo_codice_subarea_1",
        "geo_codice_subarea_2",
        "geo_codice_subarea_3"
      )
    ),
    
    census_stato_disponibilita
  )

path_senza_dati <- file.path(
  output_dir,
  "controllo_sezioni_senza_dati_2023.csv"
)

if (nrow(sezioni_senza_dati) > 0) {
  
  write_csv(
    sezioni_senza_dati,
    path_senza_dati,
    na = ""
  )
  
  message(
    "Elenco delle sezioni senza dati salvato in: ",
    path_senza_dati
  )
  
} else {
  
  if (file.exists(path_senza_dati)) {
    file.remove(
      path_senza_dati
    )
  }
  
  message(
    "Tutte le sezioni geografiche dispongono di una corrispondenza censuaria."
  )
}


## ------------------------------------------------------------
## 20. SALVATAGGIO RDS
## ------------------------------------------------------------

path_rds <- file.path(
  output_dir,
  "master_geo_census_2023_palermo.rds"
)

saveRDS(
  master_geo_census,
  path_rds
)

message(
  "RDS salvato in: ",
  path_rds
)


## ------------------------------------------------------------
## 21. SALVATAGGIO GEOJSON
## ------------------------------------------------------------

path_geojson <- file.path(
  output_dir,
  "master_geo_census_2023_palermo.geojson"
)

if (file.exists(path_geojson)) {
  file.remove(
    path_geojson
  )
}

# Per il GeoJSON viene garantito il CRS WGS84.
master_geo_census_geojson <- master_geo_census %>%
  st_transform(
    4326
  )

st_write(
  master_geo_census_geojson,
  path_geojson,
  driver = "GeoJSON",
  quiet = TRUE
)

message(
  "GeoJSON salvato in: ",
  path_geojson
)


## ------------------------------------------------------------
## 22. SALVATAGGIO CSV
## ------------------------------------------------------------

path_csv <- file.path(
  output_dir,
  "master_geo_census_2023_palermo.csv"
)

master_geo_census %>%
  st_drop_geometry() %>%
  write_csv(
    path_csv,
    na = ""
  )

message(
  "CSV salvato in: ",
  path_csv
)


## ------------------------------------------------------------
## 23. OGGETTO DISPONIBILE IN MEMORIA
## ------------------------------------------------------------

# L'oggetto finale è:
#
# master_geo_census
#
# Per ricaricarlo:
#
# master_geo_census <- readRDS(
#   "data/processed/master_geo_census_2023_palermo.rds"
# )
#
# La chiave territoriale è:
#
# geo_id_sezione

message(
  "Unione tra geografia 2021 e censimento 2023 completata correttamente."
)

