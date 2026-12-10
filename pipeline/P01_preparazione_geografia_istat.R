## ============================================================
## P01_preparazione_geografia_istat.R
##
## Costruzione della base geografica master
## Sezioni di censimento 2021 del Comune di Palermo
##
## INPUT:
##   data/raw/istat/R19_21_WGS84.shp
##
## OUTPUT:
##   data/processed/master_geo_sezioni_palermo.rds
##   data/processed/master_geo_sezioni_palermo.geojson
##   data/processed/master_geo_sezioni_palermo.csv
##
## Unità di analisi:
##   una riga = una sezione di censimento ISTAT 2021
##
## Nota:
##   il file contiene esclusivamente il layer geografico.
##   Le variabili censuarie 2023 saranno integrate in uno
##   script successivo tramite geo_id_sezione.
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

path_shp <- "data/raw/istat/R19_21_WGS84.shp"

output_dir <- "data/processed"

if (!dir.exists(output_dir)) {
  dir.create(
    output_dir,
    recursive = TRUE
  )
}

if (!file.exists(path_shp)) {
  stop(
    paste0(
      "Shapefile non trovato:\n",
      normalizePath(
        path_shp,
        mustWork = FALSE
      ),
      "\n\nControlla il percorso indicato in path_shp."
    )
  )
}


## ------------------------------------------------------------
## 3. LETTURA DELLO SHAPEFILE
## ------------------------------------------------------------

sezioni_sicilia <- st_read(
  path_shp,
  quiet = TRUE,
  stringsAsFactors = FALSE
)

message(
  "Geometrie totali lette: ",
  nrow(sezioni_sicilia)
)

message(
  "CRS originale: ",
  st_crs(sezioni_sicilia)$input
)

message(
  "Colonne disponibili: ",
  paste(
    names(sezioni_sicilia),
    collapse = ", "
  )
)


## ------------------------------------------------------------
## 4. CONTROLLO DELLE COLONNE NECESSARIE
## ------------------------------------------------------------

colonne_necessarie <- c(
  "PRO_COM",
  "SEZ21",
  "SEZ21_ID",
  "COM_ASC1",
  "COM_ASC2",
  "COM_ASC3"
)

colonne_mancanti <- setdiff(
  colonne_necessarie,
  names(sezioni_sicilia)
)

if (length(colonne_mancanti) > 0) {
  stop(
    paste0(
      "Nello shapefile mancano le seguenti colonne:\n",
      paste(
        colonne_mancanti,
        collapse = ", "
      )
    )
  )
}


## ------------------------------------------------------------
## 5. NORMALIZZAZIONE DEGLI IDENTIFICATIVI
## ------------------------------------------------------------

# PRO_COM rappresenta il codice ISTAT nazionale del Comune.
#
# Per Palermo il codice corretto è 082053.
# Il campo viene quindi convertito in carattere e completato
# con eventuali zeri iniziali fino a sei cifre.
#
# Anche gli altri identificativi vengono trattati come stringhe,
# perché sono codici e non quantità numeriche.

sezioni_sicilia <- sezioni_sicilia %>%
  mutate(
    PRO_COM = str_pad(
      str_remove(
        as.character(PRO_COM),
        "\\.0$"
      ),
      width = 6,
      side = "left",
      pad = "0"
    ),
    
    SEZ21 = str_remove(
      as.character(SEZ21),
      "\\.0$"
    ),
    
    SEZ21_ID = str_remove(
      as.character(SEZ21_ID),
      "\\.0$"
    ),
    
    COM_ASC1 = str_remove(
      as.character(COM_ASC1),
      "\\.0$"
    ),
    
    COM_ASC2 = str_remove(
      as.character(COM_ASC2),
      "\\.0$"
    ),
    
    COM_ASC3 = str_remove(
      as.character(COM_ASC3),
      "\\.0$"
    )
  )


## ------------------------------------------------------------
## 6. FILTRO DEL COMUNE DI PALERMO
## ------------------------------------------------------------

# Codice ISTAT nazionale del Comune di Palermo: 082053.

sezioni_palermo <- sezioni_sicilia %>%
  filter(
    PRO_COM == "082053"
  )

if (nrow(sezioni_palermo) == 0) {
  stop(
    paste0(
      "Il filtro non ha trovato sezioni per Palermo.\n",
      "Valori di esempio presenti in PRO_COM:\n",
      paste(
        head(
          unique(sezioni_sicilia$PRO_COM),
          20
        ),
        collapse = ", "
      )
    )
  )
}

if (!all(sezioni_palermo$PRO_COM == "082053")) {
  stop(
    "Sono presenti codici comunali diversi da 082053."
  )
}

message(
  "Sezioni di censimento trovate per Palermo: ",
  nrow(sezioni_palermo)
)


## ------------------------------------------------------------
## 7. CONTROLLO E RIPARAZIONE DELLE GEOMETRIE
## ------------------------------------------------------------

n_geometrie_non_valide <- sum(
  !st_is_valid(sezioni_palermo)
)

message(
  "Geometrie non valide prima della correzione: ",
  n_geometrie_non_valide
)

sezioni_palermo <- sezioni_palermo %>%
  st_make_valid()

if (any(st_is_empty(sezioni_palermo))) {
  warning(
    "Sono presenti geometrie vuote, che verranno eliminate."
  )
  
  sezioni_palermo <- sezioni_palermo %>%
    filter(
      !st_is_empty(geometry)
    )
}

n_geometrie_non_valide_dopo <- sum(
  !st_is_valid(sezioni_palermo)
)

message(
  "Geometrie non valide dopo la correzione: ",
  n_geometrie_non_valide_dopo
)

if (n_geometrie_non_valide_dopo > 0) {
  stop(
    paste0(
      "Dopo st_make_valid() risultano ancora ",
      n_geometrie_non_valide_dopo,
      " geometrie non valide."
    )
  )
}


## ------------------------------------------------------------
## 8. COSTRUZIONE DEL MASTER GEOGRAFICO
## ------------------------------------------------------------

# Non utilizziamo POP21, FAM21, ABI21 ed EDI21 presenti
# nello shapefile come dati analitici.
#
# Le variabili censuarie saranno integrate successivamente
# utilizzando il dataset ISTAT 2023.
#
# I campi originali ISTAT vengono rinominati con nomi parlanti.
#
# Le tre variabili ASC sono definite da ISTAT come sub-aree
# amministrative di primo, secondo e terzo livello.
#
# Fino a quando non sarà verificata la loro corrispondenza
# con circoscrizioni, quartieri o altre unità amministrative
# di Palermo, vengono denominate in modo neutro.

master_geo <- sezioni_palermo %>%
  transmute(
    geo_id_sezione = SEZ21_ID,
    
    geo_numero_sezione = SEZ21,
    
    geo_codice_comune_istat = PRO_COM,
    
    geo_comune = "Palermo",
    
    geo_codice_subarea_1 = COM_ASC1,
    
    geo_codice_subarea_2 = COM_ASC2,
    
    geo_codice_subarea_3 = COM_ASC3,
    
    geo_fonte = "ISTAT",
    
    geo_anno_riferimento = 2021L,
    
    geometry
  )


## ------------------------------------------------------------
## 9. CONTROLLO DELLA CHIAVE GEOGRAFICA
## ------------------------------------------------------------

if (any(is.na(master_geo$geo_id_sezione))) {
  stop(
    "Sono presenti sezioni prive di geo_id_sezione."
  )
}

if (any(trimws(master_geo$geo_id_sezione) == "")) {
  stop(
    "Sono presenti geo_id_sezione vuoti."
  )
}

duplicati <- master_geo %>%
  st_drop_geometry() %>%
  count(
    geo_id_sezione,
    name = "n"
  ) %>%
  filter(
    n > 1
  )

if (nrow(duplicati) > 0) {
  print(duplicati)
  
  stop(
    paste0(
      "La chiave geo_id_sezione non è univoca. ",
      "Sono stati trovati ",
      nrow(duplicati),
      " identificativi duplicati."
    )
  )
}

message(
  "Controllo chiave completato: geo_id_sezione è univoca."
)


## ------------------------------------------------------------
## 10. TRASFORMAZIONE IN SISTEMA METRICO
## ------------------------------------------------------------

# Per il calcolo corretto delle superfici e delle distanze
# utilizziamo temporaneamente un sistema di riferimento metrico.
#
# Palermo ricade nella zona UTM 33N:
#
# EPSG 32633.

master_geo_metrico <- master_geo %>%
  st_transform(
    32633
  )


## ------------------------------------------------------------
## 11. CALCOLO DELLA SUPERFICIE
## ------------------------------------------------------------

master_geo_metrico <- master_geo_metrico %>%
  mutate(
    geo_superficie_m2 = as.numeric(
      st_area(geometry)
    ),
    
    geo_superficie_km2 = geo_superficie_m2 / 1e6
  )

if (any(master_geo_metrico$geo_superficie_m2 <= 0, na.rm = TRUE)) {
  warning(
    "Sono presenti sezioni con superficie minore o uguale a zero."
  )
}


## ------------------------------------------------------------
## 12. CALCOLO DEL PUNTO INTERNO ALLA SEZIONE
## ------------------------------------------------------------

# Non utilizziamo il centroide geometrico puro perché,
# soprattutto nei poligoni irregolari o concavi, potrebbe
# ricadere all'esterno della sezione.
#
# st_point_on_surface() restituisce invece un punto che si trova
# all'interno della geometria e può essere utilizzato per:
#
# - visualizzazione delle etichette;
# - geocodifica rappresentativa;
# - popup;
# - calcoli di distanza semplificati.

punti_interni_metrici <- suppressWarnings(
  st_point_on_surface(
    master_geo_metrico
  )
)

punti_interni_wgs84 <- punti_interni_metrici %>%
  st_transform(
    4326
  )

coordinate <- st_coordinates(
  punti_interni_wgs84
)

master_geo_metrico <- master_geo_metrico %>%
  mutate(
    geo_punto_interno_lon = coordinate[, "X"],
    
    geo_punto_interno_lat = coordinate[, "Y"]
  )


## ------------------------------------------------------------
## 13. TRASFORMAZIONE FINALE IN WGS84
## ------------------------------------------------------------

# EPSG 4326 è il sistema di riferimento normalmente utilizzato
# da Leaflet, GeoJSON e dalle mappe interattive in R Shiny.

master_geo_finale <- master_geo_metrico %>%
  st_transform(
    4326
  ) %>%
  select(
    geo_id_sezione,
    geo_numero_sezione,
    geo_codice_comune_istat,
    geo_comune,
    geo_codice_subarea_1,
    geo_codice_subarea_2,
    geo_codice_subarea_3,
    geo_fonte,
    geo_anno_riferimento,
    geo_superficie_m2,
    geo_superficie_km2,
    geo_punto_interno_lon,
    geo_punto_interno_lat,
    geometry
  ) %>%
  arrange(
    geo_id_sezione
  )


## ------------------------------------------------------------
## 14. CONTROLLI FINALI
## ------------------------------------------------------------

if (st_crs(master_geo_finale)$epsg != 4326) {
  stop(
    "Il CRS finale non corrisponde a EPSG 4326."
  )
}

if (any(is.na(master_geo_finale$geo_punto_interno_lon))) {
  stop(
    "Sono presenti coordinate di longitudine mancanti."
  )
}

if (any(is.na(master_geo_finale$geo_punto_interno_lat))) {
  stop(
    "Sono presenti coordinate di latitudine mancanti."
  )
}

if (anyDuplicated(master_geo_finale$geo_id_sezione) > 0) {
  stop(
    "La chiave geo_id_sezione presenta duplicati nel dataset finale."
  )
}

cat(
  "\n",
  "============================================================\n",
  "MASTER GEOGRAFICO DELLE SEZIONI DI PALERMO\n",
  "============================================================\n",
  "Sezioni: ",
  nrow(master_geo_finale),
  "\n",
  "CRS finale: EPSG ",
  st_crs(master_geo_finale)$epsg,
  "\n",
  "Fonte: ISTAT\n",
  "Anno geometria: 2021\n",
  "Identificativo univoco: geo_id_sezione\n",
  "============================================================\n",
  sep = ""
)

riepilogo_master_geo <- master_geo_finale %>%
  st_drop_geometry() %>%
  summarise(
    geo_numero_sezioni = n(),
    
    geo_superficie_totale_km2 = sum(
      geo_superficie_km2,
      na.rm = TRUE
    ),
    
    geo_subaree_1_distinte = n_distinct(
      geo_codice_subarea_1,
      na.rm = TRUE
    ),
    
    geo_subaree_2_distinte = n_distinct(
      geo_codice_subarea_2,
      na.rm = TRUE
    ),
    
    geo_subaree_3_distinte = n_distinct(
      geo_codice_subarea_3,
      na.rm = TRUE
    )
  )

print(
  riepilogo_master_geo
)


## ------------------------------------------------------------
## 15. ESPLORAZIONE DELLE SUB-AREE AMMINISTRATIVE
## ------------------------------------------------------------

cat(
  "\nValori distinti della sub-area amministrativa di primo livello:\n"
)

print(
  master_geo_finale %>%
    st_drop_geometry() %>%
    count(
      geo_codice_subarea_1,
      sort = TRUE,
      name = "numero_sezioni"
    )
)

cat(
  "\nValori distinti della sub-area amministrativa di secondo livello:\n"
)

print(
  master_geo_finale %>%
    st_drop_geometry() %>%
    count(
      geo_codice_subarea_2,
      sort = TRUE,
      name = "numero_sezioni"
    )
)

cat(
  "\nValori distinti della sub-area amministrativa di terzo livello:\n"
)

print(
  master_geo_finale %>%
    st_drop_geometry() %>%
    count(
      geo_codice_subarea_3,
      sort = TRUE,
      name = "numero_sezioni"
    )
)


## ------------------------------------------------------------
## 16. SALVATAGGIO RDS
## ------------------------------------------------------------

# Il formato RDS mantiene:
#
# - geometria;
# - CRS;
# - tipi delle variabili;
# - struttura dell'oggetto sf.
#
# È il formato principale per gli script R successivi.

path_rds <- file.path(
  output_dir,
  "master_geo_sezioni_palermo.rds"
)

saveRDS(
  master_geo_finale,
  path_rds
)

message(
  "RDS salvato in: ",
  path_rds
)


## ------------------------------------------------------------
## 17. SALVATAGGIO GEOJSON
## ------------------------------------------------------------

# Il GeoJSON può essere utilizzato per:
#
# - mappe interattive;
# - Leaflet;
# - R Shiny;
# - QGIS;
# - applicazioni web.

path_geojson <- file.path(
  output_dir,
  "master_geo_sezioni_palermo.geojson"
)

if (file.exists(path_geojson)) {
  file.remove(
    path_geojson
  )
}

st_write(
  master_geo_finale,
  path_geojson,
  driver = "GeoJSON",
  quiet = TRUE
)

message(
  "GeoJSON salvato in: ",
  path_geojson
)


## ------------------------------------------------------------
## 18. SALVATAGGIO CSV SENZA GEOMETRIA
## ------------------------------------------------------------

# Il CSV contiene gli attributi geografici, ma non il poligono.
#
# Le coordinate del punto interno permettono comunque di
# rappresentare ogni sezione come punto in strumenti tabellari
# o software che non gestiscono geometrie poligonali.

path_csv <- file.path(
  output_dir,
  "master_geo_sezioni_palermo.csv"
)

master_geo_finale %>%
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
## 19. OGGETTO DISPONIBILE IN MEMORIA
## ------------------------------------------------------------

# L'oggetto utilizzabile negli script successivi è:
#
# master_geo_finale
#
# Per ricaricarlo in futuro:
#
# master_geo_finale <- readRDS(
#   "data/processed/master_geo_sezioni_palermo.rds"
# )
#
# La chiave da utilizzare per collegare il dataset geografico
# ai dati censuari è:
#
# geo_id_sezione

message(
  "Preparazione geografica completata correttamente."
)



