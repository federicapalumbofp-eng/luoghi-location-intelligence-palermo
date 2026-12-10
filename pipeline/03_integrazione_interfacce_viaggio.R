# ============================================================
# 03_integrazione_interfacce_viaggio.R
# ============================================================
# TESI - Location Intelligence per Smart Locker urbani
# Caso studio: Palermo
#
# DIMENSIONE TERRITORIALE: MOVE
#
# OBIETTIVO
# Costruire il layer delle principali interfacce di viaggio
# rilevanti per la domanda potenziale associata alla mobilità:
#
#   1. collegamenti aeroportuali su gomma;
#   2. stazioni e fermate ferroviarie operative;
#   3. interfacce portuali passeggeri;
#   4. terminal / nodi bus interurbani.
#
# Per ogni esagono della griglia da 300 m vengono calcolate:
#
#   dist_rail_m
#   dist_port_m
#   dist_airport_bus_m
#   dist_bus_interurbano_m
#   dist_travel_nearest_m
#
# IMPORTANTE
# Questo script NON costruisce ancora lo score MOVE.
# Produce le variabili territoriali elementari che saranno
# successivamente normalizzate e integrate nell'analisi
# multidimensionale.
#
# Le fermate AMAT ordinarie NON appartengono a MOVE:
# saranno considerate separatamente nella dimensione ACCESS.
#
# INPUT
# data/raw/fermate_prestia_comande_coordinate_QC.csv
# data/processed/osm_poi_classificati.geojson
# data/processed/hex_grid_300m_palermo.rds
#
# OUTPUT DATI
# data/processed/travel_interfaces_palermo.rds
# data/processed/travel_interfaces_palermo.geojson
# data/processed/travel_interfaces_crossmode_qc.csv
# data/processed/hex_travel_transit_300m_palermo.rds
# data/processed/hex_travel_transit_300m_palermo.geojson
# data/processed/travel_interfaces_physical_palermo.rds
# data/processed/travel_interfaces_physical_palermo.geojson
#
# OUTPUT TABELLE
# outputs/tables/tab_6_interfacce_viaggio.csv
# outputs/tables/tab_6_distanze_move.csv
#
# OUTPUT FIGURA
# outputs/figures/fig_6_travel_transit_interfaces_palermo.jpg
#
# CRS
# coordinate geografiche: EPSG:4326
# analisi metrica: EPSG:32633
# ============================================================


# ============================================================
# 0. IMPOSTAZIONI
# ============================================================

# Cartella di lavoro: la radice del progetto (aprire il file .Rproj in RStudio)

library(sf)
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)
library(patchwork)

source("pipeline/00_stile_grafici.R")

options(scipen = 999)

CRS_GEO <- 4326
CRS_METRICO <- 32633

path_prestia <- "data/raw/fermate_prestia_comande_coordinate_QC.csv"
path_osm <- "data/processed/osm_poi_classificati.geojson"
path_hex <- "data/processed/hex_grid_300m_palermo.rds"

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
  file.exists(path_prestia),
  file.exists(path_osm),
  file.exists(path_hex)
)


# ============================================================
# 1. COLLEGAMENTI AEROPORTUALI SU GOMMA
# ============================================================
#
# Il file Prestia e Comandè contiene fermate direzionali.
# Una stessa interfaccia fisica può quindi comparire più volte,
# per linea o direzione.
#
# La procedura mantiene inizialmente tutti i record e verifica
# la loro struttura spaziale. Solo successivamente le fermate
# con lo stesso nome vengono ricondotte a una singola
# interfaccia funzionale.
# ============================================================

prestia_raw <- read_delim(
  path_prestia,
  delim = ";",
  locale = locale(encoding = "UTF-8"),
  col_types = cols(.default = col_character()),
  show_col_types = FALSE,
  trim_ws = TRUE
) %>%
  mutate(
    LAT = parse_double(
      LAT,
      locale = locale(decimal_mark = ".")
    ),
    LON = parse_double(
      LON,
      locale = locale(decimal_mark = ".")
    )
  )


# ------------------------------------------------------------
# 1.1 QC DEL FILE
# ------------------------------------------------------------

cat("\n========================================\n")
cat("QC PRESTIA E COMANDÈ\n")
cat("========================================\n")

cat("Record:", nrow(prestia_raw), "\n")
cat(
  "STOP_ID univoci:",
  n_distinct(prestia_raw$STOP_ID) == nrow(prestia_raw),
  "\n"
)
cat(
  "Coordinate mancanti:",
  sum(is.na(prestia_raw$LAT) | is.na(prestia_raw$LON)),
  "\n"
)

prestia_qc_coord <- prestia_raw %>%
  count(QC_COORD, name = "n")

print(prestia_qc_coord)

stopifnot(
  !any(is.na(prestia_raw$LAT)),
  !any(is.na(prestia_raw$LON))
)


# ------------------------------------------------------------
# 1.2 CONVERSIONE IN OGGETTO SPAZIALE
# ------------------------------------------------------------

prestia_sf <- st_as_sf(
  prestia_raw,
  coords = c("LON", "LAT"),
  crs = CRS_GEO,
  remove = FALSE
) %>%
  st_transform(CRS_METRICO)

stopifnot(
  st_crs(prestia_sf)$epsg == CRS_METRICO,
  all(st_is_valid(prestia_sf)),
  !any(st_is_empty(prestia_sf))
)


# ------------------------------------------------------------
# 1.3 AUDIT DELLE FERMATE CON LO STESSO NOME
# ------------------------------------------------------------
#
# Verifichiamo quanto sono distanti tra loro i record
# riconducibili alla stessa fermata.
#
# Nel controllo originario la distanza massima osservata tra
# punti appartenenti alla stessa interfaccia era pari a 147 m.
# Questo giustifica la successiva aggregazione funzionale.
# ------------------------------------------------------------

prestia_riepilogo_nome <- prestia_sf %>%
  st_drop_geometry() %>%
  group_by(NOME_FERMATA) %>%
  summarise(
    n_record = n(),
    n_linee = n_distinct(LINEA),
    n_direzioni = n_distinct(DIREZIONE),
    .groups = "drop"
  )

nomi_prestia <- unique(prestia_sf$NOME_FERMATA)

prestia_distanze_nome <- lapply(
  nomi_prestia,
  function(nome_i) {
    
    x <- prestia_sf %>%
      filter(NOME_FERMATA == nome_i)
    
    if (nrow(x) == 1) {
      return(
        data.frame(
          NOME_FERMATA = nome_i,
          n_record = 1,
          distanza_max_m = 0
        )
      )
    }
    
    d <- st_distance(x)
    
    data.frame(
      NOME_FERMATA = nome_i,
      n_record = nrow(x),
      distanza_max_m = round(
        max(as.numeric(d)),
        0
      )
    )
  }
) %>%
  bind_rows()

cat(
  "Distanza massima tra record della stessa fermata:",
  max(prestia_distanze_nome$distanza_max_m),
  "m\n"
)


# ------------------------------------------------------------
# 1.4 INTERFACCE FUNZIONALI PRESTIA E COMANDÈ
# ------------------------------------------------------------
#
# Le fermate direzionali con lo stesso NOME_FERMATA vengono
# ricondotte a una singola interfaccia funzionale.
#
# La geometria rappresentativa è il centroide dell'unione
# dei punti appartenenti alla stessa interfaccia.
# ------------------------------------------------------------

prestia_interfacce <- prestia_sf %>%
  group_by(NOME_FERMATA) %>%
  summarise(
    n_record_operativi = n(),
    n_linee = n_distinct(LINEA),
    n_direzioni = n_distinct(DIREZIONE),
    
    linee = paste(
      sort(unique(LINEA)),
      collapse = " | "
    ),
    
    qc_min = case_when(
      any(QC_COORD == "BASSA") ~ "BASSA",
      any(QC_COORD == "MEDIA") ~ "MEDIA",
      TRUE ~ "ALTA"
    ),
    
    geometry = st_centroid(
      st_union(geometry)
    ),
    
    .groups = "drop"
  ) %>%
  mutate(
    tipo_interfaccia = "airport_bus",
    operatore = "Prestia e Comandè",
    fonte_geometria =
      "Prestia e Comandè / geocodifica QC",
    stato_servizio = "operativa_10_09_2026"
  )

cat(
  "Fermate direzionali:",
  nrow(prestia_sf),
  "\n"
)

cat(
  "Interfacce funzionali:",
  nrow(prestia_interfacce),
  "\n"
)


# ============================================================
# 2. INVENTARIO OSM DELLE INTERFACCE
# ============================================================
#
# OSM viene utilizzato come fonte geografica per ferrovia,
# porto e terminal bus.
#
# La classificazione gateway è già stata costruita nella
# precedente pipeline OSM.
# ============================================================

osm <- st_read(
  path_osm,
  quiet = TRUE
) %>%
  st_make_valid() %>%
  st_transform(CRS_METRICO)

stopifnot(
  st_crs(osm)$epsg == CRS_METRICO,
  all(st_is_valid(osm))
)


# ------------------------------------------------------------
# 2.1 ESTRAZIONE DELLE TRE FAMIGLIE OSM
# ------------------------------------------------------------

rail_osm <- osm %>%
  filter(
    macro_category == "gateway",
    subcategory == "rail"
  )

port_osm_m <- osm %>%
  filter(
    macro_category == "gateway",
    subcategory == "port"
  )

bus_osm <- osm %>%
  filter(
    macro_category == "gateway",
    subcategory == "bus_terminal"
  )

cat("\n========================================\n")
cat("INVENTARIO OSM GATEWAY\n")
cat("========================================\n")

print(
  data.frame(
    modalita = c(
      "rail",
      "port",
      "bus_terminal"
    ),
    n_record = c(
      nrow(rail_osm),
      nrow(port_osm_m),
      nrow(bus_osm)
    )
  )
)

stopifnot(
  nrow(rail_osm) > 0,
  nrow(port_osm_m) > 0,
  nrow(bus_osm) > 0
)


# ============================================================
# 3. FERROVIA
# ============================================================
#
# L'inventario OSM viene sottoposto ad audit rispetto
# all'effettiva operatività del servizio viaggiatori alla
# data di riferimento del 10/09/2026.
#
# La sola presenza in OSM non viene quindi considerata
# sufficiente per l'inclusione in MOVE.
# ============================================================

rail_audit <- rail_osm %>%
  mutate(
    stato_10_09_2026 = case_when(
      
      name == "Isola delle Femmine" ~
        "FUORI_COMUNE",
      
      name == "Palermo Politeama" ~
        "NON_OPERATIVA",
      
      name == "Palermo Porto" ~
        "NON_OPERATIVA",
      
      name == "Palermo Maredolce" ~
        "SERVIZIO_NON_VERIFICATO",
      
      is.na(name) ~
        "NON_OPERATIVA",
      
      TRUE ~
        "OPERATIVA"
    ),
    
    decisione = if_else(
      stato_10_09_2026 == "OPERATIVA",
      "IN",
      "OUT"
    )
  )

cat("\n========================================\n")
cat("AUDIT FERROVIA\n")
cat("========================================\n")

print(
  rail_audit %>%
    st_drop_geometry() %>%
    count(stato_10_09_2026, decisione)
)

rail_validated <- rail_audit %>%
  filter(decisione == "IN") %>%
  mutate(
    tipo_interfaccia = "rail",
    fonte_geometria = "OpenStreetMap",
    stato_servizio = "operativa_10_09_2026"
  )

cat(
  "Interfacce ferroviarie operative:",
  nrow(rail_validated),
  "\n"
)


# ============================================================
# 4. PORTO PASSEGGERI
# ============================================================
#
# I terminal OSM vengono mantenuti come punti di accesso
# appartenenti al medesimo sistema portuale.
#
# Non vengono interpretati come porti indipendenti e non
# vengono deduplicati: per MOVE interessa la prossimità
# territoriale all'interfaccia portuale più vicina.
# ============================================================

port_validated <- port_osm_m %>%
  mutate(
    tipo_interfaccia = "port",
    
    nome_interfaccia = case_when(
      !is.na(name) ~ name,
      TRUE ~ paste0(
        "Terminal portuale OSM ",
        osm_id
      )
    ),
    
    operatore_portuale = case_when(
      !is.na(operator) ~ operator,
      TRUE ~ NA_character_
    ),
    
    fonte_geometria = "OpenStreetMap",
    stato_servizio = "interfaccia_passeggeri"
  )

cat("\n========================================\n")
cat("QC PORTO\n")
cat("========================================\n")

cat(
  "Interfacce portuali:",
  nrow(port_validated),
  "\n"
)


# ============================================================
# 5. BUS INTERURBANO
# ============================================================
#
# Dall'inventario OSM dei terminal bus vengono mantenute
# esclusivamente le interfacce validate come rilevanti per
# la mobilità interurbana.
#
# Le fermate AMAT sono escluse perché appartenenti ad ACCESS.
# Il punto Airport Bus OSM è escluso per evitare doppio
# conteggio con Prestia e Comandè.
#
# Cairoli e Via Fazello restano punti fisici distinti, ma
# appartengono allo stesso sistema "CENTRALE".
# ============================================================

bus_audit <- bus_osm %>%
  mutate(
    decisione = case_when(
      osm_id == "way/154841183" ~ "IN",
      osm_id == "way/682166365" ~ "IN",
      osm_id == "way/683133535" ~ "IN",
      grepl("Giotto|John Lennon", name, ignore.case = TRUE) ~ "IN",
      TRUE ~ "OUT"
    ),
    
    motivo_decisione = case_when(
      
      osm_id == "way/154841183" ~
        "Autostazione/interfaccia interurbana - sistema Centrale",
      
      osm_id == "way/682166365" ~
        "Interfaccia urbano-extraurbano - Parcheggio Basile",
      
      osm_id == "way/683133535" ~
        "Terminal bus interurbano - sistema Centrale",
      
      grepl("Giotto|John Lennon", name, ignore.case = TRUE) ~
        "Terminal bus interurbano AST - Piazzale John Lennon (ex Piazzale Giotto)",
      
      osm_id == "node/6348305272" ~
        "Servizio aeroportuale gia rappresentato nel layer Prestia",
      
      operator == "AMAT" ~
        "Servizio urbano AMAT - rinviato al layer accessibilita",
      
      name == "SAIS Bus office" ~
        "Ufficio/biglietteria - non interfaccia fisica autonoma",
      
      TRUE ~
        "Funzione interurbana non sufficientemente documentata"
    )
  )

bus_validated <- bus_audit %>%
  filter(decisione == "IN") %>%
  mutate(
    tipo_interfaccia = "bus_interurbano",
    
    sistema_interfaccia = case_when(
      osm_id %in% c(
        "way/154841183",
        "way/683133535"
      ) ~ "CENTRALE",
      
      osm_id == "way/682166365" ~ "BASILE",
      
      grepl("Giotto|John Lennon", name, ignore.case = TRUE) ~ "GIOTTO_LENNON",
      
      TRUE ~ NA_character_
    ),
    
    fonte_geometria = "OpenStreetMap",
    stato_servizio = "operativa_10_09_2026"
  )


# ------------------------------------------------------------
# Integrazione Piazzale John Lennon (ex Piazzale Giotto)
# ------------------------------------------------------------
# Nodo extraurbano validato documentalmente.
# Non presente nell'inventario OSM classificato come bus_terminal,
# viene integrato esplicitamente mantenendo OSM come fonte geometrica.

giotto_lennon <- data.frame(
  name = "Piazzale John Lennon (ex Piazzale Giotto)",
  lon = 13.33087,
  lat = 38.13176,
  sistema_interfaccia = "GIOTTO_LENNON",
  fonte_geometria = "OpenStreetMap - way/404390062",
  stato_servizio = "operativa_10_09_2026"
) |>
  st_as_sf(
    coords = c("lon", "lat"),
    crs = CRS_GEO
  ) |>
  st_transform(CRS_METRICO) |>
  mutate(
    tipo_interfaccia = "bus_interurbano"
  )

bus_validated <- bind_rows(
  bus_validated,
  giotto_lennon
)

cat("\n========================================\n")
cat("QC BUS INTERURBANO\n")
cat("========================================\n")

cat("Record OSM iniziali:", nrow(bus_osm), "\n")
cat("Mantenuti da OSM:", sum(bus_audit$decisione == "IN"), "\n")
cat("Esclusi da OSM:", sum(bus_audit$decisione == "OUT"), "\n")
cat("Integrati manualmente:", nrow(bus_validated) - sum(bus_audit$decisione == "IN"), "\n")
cat("Interfacce bus interurbano finali:", nrow(bus_validated), "\n")


# ============================================================
# 6. LAYER INTEGRATO DELLE INTERFACCE DI VIAGGIO
# ============================================================
#
# Le quattro fonti vengono standardizzate in un unico schema.
#
# Non vengono aggregate interfacce appartenenti a modalità
# diverse, anche quando spazialmente molto vicine.
# ============================================================

travel_prestia <- prestia_interfacce %>%
  transmute(
    nome_interfaccia = NOME_FERMATA,
    modalita = "airport_bus",
    sistema = NA_character_,
    fonte = fonte_geometria,
    qc = qc_min,
    geometry
  )

travel_rail <- rail_validated %>%
  transmute(
    nome_interfaccia = name,
    modalita = "rail",
    sistema = NA_character_,
    fonte = fonte_geometria,
    qc = "VALIDATA",
    geometry
  )

travel_port <- port_validated %>%
  transmute(
    nome_interfaccia,
    modalita = "port",
    sistema = "PORTO_PALERMO",
    fonte = fonte_geometria,
    qc = "VALIDATA",
    geometry
  )

travel_bus <- bus_validated %>%
  transmute(
    nome_interfaccia = name,
    modalita = "bus_interurbano",
    sistema = sistema_interfaccia,
    fonte = fonte_geometria,
    qc = "VALIDATA",
    geometry
  )

travel_interfaces_final <- bind_rows(
  travel_prestia,
  travel_rail,
  travel_port,
  travel_bus
) %>%
  mutate(
    id_interfaccia = sprintf(
      "TT_%03d",
      row_number()
    )
  ) %>%
  select(
    id_interfaccia,
    nome_interfaccia,
    modalita,
    sistema,
    fonte,
    qc,
    geometry
  ) %>%
  mutate(
    x_utm = st_coordinates(.)[, 1],
    y_utm = st_coordinates(.)[, 2]
  )

stopifnot(
  !anyDuplicated(
    travel_interfaces_final$id_interfaccia
  ),
  all(st_is_valid(travel_interfaces_final)),
  !any(st_is_empty(travel_interfaces_final)),
  st_crs(travel_interfaces_final)$epsg ==
    CRS_METRICO
)

cat("\n========================================\n")
cat("LAYER TRAVEL / TRANSIT FINALE\n")
cat("========================================\n")

cat(
  "Interfacce complessive:",
  nrow(travel_interfaces_final),
  "\n"
)

print(
  travel_interfaces_final %>%
    st_drop_geometry() %>%
    count(modalita)
)


# ============================================================
# 7. QC CROSS-MODALE
# ============================================================
#
# Per ciascuna interfaccia individuiamo l'interfaccia
# appartenente a una modalità diversa più vicina.
#
# È esclusivamente un controllo descrittivo per evidenziare
# eventuali nodi territoriali multimodali.
#
# NON modifica il layer e NON entra direttamente nello score.
# ============================================================

n_tt <- nrow(travel_interfaces_final)

dist_tt <- st_distance(
  travel_interfaces_final
)

dist_tt_m <- matrix(
  as.numeric(dist_tt),
  nrow = n_tt,
  ncol = n_tt
)

modalita_tt <-
  travel_interfaces_final$modalita

for (i in seq_len(n_tt)) {
  
  stessa_modalita <-
    modalita_tt == modalita_tt[i]
  
  dist_tt_m[
    i,
    stessa_modalita
  ] <- Inf
}

idx_nearest_crossmode <- apply(
  dist_tt_m,
  1,
  which.min
)

distanza_nearest_crossmode <-
  dist_tt_m[
    cbind(
      seq_len(n_tt),
      idx_nearest_crossmode
    )
  ]

tt_crossmode_qc <-
  travel_interfaces_final %>%
  st_drop_geometry() %>%
  mutate(
    nearest_id =
      travel_interfaces_final$id_interfaccia[
        idx_nearest_crossmode
      ],
    
    nearest_nome =
      travel_interfaces_final$nome_interfaccia[
        idx_nearest_crossmode
      ],
    
    nearest_modalita =
      travel_interfaces_final$modalita[
        idx_nearest_crossmode
      ],
    
    distanza_m =
      round(
        distanza_nearest_crossmode,
        0
      )
  ) %>%
  select(
    id_interfaccia,
    nome_interfaccia,
    modalita,
    nearest_id,
    nearest_nome,
    nearest_modalita,
    distanza_m
  ) %>%
  arrange(distanza_m)

cat("\n--- QC PROSSIMITÀ CROSS-MODALE ---\n")
print(tt_crossmode_qc)


# ============================================================
# 8. INTEGRAZIONE CON LA GRIGLIA DA 300 m
# ============================================================
#
# Per ogni esagono viene utilizzato un punto rappresentativo
# interno (st_point_on_surface).
#
# Le distanze sono euclidee e vengono calcolate nel CRS
# metrico EPSG:32633.
#
# Per ciascuna delle quattro modalità viene conservata la
# distanza dall'interfaccia più vicina.
# ============================================================

hex_grid <- readRDS(path_hex)

stopifnot(
  inherits(hex_grid, "sf"),
  nrow(hex_grid) > 0
)

hex_grid <- hex_grid %>%
  st_make_valid() %>%
  st_transform(CRS_METRICO)

hex_points <- st_point_on_surface(
  hex_grid
)


# ------------------------------------------------------------
# 8.1 FUNZIONE DI DISTANZA MINIMA
# ------------------------------------------------------------

nearest_distance <- function(
    hex_sf,
    interfaces_sf
) {
  
  if (nrow(interfaces_sf) == 0) {
    stop(
      "Layer interfacce vuoto: impossibile calcolare la distanza."
    )
  }
  
  d <- st_distance(
    hex_sf,
    interfaces_sf
  )
  
  apply(
    d,
    1,
    function(x) {
      min(as.numeric(x))
    }
  )
}


# ------------------------------------------------------------
# 8.2 DISTANZE PER MODALITÀ
# ------------------------------------------------------------

travel_rail_dist <- travel_interfaces_final %>%
  filter(modalita == "rail")

travel_port_dist <- travel_interfaces_final %>%
  filter(modalita == "port")

travel_airport_bus_dist <-
  travel_interfaces_final %>%
  filter(modalita == "airport_bus")

travel_bus_interurbano_dist <-
  travel_interfaces_final %>%
  filter(modalita == "bus_interurbano")

hex_travel <- hex_grid %>%
  mutate(
    dist_rail_m = nearest_distance(
      hex_points,
      travel_rail_dist
    ),
    
    dist_port_m = nearest_distance(
      hex_points,
      travel_port_dist
    ),
    
    dist_airport_bus_m = nearest_distance(
      hex_points,
      travel_airport_bus_dist
    ),
    
    dist_bus_interurbano_m = nearest_distance(
      hex_points,
      travel_bus_interurbano_dist
    ),
    
    dist_travel_nearest_m = nearest_distance(
      hex_points,
      travel_interfaces_final
    )
  )


# ============================================================
# 9. QC DELLE DISTANZE
# ============================================================

tab_distanze_move <- hex_travel %>%
  st_drop_geometry() %>%
  summarise(
    across(
      starts_with("dist_"),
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
      c(min, mediana, media, max),
      ~ round(.x, 1)
    )
  )

cat("\n========================================\n")
cat("QC DISTANZE MOVE\n")
cat("========================================\n")

print(
  as.data.frame(tab_distanze_move)
)


# ------------------------------------------------------------
# 9.1 COERENZA DELLA DISTANZA COMPLESSIVA
# ------------------------------------------------------------
#
# dist_travel_nearest_m deve coincidere con il minimo delle
# quattro distanze modali.
# ------------------------------------------------------------

qc_travel_coerenza <- hex_travel %>%
  st_drop_geometry() %>%
  mutate(
    dist_min_modalita = pmin(
      dist_rail_m,
      dist_port_m,
      dist_airport_bus_m,
      dist_bus_interurbano_m,
      na.rm = TRUE
    ),
    
    differenza = abs(
      dist_travel_nearest_m -
        dist_min_modalita
    )
  )

differenza_max <-
  max(
    qc_travel_coerenza$differenza,
    na.rm = TRUE
  )

cat(
  "\nDifferenza massima tra distanza complessiva",
  "e minimo delle quattro modalità:",
  differenza_max,
  "m\n"
)

cat(
  "Esagoni con differenza > 0.001 m:",
  sum(
    qc_travel_coerenza$differenza > 0.001,
    na.rm = TRUE
  ),
  "\n"
)

stopifnot(
  differenza_max <= 0.001,
  nrow(hex_travel) == nrow(hex_grid),
  !anyDuplicated(hex_travel$hex_id),
  all(st_is_valid(hex_travel)),
  st_crs(hex_travel)$epsg == CRS_METRICO
)


# ============================================================
# 10. TABELLE DI SINTESI PER LA TESI
# ============================================================

tab_interfacce_viaggio <-
  travel_interfaces_final %>%
  st_drop_geometry() %>%
  group_by(modalita) %>%
  summarise(
    n_interfacce = n(),
    n_sistemi = n_distinct(
      sistema,
      na.rm = TRUE
    ),
    fonte = paste(
      sort(unique(fonte)),
      collapse = " | "
    ),
    .groups = "drop"
  ) %>%
  mutate(
    modalita_descrizione = case_when(
      modalita == "rail" ~
        "Ferrovia",
      
      modalita == "port" ~
        "Porto passeggeri",
      
      modalita == "airport_bus" ~
        "Collegamenti aeroportuali su gomma",
      
      modalita == "bus_interurbano" ~
        "Bus interurbano",
      
      TRUE ~ modalita
    )
  ) %>%
  select(
    modalita,
    modalita_descrizione,
    n_interfacce,
    n_sistemi,
    fonte
  )

cat("\n--- TABELLA INTERFACCE DI VIAGGIO ---\n")
print(as.data.frame(tab_interfacce_viaggio))

write.csv(
  tab_interfacce_viaggio,
  "outputs/tables/tab_6_interfacce_viaggio.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  tab_distanze_move,
  "outputs/tables/tab_6_distanze_move.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ============================================================
# 11. SALVATAGGIO DEI LAYER
# ============================================================

saveRDS(
  travel_interfaces_final,
  "data/processed/travel_interfaces_palermo.rds"
)

st_write(
  travel_interfaces_final,
  "data/processed/travel_interfaces_palermo.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)

write.csv(
  tt_crossmode_qc,
  "data/processed/travel_interfaces_crossmode_qc.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

saveRDS(
  hex_travel,
  "data/processed/hex_travel_transit_300m_palermo.rds"
)

st_write(
  hex_travel,
  "data/processed/hex_travel_transit_300m_palermo.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)

# Manteniamo anche i nomi di output storicamente utilizzati
# dagli script successivi della pipeline.

saveRDS(
  travel_interfaces_final,
  "data/processed/travel_interfaces_physical_palermo.rds"
)

st_write(
  travel_interfaces_final,
  "data/processed/travel_interfaces_physical_palermo.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)


# ============================================================
# 12. FIGURA - INTERFACCE DI VIAGGIO / MOVE
# ============================================================
#
# La figura rappresenta le principali interfacce di viaggio
# considerate nella dimensione MOVE:
#
# - ferrovia;
# - porto passeggeri;
# - collegamenti aeroportuali su gomma;
# - bus interurbano.
#
# Il capolinea Aeroporto Falcone-Borsellino viene mantenuto
# nel dataset analitico ma escluso dalla rappresentazione
# cartografica perché esterno al territorio comunale.
#
# La distinzione tra modalità viene resa attraverso:
# - colore;
# - forma del simbolo.
#
# Il pannello laterale sintetizza la composizione del layer.
# ============================================================


# ------------------------------------------------------------
# 12.1 DATASET PER LA MAPPA
# ------------------------------------------------------------

travel_interfaces_map <-
  travel_interfaces_final %>%
  filter(
    nome_interfaccia !=
      "Aeroporto Falcone Borsellino"
  )


# ------------------------------------------------------------
# 12.2 KPI
# ------------------------------------------------------------

kpi_move_totale <-
  nrow(
    travel_interfaces_final
  )

kpi_move_mappate <-
  nrow(
    travel_interfaces_map
  )

kpi_move_airport <-
  sum(
    travel_interfaces_final$modalita ==
      "airport_bus",
    na.rm = TRUE
  )

kpi_move_rail <-
  sum(
    travel_interfaces_final$modalita ==
      "rail",
    na.rm = TRUE
  )

kpi_move_port <-
  sum(
    travel_interfaces_final$modalita ==
      "port",
    na.rm = TRUE
  )

kpi_move_bus <-
  sum(
    travel_interfaces_final$modalita ==
      "bus_interurbano",
    na.rm = TRUE
  )


# ------------------------------------------------------------
# 12.3 COLORI MOVE PER MODALITÀ
# ------------------------------------------------------------

COL_MOVE_RAIL <-
  "#6A9C0F"

COL_MOVE_PORT <-
  "#2F4A0B"

COL_MOVE_AIRPORT <-
  "#A3E635"

COL_MOVE_BUS <-
  "#4D7C0F"


# ------------------------------------------------------------
# 12.4 MAPPA
# ------------------------------------------------------------

fig_mappa_move <-
  ggplot() +
  
  # ----------------------------------------------------------
# TERRITORIO
# ----------------------------------------------------------

geom_sf(
  data = hex_grid,
  fill = "#FCFCFD",
  color = "#C7CDD2",
  linewidth = 0.16
) +
  
  
  # ----------------------------------------------------------
# INTERFACCE MOVE
# ----------------------------------------------------------

geom_sf(
  data = travel_interfaces_map,
  aes(
    color = modalita,
    shape = modalita
  ),
  size = 3.1,
  stroke = 0.8
) +
  
  
  # ----------------------------------------------------------
# COLORI PER MODALITÀ
# ----------------------------------------------------------

scale_color_manual(
  
  values = c(
    rail =
      COL_MOVE_RAIL,
    
    port =
      COL_MOVE_PORT,
    
    airport_bus =
      COL_MOVE_AIRPORT,
    
    bus_interurbano =
      COL_MOVE_BUS
  ),
  
  breaks = c(
    "rail",
    "port",
    "airport_bus",
    "bus_interurbano"
  ),
  
  labels = c(
    rail =
      "Ferrovia",
    
    port =
      "Porto passeggeri",
    
    airport_bus =
      "Collegamenti aeroportuali",
    
    bus_interurbano =
      "Bus interurbano"
  ),
  
  name = "Modalità"
) +
  
  
  # ----------------------------------------------------------
# FORME PER MODALITÀ
# ----------------------------------------------------------

scale_shape_manual(
  
  values = c(
    rail = 16,
    port = 17,
    airport_bus = 15,
    bus_interurbano = 18
  ),
  
  breaks = c(
    "rail",
    "port",
    "airport_bus",
    "bus_interurbano"
  ),
  
  labels = c(
    rail =
      "Ferrovia",
    
    port =
      "Porto passeggeri",
    
    airport_bus =
      "Collegamenti aeroportuali",
    
    bus_interurbano =
      "Bus interurbano"
  ),
  
  name = "Modalità"
) +
  
  
  # ----------------------------------------------------------
# CONTORNO COMUNALE
# ----------------------------------------------------------

geom_sf(
  data = hex_grid %>%
    summarise(
      geometry =
        sf::st_union(geometry)
    ),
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
        size = 8.5,
        color = COL_TEXT_SECONDARY
      ),
    
    legend.key.height =
      unit(
        6,
        "mm"
      ),
    
    legend.key.width =
      unit(
        5,
        "mm"
      ),
    
    legend.spacing.y =
      unit(
        1.5,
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
# 12.5 PANNELLO KPI
# ------------------------------------------------------------

fig_kpi_move <-
  ggplot() +
  
  # ----------------------------------------------------------
# KPI 1 - TOTALE
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.92,
  label = format(
    kpi_move_totale,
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
    y = 0.865,
    label = "interfacce analizzate",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.8,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.815,
    label = paste0(
      kpi_move_mappate,
      " rappresentate nel comune"
    ),
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.1,
    color = COL_TEXT_CAPTION
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 0.82,
    y = 0.755,
    yend = 0.755,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # ----------------------------------------------------------
# KPI 2 - AIRPORT BUS
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.67,
  label = format(
    kpi_move_airport,
    big.mark = ".",
    decimal.mark = ","
  ),
  hjust = 0,
  family = FONT_FAMILY,
  fontface = "bold",
  size = 7.2,
  color = COL_MOVE_AIRPORT
) +
  
  annotate(
    "text",
    x = 0,
    y = 0.615,
    label = "collegamenti aeroportuali",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.6,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 0.82,
    y = 0.56,
    yend = 0.56,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # ----------------------------------------------------------
# KPI 3 - FERROVIA
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.48,
  label = format(
    kpi_move_rail,
    big.mark = ".",
    decimal.mark = ","
  ),
  hjust = 0,
  family = FONT_FAMILY,
  fontface = "bold",
  size = 7.2,
  color = COL_MOVE_RAIL
) +
  
  annotate(
    "text",
    x = 0,
    y = 0.425,
    label = "interfacce ferroviarie",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.6,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 0.82,
    y = 0.37,
    yend = 0.37,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # ----------------------------------------------------------
# KPI 4 - PORTO
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.29,
  label = format(
    kpi_move_port,
    big.mark = ".",
    decimal.mark = ","
  ),
  hjust = 0,
  family = FONT_FAMILY,
  fontface = "bold",
  size = 7.2,
  color = COL_MOVE_PORT
) +
  
  annotate(
    "text",
    x = 0,
    y = 0.235,
    label = "interfacce portuali",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.6,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 0.82,
    y = 0.18,
    yend = 0.18,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # ----------------------------------------------------------
# KPI 5 - BUS INTERURBANO
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.10,
  label = format(
    kpi_move_bus,
    big.mark = ".",
    decimal.mark = ","
  ),
  hjust = 0,
  family = FONT_FAMILY,
  fontface = "bold",
  size = 7.2,
  color = COL_MOVE_BUS
) +
  
  annotate(
    "text",
    x = 0,
    y = 0.045,
    label = "bus interurbano",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.6,
    color = COL_TEXT_SECONDARY
  ) +
  
  
  # ----------------------------------------------------------
# SPAZIO GRAFICO KPI
# ----------------------------------------------------------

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
        t = 10,
        r = 5,
        b = 10,
        l = 10
      )
  )


# ------------------------------------------------------------
# 12.6 COMPOSIZIONE FINALE
# ------------------------------------------------------------

fig_travel_interfaces <-
  
  (
    fig_mappa_move |
      fig_kpi_move
  ) +
  
  patchwork::plot_layout(
    widths = c(
      3.15,
      1
    )
  ) +
  
  patchwork::plot_annotation(
    
    title =
      "Interfacce di viaggio",
    
    subtitle =
      paste0(
        "Principali nodi di accesso e interscambio ",
        "considerati nella dimensione MOVE"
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
# 12.7 ESPORTAZIONE
# ------------------------------------------------------------

path_fig_move <-
  paste0(
    "outputs/figures/",
    "fig_04_travel_transit_interfaces_palermo.jpg"
  )


salva_figura_tesi(
  plot = fig_travel_interfaces,
  filename = path_fig_move,
  width = FIG_WIDTH,
  height = FIG_HEIGHT
)


# ------------------------------------------------------------
# 12.8 CONTROLLO FIGURA
# ------------------------------------------------------------

cat(
  "\nFigura MOVE:",
  file.exists(path_fig_move),
  "\n"
)

cat(
  "Interfacce analizzate:",
  kpi_move_totale,
  "\n"
)

cat(
  "Interfacce rappresentate:",
  kpi_move_mappate,
  "\n"
)

cat(
  "Airport bus:",
  kpi_move_airport,
  "\n"
)

cat(
  "Ferrovia:",
  kpi_move_rail,
  "\n"
)

cat(
  "Porto:",
  kpi_move_port,
  "\n"
)

cat(
  "Bus interurbano:",
  kpi_move_bus,
  "\n"
)

# ============================================================
# 13. QC FINALE
# ============================================================

file_output <- c(
  "data/processed/travel_interfaces_palermo.rds",
  "data/processed/travel_interfaces_palermo.geojson",
  "data/processed/travel_interfaces_crossmode_qc.csv",
  "data/processed/hex_travel_transit_300m_palermo.rds",
  "data/processed/hex_travel_transit_300m_palermo.geojson",
  "data/processed/travel_interfaces_physical_palermo.rds",
  "data/processed/travel_interfaces_physical_palermo.geojson",
  "outputs/tables/tab_6_interfacce_viaggio.csv",
  "outputs/tables/tab_6_distanze_move.csv",
  "outputs/figures/fig_04_travel_transit_interfaces_palermo.jpg"
)

cat("\n========================================\n")
cat("QC FINALE MOVE\n")
cat("========================================\n")

cat("Esagoni:", nrow(hex_travel), "\n")
cat(
  "Interfacce:",
  nrow(travel_interfaces_final),
  "\n"
)
cat(
  "EPSG:",
  st_crs(hex_travel)$epsg,
  "\n"
)
cat(
  "Geometrie valide:",
  all(st_is_valid(hex_travel)),
  "\n"
)

print(
  data.frame(
    file = file_output,
    esiste = file.exists(file_output)
  )
)

cat(
  "\n03_integrazione_interfacce_viaggio.R COMPLETATO.\n"
)

