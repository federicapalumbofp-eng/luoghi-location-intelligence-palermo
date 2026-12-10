# ============================================================
# P06_preparazione_visit.R
# VISIT - preparazione e georeferenziazione dell’anagrafica consolidata
# Dipende da P05_preparazione_osm.R per i POI OpenStreetMap.
# ============================================================

library(readxl)
library(dplyr)
library(stringr)
library(tibble)

# ------------------------------------------------------------
# 1. INPUT
# ------------------------------------------------------------

path_visit <- "data/processed/visit_master_palermo.xlsx"

stopifnot(file.exists(path_visit))

visit_master <- read_excel(
  path_visit,
  sheet = "VISIT_MASTER_FINAL"
)

# ------------------------------------------------------------
# 2. CONTROLLO STRUTTURA
# ------------------------------------------------------------

cat("\n=== VISIT MASTER ===\n")
cat("Record:", nrow(visit_master), "\n")
cat("Colonne:", ncol(visit_master), "\n\n")

print(names(visit_master))

cat("\n=== FAMIGLIE ===\n")
print(
  visit_master %>%
    count(macro_famiglia, sort = TRUE)
)

cat("\n=== KEEP DIGITAL TWIN ===\n")
print(
  visit_master %>%
    count(keep_digital_twin)
)

cat("\n=== KEEP SCORE LOCKER ===\n")
print(
  visit_master %>%
    count(keep_score_locker)
)

cat("\n=== COORDINATE DISPONIBILI ===\n")
print(
  visit_master %>%
    summarise(
      n = n(),
      con_coordinate = sum(!is.na(lat) & !is.na(lon)),
      senza_coordinate = sum(is.na(lat) | is.na(lon))
    )
)



# ============================================================
# 3. RECUPERO POI OSM GIÀ DISPONIBILI
# ============================================================

path_osm <- "data/processed/osm_poi_classificati.csv"

stopifnot(file.exists(path_osm))

osm_poi <- read.csv(
  path_osm,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

cat("\n=== OSM POI DISPONIBILI ===\n")
cat("Record:", nrow(osm_poi), "\n")
cat("Colonne:", ncol(osm_poi), "\n\n")

print(names(osm_poi))

# Controlliamo quali campi possono servirci per il matching
cat("\n=== ESEMPIO OSM ===\n")
print(
  osm_poi %>%
    select(any_of(c(
      "name",
      "osm_key",
      "osm_value",
      "macro_category",
      "subcategory",
      "lat",
      "lon",
      "latitude",
      "longitude"
    ))) %>%
    slice_head(n = 10)
)


# ============================================================
# 4. NORMALIZZAZIONE NOMI E EXACT MATCH CON OSM
# ============================================================

library(stringi)

normalizza_nome <- function(x) {
  
  x %>%
    stri_trans_general("Latin-ASCII") %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9 ]", " ") %>%
    str_squish()
}

# VISIT
visit_match <- visit_master %>%
  mutate(
    nome_norm = normalizza_nome(nome)
  )

# OSM
osm_match <- osm_poi %>%
  filter(
    dentro_comune_palermo == TRUE,
    !is.na(name),
    name != ""
  ) %>%
  mutate(
    nome_norm = normalizza_nome(name)
  ) %>%
  transmute(
    osm_id_match = osm_id,     # <-- rinominato
    name_osm = name,
    nome_norm,
    lat_osm = lat,
    lon_osm = lon,
    osm_key,
    osm_value,
    macro_category_osm = macro_category,
    subcategory_osm = subcategory
  )

# ------------------------------------------------------------
# EXACT MATCH
# ------------------------------------------------------------

exact_match <- visit_match %>%
  left_join(
    osm_match,
    by = "nome_norm",
    relationship = "many-to-many"
  )

# ------------------------------------------------------------
# AUDIT
# ------------------------------------------------------------

audit_exact <- exact_match %>%
  group_by(id_visit, nome) %>%
  summarise(
    n_match_osm = sum(!is.na(osm_id_match)),
    .groups = "drop"
  ) %>%
  mutate(
    stato_exact = case_when(
      n_match_osm == 0 ~ "NO_MATCH",
      n_match_osm == 1 ~ "EXACT_UNICO",
      n_match_osm > 1  ~ "EXACT_MULTIPLO"
    )
  )

cat("\n=== RISULTATO EXACT MATCH ===\n")

print(
  audit_exact %>%
    count(stato_exact)
)

cat("\n=== ESEMPI EXACT MATCH ===\n")

print(
  exact_match %>%
    filter(!is.na(osm_id_match)) %>%
    select(
      nome,
      name_osm,
      osm_key,
      osm_value,
      lat_osm,
      lon_osm
    ) %>%
    slice_head(n = 30)
)


# ============================================================
# 5. CONTROLLO EXACT MATCH MULTIPLI
# ============================================================

id_multipli <- audit_exact %>%
  filter(stato_exact == "EXACT_MULTIPLO") %>%
  pull(id_visit)

exact_multipli <- exact_match %>%
  filter(id_visit %in% id_multipli) %>%
  select(
    id_visit,
    nome,
    macro_famiglia,
    name_osm,
    osm_id_match,
    osm_key,
    osm_value,
    lat_osm,
    lon_osm
  ) %>%
  arrange(id_visit)

print(exact_multipli, n = Inf)


# ============================================================
# 6. AUDIT SEMANTICO DEGLI EXACT MATCH
# ============================================================

exact_unici <- exact_match %>%
  inner_join(
    audit_exact %>%
      filter(stato_exact == "EXACT_UNICO") %>%
      select(id_visit),
    by = "id_visit"
  ) %>%
  filter(!is.na(osm_id_match)) %>%
  select(
    id_visit,
    nome,
    macro_famiglia,
    categoria_sottofamiglia,
    name_osm,
    osm_key,
    osm_value,
    macro_category_osm,
    subcategory_osm,
    lat_osm,
    lon_osm
  ) %>%
  arrange(macro_famiglia, nome)

print(exact_unici, n = Inf)


# ============================================================
# 7. FUZZY MATCH PER I RECORD SENZA EXACT MATCH
# ============================================================
library(fuzzyjoin)

# Solo VISIT senza exact match
visit_no_exact <- visit_match %>%
  semi_join(
    audit_exact %>% filter(stato_exact == "NO_MATCH"),
    by = "id_visit"
  )

# Candidate fuzzy match
fuzzy_candidates <- visit_no_exact %>%
  stringdist_left_join(
    osm_match,
    by = "nome_norm",
    method = "jw",
    max_dist = 0.20,
    distance_col = "dist_nome"
  ) %>%
  filter(!is.na(osm_id_match))

# Per ogni destinazione VISIT:
# teniamo i 3 candidati OSM più simili
fuzzy_top3 <- fuzzy_candidates %>%
  group_by(id_visit) %>%
  arrange(dist_nome, .by_group = TRUE) %>%
  slice_head(n = 3) %>%
  ungroup()

cat("\n=== COPERTURA FUZZY ===\n")

cat(
  "VISIT senza exact match:",
  n_distinct(visit_no_exact$id_visit),
  "\n"
)

cat(
  "VISIT con almeno un candidato fuzzy:",
  n_distinct(fuzzy_top3$id_visit),
  "\n"
)

cat("\n=== DISTRIBUZIONE MIGLIOR MATCH ===\n")

best_fuzzy <- fuzzy_top3 %>%
  group_by(id_visit) %>%
  slice_min(dist_nome, n = 1, with_ties = FALSE) %>%
  ungroup()

print(
  best_fuzzy %>%
    summarise(
      n = n(),
      min = min(dist_nome),
      p25 = quantile(dist_nome, .25),
      mediana = median(dist_nome),
      p75 = quantile(dist_nome, .75),
      max = max(dist_nome)
    )
)

cat("\n=== 40 MIGLIORI CANDIDATI FUZZY ===\n")

print(
  best_fuzzy %>%
    arrange(dist_nome) %>%
    select(
      id_visit,
      nome,
      macro_famiglia,
      name_osm,
      osm_key,
      osm_value,
      dist_nome
    ) %>%
    slice_head(n = 40),
  n = 40
)



# ============================================================
# 8. COMPATIBILITA' SEMANTICA VISIT <-> OSM
# ============================================================

fuzzy_semantico <- fuzzy_top3 %>%
  mutate(
    compatibile = case_when(
      
      # Cultura / patrimonio
      macro_famiglia == "CULTURA_HERITAGE" &
        (
          osm_value %in% c(
            "museum",
            "attraction",
            "archaeological_site",
            "monument",
            "gallery",
            "artwork",
            "castle",
            "ruins"
          ) |
            osm_key %in% c("historic")
        ) ~ TRUE,
      
      # Spettacolo
      macro_famiglia == "SPETTACOLO" &
        osm_value %in% c(
          "theatre",
          "cinema",
          "arts_centre",
          "events_venue"
        ) ~ TRUE,
      
      # Leisure urbano
      macro_famiglia == "URBAN_LEISURE" &
        osm_value %in% c(
          "park",
          "garden"
        ) ~ TRUE,
      
      # Mercati storici
      macro_famiglia == "MERCATI_STORICI" &
        osm_value %in% c(
          "marketplace",
          "market"
        ) ~ TRUE,
      
      # Retail destination
      macro_famiglia == "RETAIL_DESTINATION" &
        osm_value %in% c(
          "mall",
          "department_store"
        ) ~ TRUE,
      
      # Mare / costa
      macro_famiglia == "MARE_COSTA" &
        osm_value %in% c(
          "beach",
          "beach_resort"
        ) ~ TRUE,
      
      # Biblioteche
      macro_famiglia == "LIBRARIES" &
        osm_value %in% c(
          "library"
        ) ~ TRUE,
      
      # Sanità
      macro_famiglia == "HEALTHCARE" &
        osm_value %in% c(
          "hospital",
          "clinic"
        ) ~ TRUE,
      
      # Università
      macro_famiglia == "UNIVERSITY" &
        osm_value %in% c(
          "university",
          "college"
        ) ~ TRUE,
      
      TRUE ~ FALSE
    )
  )

# Solo candidati semanticamente compatibili
fuzzy_validi <- fuzzy_semantico %>%
  filter(compatibile) %>%
  group_by(id_visit) %>%
  arrange(dist_nome, .by_group = TRUE) %>%
  slice_head(n = 1) %>%
  ungroup()

cat("\n=== FUZZY + COMPATIBILITA' SEMANTICA ===\n")

cat(
  "VISIT con candidato semanticamente compatibile:",
  n_distinct(fuzzy_validi$id_visit),
  "\n\n"
)

print(
  fuzzy_validi %>%
    arrange(dist_nome) %>%
    select(
      id_visit,
      nome,
      macro_famiglia,
      name_osm,
      osm_key,
      osm_value,
      dist_nome
    ),
  n = Inf
)


# ============================================================
# 9. EXPORT AUDIT FUZZY
# ============================================================

dir.create("data/audit", showWarnings = FALSE, recursive = TRUE)

audit_fuzzy <- fuzzy_validi %>%
  select(
    id_visit,
    nome,
    macro_famiglia,
    categoria_sottofamiglia,
    name_osm,
    osm_id_match,
    osm_key,
    osm_value,
    lat_osm,
    lon_osm,
    dist_nome
  ) %>%
  arrange(dist_nome)

write.csv(
  audit_fuzzy,
  "data/audit/visit_fuzzy_candidates.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat(
  "\nCreato:",
  "data/audit/visit_fuzzy_candidates.csv",
  "\nRecord:", nrow(audit_fuzzy), "\n"
)


# ============================================================
# 10. CLASSIFICAZIONE PRELIMINARE MATCH FUZZY
# ============================================================

audit_fuzzy_class <- fuzzy_validi %>%
  mutate(
    classe_fuzzy = case_when(
      
      # Candidato molto forte:
      # nome molto simile + categoria già semanticamente compatibile
      dist_nome <= 0.12 ~ "FUZZY_FORTE",
      
      # Da verificare prima di accettare
      dist_nome > 0.12 & dist_nome <= 0.20 ~ "FUZZY_DA_VERIFICARE",
      
      TRUE ~ "NON_ACCETTARE"
    )
  )

cat("\n=== CLASSIFICAZIONE FUZZY ===\n")

print(
  audit_fuzzy_class %>%
    count(classe_fuzzy)
)

cat("\n=== FUZZY FORTI ===\n")

print(
  audit_fuzzy_class %>%
    filter(classe_fuzzy == "FUZZY_FORTE") %>%
    select(
      id_visit,
      nome,
      name_osm,
      osm_key,
      osm_value,
      dist_nome
    ),
  n = Inf
)


# ============================================================
# 11. MATCH OSM CERTI: EXACT UNICI
# ============================================================

match_certi <- exact_match %>%
  semi_join(
    audit_exact %>%
      filter(stato_exact == "EXACT_UNICO"),
    by = "id_visit"
  ) %>%
  filter(!is.na(osm_id_match)) %>%
  transmute(
    id_visit,
    nome,
    osm_id_match,
    name_osm,
    lat_match = lat_osm,
    lon_match = lon_osm,
    fonte_coordinate_match = "OSM_exact",
    metodo_match = "EXACT_VALIDATO"
  )

cat("\n=== MATCH CERTI ACQUISITI ===\n")
cat("Record:", nrow(match_certi), "\n")

stopifnot(nrow(match_certi) == 31)
stopifnot(!anyDuplicated(match_certi$id_visit))
stopifnot(!any(is.na(match_certi$lat_match)))
stopifnot(!any(is.na(match_certi$lon_match)))

print(match_certi, n = 10)
cat("\n=== AUDIT 10 FUZZY FORTI ===\n")

audit_fuzzy_class %>%
  filter(classe_fuzzy == "FUZZY_FORTE") %>%
  select(
    id_visit,
    nome,
    name_osm,
    osm_key,
    osm_value,
    lat_osm,
    lon_osm,
    dist_nome
  ) %>%
  as.data.frame() %>%
  print(row.names = FALSE)


# ============================================================
# 12. VALIDAZIONE MANUALE FUZZY AD ALTA CONFIDENZA
# ============================================================

id_fuzzy_validati <- c(
  "VISIT_0083",  # Museo Marionette
  "VISIT_0096",  # Museo Zoologia Doderlein
  "VISIT_0126",  # Vucciria
  "VISIT_0204",  # EPlanet La Torre
  "VISIT_0218"   # Centro Commerciale Forum
)

match_fuzzy_validati <- fuzzy_validi %>%
  filter(id_visit %in% id_fuzzy_validati) %>%
  transmute(
    id_visit,
    nome,
    osm_id_match,
    name_osm,
    lat_match = lat_osm,
    lon_match = lon_osm,
    fonte_coordinate_match = "OSM_fuzzy_validato",
    metodo_match = "FUZZY_VALIDATO"
  )

# Exact + fuzzy validati
match_osm_validati <- bind_rows(
  match_certi,
  match_fuzzy_validati
)

cat("\n=== MATCH OSM VALIDATI ===\n")
cat("Exact:", nrow(match_certi), "\n")
cat("Fuzzy validati:", nrow(match_fuzzy_validati), "\n")
cat("Totale:", nrow(match_osm_validati), "\n")

stopifnot(nrow(match_osm_validati) == 36)
stopifnot(!anyDuplicated(match_osm_validati$id_visit))
# ============================================================
# 13. RESIDUI DA GEOREFERENZIARE
# ============================================================

visit_residui <- visit_master %>%
  filter(keep_digital_twin == "SI") %>%
  anti_join(
    match_osm_validati %>% select(id_visit),
    by = "id_visit"
  )

cat("\n=== RESIDUI DA GEOREFERENZIARE ===\n")
cat("Record:", nrow(visit_residui), "\n\n")

print(
  visit_residui %>%
    count(macro_famiglia, sort = TRUE)
)



# ============================================================
# 14. PREPARAZIONE QUERY DI GEOCODING
# ============================================================

visit_residui <- visit_residui %>%
  mutate(
    query_geocode = paste(nome, "Palermo, Sicilia, Italia", sep = ", ")
  )

cat("\n=== TEST QUERY GEOREFERENZIAZIONE ===\n")

print(
  visit_residui %>%
    select(
      id_visit,
      nome,
      macro_famiglia,
      query_geocode
    ) %>%
    slice_head(n = 10),
  n = 10
)
cat("\n=== RESIDUI UTILIZZATI NELLO SCORE LOCKER ===\n")

print(
  visit_residui %>%
    count(
      keep_score_locker,
      macro_famiglia,
      sort = TRUE
    ),
  n = Inf
)
library(tidygeocoder)

# ============================================================
# 15. TEST GEOCODING - 10 RECORD
# ============================================================

test_geocode <- visit_residui %>%
  slice_head(n = 10) %>%
  select(
    id_visit,
    nome,
    macro_famiglia,
    query_geocode
  ) %>%
  geocode(
    address = query_geocode,
    method = "osm",
    lat = lat_geocode,
    long = lon_geocode,
    limit = 1,
    full_results = FALSE
  )

cat("\n=== RISULTATO TEST GEOCODING ===\n")

print(
  test_geocode %>%
    select(
      id_visit,
      nome,
      lat_geocode,
      lon_geocode
    ),
  n = Inf
)

cat("\n=== COPERTURA TEST ===\n")

print(
  test_geocode %>%
    summarise(
      n = n(),
      trovati = sum(!is.na(lat_geocode) & !is.na(lon_geocode)),
      non_trovati = sum(is.na(lat_geocode) | is.na(lon_geocode))
    )
)

# ============================================================
# 16. AUDIT PAROLE DISTINTIVE VISIT vs OSM
# ============================================================

stop_words <- c(
  "chiesa", "santa", "santo", "san", "sant",
  "maria", "dei", "delle", "degli", "del", "della",
  "di", "da", "le", "la", "il",
  "palazzo", "villa", "museo", "teatro",
  "oratorio", "centro"
)

estrai_parole <- function(x) {
  
  normalizza_nome(x) %>%
    str_split("\\s+") %>%
    unlist() %>%
    setdiff(stop_words) %>%
    .[nchar(.) >= 5]
}

# Per ogni residuo prendiamo le parole informative
parole_visit <- lapply(
  visit_residui$nome,
  estrai_parole
)

names(parole_visit) <- visit_residui$id_visit

# Numero di parole informative per destinazione
audit_parole <- tibble(
  id_visit = names(parole_visit),
  parole = sapply(parole_visit, paste, collapse = " | "),
  n_parole = lengths(parole_visit)
) %>%
  left_join(
    visit_residui %>%
      select(id_visit, nome, macro_famiglia),
    by = "id_visit"
  )

cat("\n=== ESEMPIO PAROLE DISTINTIVE ===\n")

print(
  audit_parole %>%
    select(id_visit, nome, parole) %>%
    slice_head(n = 30),
  n = 30
)

# ============================================================
# TEST ESPLORATIVO - NON UTILIZZATO NELLA PIPELINE FINALE
# Il matching per parole distintive è stato valutato ma non
# adottato, per il rischio di falsi positivi.
# ============================================================

# ============================================================
# 18. INTEGRAZIONE INDIRIZZI ISTITUZIONALI
# ============================================================

library(readxl)
library(dplyr)
library(tidygeocoder)

path_georef <- "data/processed/visit_master_palermo_georef.xlsx"

stopifnot(file.exists(path_georef))

visit_indirizzi <- read_excel(
  path_georef,
  sheet = "INDIRIZZI_GEOREF"
)

cat("\n=== INDIRIZZI DISPONIBILI ===\n")

visit_indirizzi %>%
  summarise(
    n = n(),
    con_indirizzo = sum(!is.na(indirizzo) & indirizzo != ""),
    senza_indirizzo = sum(is.na(indirizzo) | indirizzo == "")
  ) %>%
  print()

# ============================================================
# 19. POI CHE HANNO ANCORA BISOGNO DI COORDINATE
# ============================================================

da_geocodificare <- visit_indirizzi %>%
  filter(
    !is.na(indirizzo),
    indirizzo != ""
  ) %>%
  anti_join(
    match_osm_validati %>% select(id_visit),
    by = "id_visit"
  )

cat("\n=== DA GEOCODIFICARE ===\n")
cat("POI:", nrow(da_geocodificare), "\n")

da_geocodificare %>%
  count(macro_famiglia, keep_score_locker) %>%
  arrange(desc(n)) %>%
  print(n = Inf)


# ============================================================
# 20. GEOCODING DEGLI INDIRIZZI VISIT
# ============================================================

dir.create("data/audit", showWarnings = FALSE, recursive = TRUE)

visit_geocoded <- da_geocodificare %>%
  
  mutate(
    query_geocode = paste0(indirizzo, ", Italia")
  ) %>%
  
  geocode(
    address = query_geocode,
    method = "osm",
    lat = lat_geocode,
    long = lon_geocode,
    limit = 1,
    min_time = 1
  )

# SALVATAGGIO IMMEDIATO
write.csv(
  visit_geocoded,
  "data/audit/visit_geocoded_addresses.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\n=== RISULTATO GEOCODING ===\n")

visit_geocoded %>%
  summarise(
    richiesti = n(),
    trovati = sum(!is.na(lat_geocode) & !is.na(lon_geocode)),
    non_trovati = sum(is.na(lat_geocode) | is.na(lon_geocode)),
    pct_trovati = round(
      100 * trovati / richiesti,
      1
    )
  ) %>%
  print()

# ============================================================
# 21. QC PRELIMINARE COORDINATE
# ============================================================

visit_geocoded %>%
  
  mutate(
    qc_bbox_palermo =
      !is.na(lat_geocode) &
      !is.na(lon_geocode) &
      lat_geocode >= 38.00 &
      lat_geocode <= 38.25 &
      lon_geocode >= 13.20 &
      lon_geocode <= 13.50
  ) %>%
  
  count(qc_bbox_palermo, sort = TRUE) %>%
  
  print()

visit_geocoded %>%
  
  filter(
    !is.na(lat_geocode),
    !is.na(lon_geocode)
  ) %>%
  
  mutate(
    qc_bbox_palermo =
      lat_geocode >= 38.00 &
      lat_geocode <= 38.25 &
      lon_geocode >= 13.20 &
      lon_geocode <= 13.50
  ) %>%
  
  filter(!qc_bbox_palermo) %>%
  
  select(
    id_visit,
    nome,
    indirizzo,
    lat_geocode,
    lon_geocode
  ) %>%
  
  print(n = Inf)


# ============================================================
# 22. VALIDAZIONE PRELIMINARE GEOCODING
# ============================================================

geocode_validi <- visit_geocoded %>%
  filter(
    !is.na(lat_geocode),
    !is.na(lon_geocode),
    lat_geocode >= 38.00,
    lat_geocode <= 38.25,
    lon_geocode >= 13.20,
    lon_geocode <= 13.50
  ) %>%
  transmute(
    id_visit,
    lat = lat_geocode,
    lon = lon_geocode,
    fonte_coordinate = "GEOCODING_INDIRIZZO",
    metodo_georef = "NOMINATIM_INDIRIZZO",
    qc_coordinate = "BBOX_OK"
  )

cat("\nGeocode preliminarmente validi:", nrow(geocode_validi), "\n")

# ============================================================
# 23. CONSOLIDAMENTO OSM + GEOCODING
# ============================================================

osm_final <- match_osm_validati %>%
  transmute(
    id_visit,
    lat = lat_match,
    lon = lon_match,
    fonte_coordinate = "OSM_MATCH_VALIDATO",
    metodo_georef = metodo_match,
    qc_coordinate = "MATCH_VALIDATO"
  )

# controllo
cat("\nCoordinate OSM validate:", nrow(osm_final), "\n")

osm_final %>%
  select(id_visit, lat, lon, metodo_georef) %>%
  head() %>%
  print()


coordinate_finali <- bind_rows(
  osm_final,
  geocode_validi
) %>%
  distinct(id_visit, .keep_all = TRUE)

cat("\n=== COORDINATE CONSOLIDATE ===\n")
cat("OSM validati:", nrow(osm_final), "\n")
cat("Geocoding validi:", nrow(geocode_validi), "\n")
cat("POI unici con coordinate:", nrow(coordinate_finali), "\n")

# ============================================================
# 24. RECUPERO OSM DEI 63 VISIT MANCANTI
# ============================================================

library(stringi)
library(fuzzyjoin)

normalizza_nome <- function(x) {
  x %>%
    stri_trans_general("Latin-ASCII") %>%
    tolower() %>%
    str_replace_all("[^a-z0-9 ]", " ") %>%
    str_squish()
}

visit_missing_osm <- mancanti_visit_score %>%
  mutate(nome_norm = normalizza_nome(nome))

osm_lookup <- osm_poi %>%
  filter(
    dentro_comune_palermo == TRUE,
    !is.na(name),
    name != "",
    !is.na(lat),
    !is.na(lon)
  ) %>%
  mutate(
    nome_osm_norm = normalizza_nome(name)
  )
exact_missing <- visit_missing_osm %>%
  inner_join(
    osm_lookup,
    by = c("nome_norm" = "nome_osm_norm"),
    relationship = "many-to-many"
  ) %>%
  select(
    id_visit,
    nome,
    macro_famiglia,
    name,
    osm_key,
    osm_value,
    lat,
    lon,
    osm_id
  )

cat("\n=== EXACT MATCH SUI 63 MANCANTI ===\n")

exact_missing %>%
  arrange(macro_famiglia, nome) %>%
  print(n = Inf)

cat("\nRecord VISIT con almeno un exact match:",
    n_distinct(exact_missing$id_visit), "\n")
cat("\n=== CANDIDATI  ===\n")

osm_lookup %>%
  filter(
    str_detect(
      nome_osm_norm,
      "mondello|sferracavallo|vergine maria|romagnolo|bandita"
    )
  ) %>%
  select(
    name,
    osm_key,
    osm_value,
    lat,
    lon,
    osm_id
  ) %>%
  arrange(name) %>%
  as_tibble() %>%
  print(n = Inf)


mare_osm_candidati <- osm_lookup %>%
  filter(
    str_detect(
      nome_osm_norm,
      "mondello|sferracavallo|vergine maria|romagnolo|bandita"
    )
  ) %>%
  select(
    name,
    osm_key,
    osm_value,
    lat,
    lon,
    osm_id
  )

cat("\n=== CANDIDATI  ===\n")
cat("Numero candidati:", nrow(mare_osm_candidati), "\n")

as.data.frame(mare_osm_candidati)


# ============================================================
# 25. RECUPERO MANUALE VALIDATO DA OSM - MARE
# ============================================================

mare_osm_validato <- tibble(
  id_visit = "VISIT_0216",
  lat = 38.16725,
  lon = 13.36795,
  fonte_coordinate = "OSM",
  metodo_georef = "OSM_POI_SEMANTICO_VALIDATO",
  qc_coordinate = "VALIDATO_MANUALMENTE"
)

coordinate_finali <- bind_rows(
  coordinate_finali,
  mare_osm_validato
) %>%
  distinct(id_visit, .keep_all = TRUE)

cat("POI con coordinate dopo recupero mare:",
    nrow(coordinate_finali), "\n")


mare_toponimi <- tibble(
  id_visit = c(
    "VISIT_0212",
    "VISIT_0213",
    "VISIT_0214",
    "VISIT_0215"
  ),
  nome = c(
    "La Bandita",
    "Mondello",
    "Romagnolo",
    "Sferracavallo"
  ),
  query_geocode = c(
    "Bandita, Palermo, Sicilia, Italia",
    "Mondello, Palermo, Sicilia, Italia",
    "Romagnolo, Palermo, Sicilia, Italia",
    "Sferracavallo, Palermo, Sicilia, Italia"
  )
)

mare_toponimi_geocoded <- mare_toponimi %>%
  geocode(
    address = query_geocode,
    method = "osm",
    lat = lat,
    long = lon,
    limit = 1
  )

mare_toponimi_geocoded %>%
  select(id_visit, nome, query_geocode, lat, lon) %>%
  print(n = Inf)


mare_toponimi_geocoded %>%
  select(id_visit, nome, lat, lon) %>%
  mutate(
    lat = sprintf("%.6f", lat),
    lon = sprintf("%.6f", lon)
  ) %>%
  print(n = Inf)


# ============================================================
# 26. CONSOLIDAMENTO FINALE MARE
# ============================================================

mare_toponimi_validati <- mare_toponimi_geocoded %>%
  transmute(
    id_visit,
    lat,
    lon,
    fonte_coordinate = "NOMINATIM_OSM",
    metodo_georef = "GEOCODING_TOPONIMO",
    qc_coordinate = "TOPONIMO_VALIDATO"
  )

coordinate_finali <- bind_rows(
  coordinate_finali,
  mare_osm_validato,       # Vergine Maria
  mare_toponimi_validati   # Bandita, Mondello, Romagnolo, Sferracavallo
) %>%
  distinct(id_visit, .keep_all = TRUE)

cat("\nPOI con coordinate:", nrow(coordinate_finali), "\n")


# ============================================================
# 27. CORREZIONI MANUALI VALIDATE
# ============================================================
# Le correzioni validate entrano direttamente nel dataset delle
# coordinate definitive, prima della costruzione finale del master.
# In questo modo non possono essere sovrascritte da ricostruzioni
# successive di visit_finale.
#
# VISIT_0027 - Chiesa del Santissimo Salvatore
# Indirizzo istituzionale: Corso Vittorio Emanuele 395, Palermo.
# Coordinate validate sul fabbricato OSM way/49750035.
# Corregge il precedente falso geocoding ricaduto a Villabate.
#
# VISIT_0185 - Palazzina Cinese
# Coordinate validate sul fabbricato OSM way/42988710.

correzioni_visit_validate <- tibble(
  id_visit = c(
    "VISIT_0027",
    "VISIT_0185"
  ),
  lat = c(
    38.11434,
    38.16678
  ),
  lon = c(
    13.35876,
    13.33035
  ),
  fonte_coordinate = c(
    "OpenStreetMap - way/49750035",
    "OpenStreetMap - way/42988710"
  ),
  metodo_georef = c(
    "OSM_EXACT_VALIDATO",
    "OSM_EXACT"
  ),
  qc_coordinate = c(
    "VALIDATA_MANUALMENTE",
    "VALIDATA"
  )
)

# Le correzioni validate sostituiscono eventuali coordinate precedenti
# degli stessi ID e vengono poi consolidate nel dataset definitivo.
coordinate_finali <- coordinate_finali %>%
  anti_join(
    correzioni_visit_validate %>% select(id_visit),
    by = "id_visit"
  ) %>%
  bind_rows(correzioni_visit_validate) %>%
  distinct(id_visit, .keep_all = TRUE)

cat("\n=== CORREZIONI VISIT VALIDATE ===\n")

coordinate_finali %>%
  filter(id_visit %in% c("VISIT_0027", "VISIT_0185")) %>%
  print(n = Inf)

stopifnot(
  nrow(coordinate_finali %>% filter(id_visit == "VISIT_0027")) == 1,
  abs(coordinate_finali$lat[coordinate_finali$id_visit == "VISIT_0027"] - 38.11434) < 1e-8,
  abs(coordinate_finali$lon[coordinate_finali$id_visit == "VISIT_0027"] - 13.35876) < 1e-8,
  nrow(coordinate_finali %>% filter(id_visit == "VISIT_0185")) == 1,
  abs(coordinate_finali$lat[coordinate_finali$id_visit == "VISIT_0185"] - 38.16678) < 1e-8,
  abs(coordinate_finali$lon[coordinate_finali$id_visit == "VISIT_0185"] - 13.33035) < 1e-8
)


# ============================================================
# 28. COSTRUZIONE DEFINITIVA DEL MASTER VISIT
# ============================================================

visit_finale <- visit_master %>%
  select(
    -any_of(c(
      "lat", "lon",
      "fonte_coordinate",
      "metodo_georef",
      "qc_coordinate"
    ))
  ) %>%
  left_join(
    coordinate_finali,
    by = "id_visit"
  )

stopifnot(!anyDuplicated(visit_finale$id_visit))


# ============================================================
# 29. QC TERRITORIALE ROBUSTO
# ============================================================
# Il controllo BBOX preliminare non basta a distinguere Palermo
# dai comuni limitrofi. Il master definitivo viene quindi validato
# rispetto al confine comunale derivato dalle sezioni ISTAT di P01.

path_sezioni_qc <- "data/processed/master_geo_sezioni_palermo.rds"

if (!file.exists(path_sezioni_qc)) {
  stop(
    paste0(
      "Manca ", path_sezioni_qc,
      ". Eseguire prima P01_preparazione_geografia_istat.R."
    )
  )
}

sezioni_qc <- readRDS(path_sezioni_qc)
confine_palermo_qc <- sf::st_union(sf::st_make_valid(sezioni_qc))

visit_con_coordinate_qc <- visit_finale %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  sf::st_as_sf(
    coords = c("lon", "lat"),
    crs = 4326,
    remove = FALSE
  ) %>%
  sf::st_transform(sf::st_crs(confine_palermo_qc))

visit_con_coordinate_qc$dentro_comune_palermo <-
  lengths(
    sf::st_intersects(
      visit_con_coordinate_qc,
      confine_palermo_qc
    )
  ) > 0

visit_fuori_palermo_qc <- visit_con_coordinate_qc %>%
  filter(!dentro_comune_palermo) %>%
  sf::st_drop_geometry() %>%
  select(
    id_visit,
    nome,
    macro_famiglia,
    lat,
    lon,
    fonte_coordinate,
    metodo_georef,
    qc_coordinate
  )

if (nrow(visit_fuori_palermo_qc) > 0) {
  dir.create("data/audit", showWarnings = FALSE, recursive = TRUE)

  write.csv(
    visit_fuori_palermo_qc,
    "data/audit/visit_qc_fuori_comune_palermo.csv",
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )

  stop(
    paste0(
      "QC VISIT fallito: ", nrow(visit_fuori_palermo_qc),
      " POI georiferiti risultano fuori dal Comune di Palermo. ",
      "Controllare data/audit/visit_qc_fuori_comune_palermo.csv."
    )
  )
}

cat("\nQC territoriale VISIT: tutti i POI georiferiti sono nel Comune di Palermo.\n")


# ============================================================
# 30. AUDIT FINALE COPERTURA VISIT
# ============================================================

audit_visit_finale <- visit_finale %>%
  filter(keep_score_locker == "SI") %>%
  group_by(macro_famiglia) %>%
  summarise(
    totale = n(),
    georiferiti = sum(!is.na(lat) & !is.na(lon)),
    mancanti = sum(is.na(lat) | is.na(lon)),
    copertura_pct = round(100 * georiferiti / totale, 1),
    .groups = "drop"
  ) %>%
  arrange(copertura_pct)

cat("\n=== COPERTURA VISIT FINALE ===\n")
print(audit_visit_finale, n = Inf)

cat("\n=== COPERTURA VISIT COMPLESSIVA ===\n")
visit_finale %>%
  summarise(
    totale = n(),
    georiferiti = sum(!is.na(lat) & !is.na(lon)),
    mancanti = sum(is.na(lat) | is.na(lon)),
    copertura_pct = round(100 * georiferiti / totale, 1)
  ) %>%
  print()

cat("\n=== COPERTURA COMPLESSIVA LOCKER SCORE ===\n")
visit_finale %>%
  filter(keep_score_locker == "SI") %>%
  summarise(
    totale = n(),
    georiferiti = sum(!is.na(lat) & !is.na(lon)),
    mancanti = sum(is.na(lat) | is.na(lon)),
    copertura_pct = round(100 * georiferiti / totale, 1)
  ) %>%
  print()

cat("\n=== CONTROLLO CONTABILE VISIT ===\n")
visit_finale %>%
  mutate(
    georiferito = !is.na(lat) & !is.na(lon)
  ) %>%
  count(keep_score_locker, georiferito) %>%
  print()

cat("\nTotale record VISIT:", nrow(visit_finale), "\n")
cat(
  "Totale coordinate:",
  sum(!is.na(visit_finale$lat) & !is.na(visit_finale$lon)),
  "\n"
)


# ============================================================
# 31. OUTPUT
# ============================================================

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
dir.create("data/audit", showWarnings = FALSE, recursive = TRUE)

saveRDS(
  visit_finale,
  "data/processed/visit_master_georeferenced.rds"
)

write.csv(
  visit_finale,
  "data/processed/visit_master_georeferenced.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  audit_visit_finale,
  "data/audit/audit_visit_georeferencing.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ============================================================
# 32. QC OUTPUT
# ============================================================

cat("\n=== OUTPUT P06 ===\n")
cat(
  "RDS creato:",
  file.exists("data/processed/visit_master_georeferenced.rds"),
  "\n"
)
cat(
  "CSV creato:",
  file.exists("data/processed/visit_master_georeferenced.csv"),
  "\n"
)
cat(
  "Audit creato:",
  file.exists("data/audit/audit_visit_georeferencing.csv"),
  "\n"
)
cat("Record VISIT finali:", nrow(visit_finale), "\n")
cat(
  "Record VISIT con coordinate:",
  sum(!is.na(visit_finale$lat) & !is.na(visit_finale$lon)),
  "\n"
)

cat("\n========================================\n")
cat("P06 - PREPARAZIONE VISIT COMPLETATA\n")
cat("========================================\n")
