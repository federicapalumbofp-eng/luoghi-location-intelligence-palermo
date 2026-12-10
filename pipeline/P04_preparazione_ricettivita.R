## ============================================================
## P04_preparazione_ricettivita.R
##
## Preparazione completa del layer ricettivo:
##   A. pulizia dei civici georeferenziati;
##   B. geocodifica del registro regionale delle strutture;
##   C. integrazione con la base geografico-censuaria di P03.
##
## INPUT RAW:
##   data/raw/civici_georeferenziati.csv
##   data/raw/Regione_Sicilia_Osservatorio_Turismo/
##     Strutture_Palermo_citta_31_08_2026.xlsx
##
## INPUT PIPELINE:
##   data/processed/master_geo_sezioni_palermo.rds       (P01)
##   data/processed/master_geo_census_2023_palermo.rds   (P03)
##
## OUTPUT PRINCIPALE:
##   data/processed/master_geo_census_ricettivo_2023_palermo.rds
##
## OUTPUT DI AUDIT/INTERMEDI:
##   data/processed/civici_palermo.csv
##   data/processed/indirizzi_geocodificati.csv
##   data/processed/strutture_geocodificate.csv
##   data/processed/indirizzi_da_rivedere.csv
##   data/processed/cache_arcgis_geocoding.csv
##   data/processed/ricettivo_per_sezione.csv
## ============================================================

## ------------------------------------------------------------
## 0. PACCHETTI E PERCORSI COMUNI
## ------------------------------------------------------------

library(dplyr)
library(readr)
library(readxl)
library(stringr)
library(stringi)
library(stringdist)
library(sf)
library(tidygeocoder)
library(tibble)

output_dir <- "data/processed"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
path_civici_preparati <- file.path(output_dir, "civici_palermo.csv")


## ============================================================
## A. PREPARAZIONE DEI CIVICI GEOREFERENZIATI
## ============================================================

path_input <- "data/raw/civici_georeferenziati.csv"

if (!file.exists(path_input)) {
  stop(sprintf("Manca %s.", path_input))
}

civici_raw <- read_delim(
  path_input,
  delim = ";",
  locale = locale(encoding = "UTF-8"),
  col_types = cols(
    CIVICO = col_character(),
    ESPONENTE = col_character(),
    COORD_X_COMUNE = col_character(),
    COORD_Y_COMUNE = col_character(),
    .default = col_guess()
  ),
  show_col_types = FALSE
)

civici <- civici_raw %>%
  filter(
    !is.na(COORD_X_COMUNE),
    !is.na(COORD_Y_COMUNE),
    !is.na(ODONIMO),
    !is.na(CIVICO)
  ) %>%
  transmute(
    progressivo_nazionale = as.numeric(PROGRESSIVO_NAZIONALE),
    odonimo = str_trim(ODONIMO),
    civico = str_trim(CIVICO),
    esponente = str_trim(coalesce(ESPONENTE, "")),
    
    lon = parse_double(
      COORD_X_COMUNE,
      locale = locale(decimal_mark = ",")
    ),
    
    lat = parse_double(
      COORD_Y_COMUNE,
      locale = locale(decimal_mark = ",")
    )
  ) %>%
  filter(
    is.finite(lon),
    is.finite(lat)
  )

message(sprintf(
  "Civici puliti: %d (su %d righe grezze)",
  nrow(civici),
  nrow(civici_raw)
))

write_csv(civici, path_civici_preparati)

message("Civici preparati salvati in: ", path_civici_preparati)




## ============================================================
## B. GEOCODIFICA DELLE STRUTTURE RICETTIVE
## ============================================================

## ------------------------------------------------------------
## 1. PARAMETRI DELLA PIPELINE (tutti in un unico posto)
## ------------------------------------------------------------

# Soglia minima di similarita' (Jaro-Winkler, 0-1) per accettare un
# fuzzy match sul nome della via nel TIER 3.
SOGLIA_FUZZY <- 0.90

# Margine minimo che il miglior candidato deve avere sul secondo
# candidato per essere considerato "non ambiguo" nel TIER 3.
MARGINE_FUZZY <- 0.05

# Distanza massima (in metri) entro cui civici duplicati nella STESSA
# chiave del registro ufficiale vengono considerati "lo stesso punto"
# (e quindi accorpabili con una media delle coordinate).
SOGLIA_DUPLICATI_METRI <- 30

# Punteggio ArcGIS (0-100) sopra il quale un match viene considerato
# affidabile e non richiede automaticamente revisione manuale.
SOGLIA_ARCGIS_AFFIDABILE <- 90

# Buffer di tolleranza (in metri) attorno al confine ISTAT di Palermo,
# per non scartare punti realistici ma appena oltre il perimetro per
# effetto della risoluzione geometrica del confine stesso.
BUFFER_CONFINE_METRI <- 75


## ------------------------------------------------------------
## 2. CARICAMENTO DATI
## ------------------------------------------------------------

path_strutture <- "data/raw/Regione_Sicilia_Osservatorio_Turismo/Strutture_Palermo_citta_31_08_2026.xlsx"
path_civici     <- path_civici_preparati
path_geo_rds    <- "data/processed/master_geo_sezioni_palermo.rds"

if (!file.exists(path_strutture)) stop(sprintf("Manca %s.", path_strutture))
if (!file.exists(path_civici))     stop(sprintf("Manca %s. La preparazione dei civici nello stesso P04 non ha prodotto l'output atteso.", path_civici))
if (!file.exists(path_geo_rds))    stop(sprintf("Manca %s. Eseguire prima P01_preparazione_geografia_istat.R.", path_geo_rds))

strutture_raw <- read_excel(path_strutture, sheet = "Strutture attive")
message(sprintf("Record amministrativi caricati: %d", nrow(strutture_raw)))

civici <- read_csv(
  path_civici,
  col_types = cols(civico = col_character(), esponente = col_character(), .default = col_guess()),
  show_col_types = FALSE
)
message(sprintf("Civici ufficiali caricati: %d (odonimi distinti: %d)",
                 nrow(civici), n_distinct(civici$odonimo)))

# Serve la GEOMETRIA (poligoni), non il CSV senza geometria: il CSV di
# P01_preparazione_geografia_istat.R contiene solo il punto interno, non basta per
# la validazione spaziale del TIER 5.
master_geo_finale <- readRDS(path_geo_rds)
stopifnot(inherits(master_geo_finale, "sf"))


## ------------------------------------------------------------
## 3. FUNZIONI DI NORMALIZZAZIONE E PARSING INDIRIZZI
## ------------------------------------------------------------

# Normalizzazione di base (gia' validata dall'utente sui dati reali):
# minuscolo, rimozione accenti, rimozione punteggiatura, separazione
# numero-lettera attaccati (es. "49b" -> "49 b"), spazi ripuliti.
normalizza_indirizzo <- function(x) {
  x %>%
    stringr::str_to_lower() %>%
    stringi::stri_trans_general("Latin-ASCII") %>%
    stringr::str_replace_all("[[:punct:]]", " ") %>%
    stringr::str_replace_all("([0-9])([a-z])\\b", "\\1 \\2") %>%
    stringr::str_squish()
}

# Elenco dei "tipi di via" riconosciuti. Viene usato SOLO per costruire
# la chiave alternativa del TIER 2 (nome senza tipo via) e per il
# confronto del TIER 3: non viene mai usato per accettare automaticamente
# un match, come richiesto.
TIPI_VIA <- c(
  "via", "viale", "vialetto", "piazza", "piazzale", "piazzetta",
  "corso", "vicolo", "vico", "largo", "lungomare", "discesa",
  "salita", "cortile", "arco", "baglio", "traversa", "contrada",
  "strada", "supportico", "rotonda", "passeggio"
)
PATTERN_TIPO_VIA <- paste0("^(", paste(TIPI_VIA, collapse = "|"), ")\\b\\s*")

rileva_snc <- function(indirizzo_clean) {
  stringr::str_detect(
    stringr::str_to_lower(indirizzo_clean),
    "\\bs\\.?\\s*n\\.?\\s*c?\\.?\\b"
  )
}

# Scompone un indirizzo gia' normalizzato in: nome via (con eventuale
# tipo via), civico, esponente. Gestisce sia "148/p" sia "99 b".
# Ritorna NA nei campi che non riesce a interpretare (es. intervalli
# di civici tipo "18 20"): questi casi restano volutamente irrisolti
# in questa fase e vengono gestiti dal fallback ArcGIS.
parse_indirizzo <- function(indirizzo_norm) {
  m <- stringr::str_match(
    indirizzo_norm,
    "^(.*?)\\s+([0-9]+)(?:\\s*/\\s*([0-9a-z]+))?(?:\\s+([a-z]))?$"
  )
  tibble::tibble(
    nome_via  = m[, 2],
    civico    = m[, 3],
    esponente = dplyr::coalesce(m[, 4], m[, 5], "")
  )
}

# Rimozione RICORSIVA del tipo via: il registro regionale contiene
# ~600 indirizzi con un doppio prefisso (es. "Via Piazza X", "Via
# Corso Y", "Vicolo Vicolo Z" - probabilmente perche' "Via" viene
# inserito come etichetta generica nel form, indipendentemente dal
# tipo reale della via). Un solo str_remove() non basta perche' lascia
# comunque un tipo via in testa (es. "piazza x" invece di "x"), che
# non collima con la chiave civici (dove "piazza" viene tolto). Si
# ripete la rimozione finche' non ci sono piu' cambiamenti.
togli_tipo_via <- function(nome_via) {
  ripeti <- TRUE
  while (ripeti) {
    nuovo <- stringr::str_remove(nome_via, PATTERN_TIPO_VIA) %>% stringr::str_squish()
    ripeti <- !identical(nuovo, nome_via)
    nome_via <- nuovo
  }
  nome_via
}


## ------------------------------------------------------------
## 4. INDIRIZZI UNICI DELLE STRUTTURE (5.902 attesi)
## ------------------------------------------------------------

strutture <- strutture_raw %>%
  mutate(
    Indirizzo_clean = str_squish(Indirizzo),
    indirizzo_key   = str_to_lower(Indirizzo_clean)
  )

indirizzi_unici <- strutture %>%
  distinct(indirizzo_key, .keep_all = TRUE) %>%
  transmute(
    indirizzo_key,
    indirizzo_originale   = Indirizzo_clean,
    indirizzo_normalizzato = normalizza_indirizzo(Indirizzo_clean)
  )

message(sprintf(
  "Indirizzi unici individuati: %d (attesi: 5.902)",
  nrow(indirizzi_unici)
))

parsed <- parse_indirizzo(indirizzi_unici$indirizzo_normalizzato)

indirizzi <- bind_cols(indirizzi_unici, parsed) %>%
  mutate(
    e_snc          = rileva_snc(indirizzo_originale),
    nome_senza_tipo = togli_tipo_via(nome_via),
    # colonne di lavoro che verranno riempite progressivamente dai vari tier
    lat = NA_real_, lon = NA_real_,
    fonte_coordinate = NA_character_,
    metodo_match     = NA_character_,
    qualita_match    = NA_character_,
    necessita_revisione = TRUE,
    punteggio_match  = NA_real_,
    risolto = FALSE
  )

# Gli sn/snc non hanno civico interpretabile: non tentiamo di forzarli
# nei tier 1-3 (che dipendono dal civico), passeranno direttamente al
# fallback ArcGIS come richiesto dal vincolo (6).
indirizzi$risolto[indirizzi$e_snc] <- FALSE

message(sprintf("Indirizzi con civico sn/snc: %d", sum(indirizzi$e_snc)))
message(sprintf(
  "Indirizzi non interpretabili dal parsing (civico non estratto, non snc): %d",
  sum(is.na(indirizzi$civico) & !indirizzi$e_snc)
))


## ------------------------------------------------------------
## 5. PREPARAZIONE DEL REGISTRO CIVICI (chiavi + controllo duplicati)
## ------------------------------------------------------------

civici_chiavi <- civici %>%
  mutate(
    odonimo_norm    = normalizza_indirizzo(odonimo),
    nome_senza_tipo = togli_tipo_via(odonimo_norm),
    civico          = str_to_lower(str_trim(civico)),
    esponente       = str_to_lower(str_trim(coalesce(esponente, ""))),
    chiave_completa    = str_c(odonimo_norm, civico, esponente, sep = "_"),
    chiave_senza_tipo  = str_c(nome_senza_tipo, civico, esponente, sep = "_")
  )

# --- Controllo: chiavi duplicate nel registro con coordinate diverse ---
# Un civico e' un punto fisico unico: se la stessa chiave compare piu'
# volte con coordinate molto diverse, il registro contiene un'ambiguita'
# (o un errore di digitazione). Le accorpiamo con la media SOLO se sono
# vicine (probabile duplicazione amministrativa dello stesso punto);
# altrimenti la chiave viene esclusa dal lookup automatico ed elencata
# per un controllo futuro sul registro sorgente.
distanza_metri_approx <- function(lon1, lat1, lon2, lat2) {
  # approssimazione piana sufficiente per verificare pochi metri/decine
  # di metri di distanza fra punti vicinissimi (non per distanze lunghe)
  km_per_grado_lat <- 111.32
  km_per_grado_lon <- 111.32 * cos(mean(c(lat1, lat2)) * pi / 180)
  dx <- (lon2 - lon1) * km_per_grado_lon
  dy <- (lat2 - lat1) * km_per_grado_lat
  sqrt(dx^2 + dy^2) * 1000
}

riepilogo_duplicati <- civici_chiavi %>%
  group_by(chiave_completa) %>%
  summarise(
    n = n(),
    dispersione_m = if (n() > 1) {
      max(distanza_metri_approx(lon[1], lat[1], lon, lat))
    } else {
      0
    },
    .groups = "drop"
  ) %>%
  filter(n > 1)

chiavi_ambigue <- riepilogo_duplicati %>%
  filter(dispersione_m > SOGLIA_DUPLICATI_METRI) %>%
  pull(chiave_completa)

message(sprintf(
  "Chiavi civici duplicate: %d (di cui ambigue, dispersione > %dm: %d, escluse dal lookup automatico)",
  nrow(riepilogo_duplicati), SOGLIA_DUPLICATI_METRI, length(chiavi_ambigue)
))

civici_lookup <- civici_chiavi %>%
  filter(!chiave_completa %in% chiavi_ambigue) %>%
  group_by(chiave_completa) %>%
  summarise(
    odonimo_norm = first(odonimo_norm),
    lon = mean(lon), lat = mean(lat),
    .groups = "drop"
  )

# --- Controllo: la chiave "senza tipo via" e' davvero univoca? ---
# Come osservato dall'utente, togliere il tipo di via aumenta la
# copertura potenziale ma introduce ambiguita' (es. "maqueda" potrebbe
# in teoria corrispondere sia a "via maqueda" che a un'altra via con lo
# stesso nome ma tipo diverso). Verifichiamo quante varianti di
# chiave_completa collassano sulla stessa chiave_senza_tipo.
mappa_senza_tipo <- civici_chiavi %>%
  filter(!chiave_completa %in% chiavi_ambigue) %>%
  distinct(chiave_senza_tipo, chiave_completa) %>%
  group_by(chiave_senza_tipo) %>%
  summarise(n_varianti = n(), .groups = "drop")

chiavi_senza_tipo_univoche <- mappa_senza_tipo %>%
  filter(n_varianti == 1) %>%
  pull(chiave_senza_tipo)

civici_lookup_senza_tipo <- civici_chiavi %>%
  filter(!chiave_completa %in% chiavi_ambigue,
         chiave_senza_tipo %in% chiavi_senza_tipo_univoche) %>%
  group_by(chiave_senza_tipo) %>%
  summarise(
    odonimo_norm = first(odonimo_norm),
    lon = mean(lon), lat = mean(lat),
    .groups = "drop"
  )

message(sprintf(
  "Chiavi 'senza tipo via' univoche utilizzabili per il TIER 2: %d (su %d totali)",
  nrow(civici_lookup_senza_tipo), nrow(mappa_senza_tipo)
))


## ------------------------------------------------------------
## 6. TIER 1 - MATCH ESATTO (chiave completa)
## ------------------------------------------------------------

indirizzi <- indirizzi %>%
  mutate(chiave_completa = str_c(nome_via, civico, esponente, sep = "_"))

match_tier1 <- indirizzi %>%
  filter(!risolto, !e_snc) %>%
  inner_join(civici_lookup, by = "chiave_completa")

indirizzi <- indirizzi %>%
  rows_update(
    match_tier1 %>%
      transmute(
        indirizzo_key, lat = lat.y, lon = lon.y,
        fonte_coordinate = "registro_civici",
        metodo_match = "match_esatto_chiave_completa",
        qualita_match = "civico_esatto",
        necessita_revisione = FALSE,
        risolto = TRUE
      ),
    by = "indirizzo_key", unmatched = "ignore"
  )

message(sprintf("TIER 1 - match esatti: %d / %d", sum(indirizzi$risolto), nrow(indirizzi)))


## ------------------------------------------------------------
## 7. TIER 2 - MATCH SENZA TIPO VIA (accettato solo se univoco)
## ------------------------------------------------------------

indirizzi <- indirizzi %>%
  mutate(chiave_senza_tipo = str_c(nome_senza_tipo, civico, esponente, sep = "_"))

match_tier2 <- indirizzi %>%
  filter(!risolto, !e_snc) %>%
  inner_join(civici_lookup_senza_tipo, by = "chiave_senza_tipo")

indirizzi <- indirizzi %>%
  rows_update(
    match_tier2 %>%
      transmute(
        indirizzo_key, lat = lat.y, lon = lon.y,
        fonte_coordinate = "registro_civici",
        metodo_match = "match_controllato_senza_tipo_via",
        qualita_match = "civico_esatto_senza_tipo_via",
        necessita_revisione = FALSE,
        risolto = TRUE
      ),
    by = "indirizzo_key", unmatched = "ignore"
  )

message(sprintf("TIER 2 - nuovi match: %d (totale risolti: %d)",
                 nrow(match_tier2), sum(indirizzi$risolto)))


## ------------------------------------------------------------
## 8. TIER 3 - FUZZY CONTROLLATO (blocco su civico+esponente)
## ------------------------------------------------------------

# Blocchiamo il confronto sul civico+esponente: dentro ogni blocco,
# confrontiamo il nome via dell'indirizzo con TUTTI gli odonimi civici
# che condividono lo stesso civico+esponente, e accettiamo solo se il
# migliore e' sopra soglia ED e' nettamente il migliore (margine sul
# secondo candidato). Questo e' un fuzzy match "sicuro" perche' il
# civico stesso e' un vincolo molto forte.

civici_per_civico <- civici_chiavi %>%
  filter(!chiave_completa %in% chiavi_ambigue) %>%
  group_by(civico, esponente, odonimo_norm) %>%
  summarise(lon = mean(lon), lat = mean(lat), .groups = "drop")

residui_tier3 <- indirizzi %>% filter(!risolto, !e_snc, !is.na(civico))

fuzzy_match_una_riga <- function(nome_via, civico_i, esponente_i) {
  candidati <- civici_per_civico %>%
    filter(civico == civico_i, esponente == esponente_i)

  if (nrow(candidati) == 0) {
    return(tibble(lon = NA_real_, lat = NA_real_, punteggio = NA_real_, esito = "nessun_candidato"))
  }

  punteggi <- stringdist::stringsim(nome_via, candidati$odonimo_norm, method = "jw", p = 0.1)
  ordine <- order(punteggi, decreasing = TRUE)
  migliore <- punteggi[ordine[1]]
  secondo  <- if (length(punteggi) > 1) punteggi[ordine[2]] else 0

  accettabile <- migliore >= SOGLIA_FUZZY && (migliore - secondo) >= MARGINE_FUZZY

  if (accettabile) {
    riga <- candidati[ordine[1], ]
    tibble(lon = riga$lon, lat = riga$lat, punteggio = migliore, esito = "accettato")
  } else {
    tibble(lon = NA_real_, lat = NA_real_, punteggio = migliore, esito = "scartato_ambiguo_o_sotto_soglia")
  }
}

if (nrow(residui_tier3) > 0) {
  esiti_tier3 <- purrr::pmap_dfr(
    list(residui_tier3$nome_via, residui_tier3$civico, residui_tier3$esponente),
    fuzzy_match_una_riga
  )
  esiti_tier3$indirizzo_key <- residui_tier3$indirizzo_key

  match_tier3 <- esiti_tier3 %>% filter(esito == "accettato")

  indirizzi <- indirizzi %>%
    rows_update(
      match_tier3 %>%
        transmute(
          indirizzo_key, lat, lon,
          fonte_coordinate = "registro_civici",
          metodo_match = "fuzzy_controllato_blocco_civico",
          qualita_match = "fuzzy_controllato",
          necessita_revisione = TRUE,   # fuzzy: rientra comunque tra i "casi da tenere d'occhio"
          punteggio_match = punteggio,
          risolto = TRUE
        ),
      by = "indirizzo_key", unmatched = "ignore"
    )

  message(sprintf("TIER 3 - nuovi match fuzzy: %d (totale risolti: %d)",
                   nrow(match_tier3), sum(indirizzi$risolto)))
} else {
  message("TIER 3 - nessun residuo con civico da valutare.")
}


## ------------------------------------------------------------
## 9. TIER 4 - FALLBACK ARCGIS SUI RESIDUI (incluso sn/snc)
## ------------------------------------------------------------

residui_arcgis <- indirizzi %>%
  filter(!risolto) %>%
  mutate(indirizzo_geocoding = str_c(indirizzo_originale, "Palermo", "Italia", sep = ", "))

message(sprintf("TIER 4 - indirizzi da inviare ad ArcGIS: %d", nrow(residui_arcgis)))

path_cache_arcgis <- "data/processed/cache_arcgis_geocoding.csv"

if (nrow(residui_arcgis) > 0) {

  # Cache su disco: se lo script viene rieseguito, non richiama ArcGIS
  # per indirizzi gia' geocodificati in precedenza (idempotenza).
  # La cache conserva soltanto i campi realmente utilizzati a valle.
  # I full_results di ArcGIS possono contenere attributi accessori con
  # tipi diversi tra una risposta e l'altra (es. AddNumFrom numerico
  # oppure testuale), che renderebbero bind_rows() non deterministico.
  normalizza_arcgis <- function(x) {
    x %>%
      transmute(
        indirizzo_geocoding = as.character(indirizzo_geocoding),
        lat = suppressWarnings(as.numeric(lat)),
        long = suppressWarnings(as.numeric(long)),
        score = suppressWarnings(as.numeric(score))
      )
  }

  cache_arcgis <- if (file.exists(path_cache_arcgis)) {
    read_csv(path_cache_arcgis, show_col_types = FALSE) %>%
      normalizza_arcgis()
  } else {
    tibble(
      indirizzo_geocoding = character(),
      lat = double(),
      long = double(),
      score = double()
    )
  }

  da_geocodificare <- residui_arcgis %>%
    anti_join(cache_arcgis, by = "indirizzo_geocoding")

  if (nrow(da_geocodificare) > 0) {
    nuovi_risultati <- da_geocodificare %>%
      distinct(indirizzo_geocoding) %>%
      tidygeocoder::geocode(
        address = indirizzo_geocoding,
        method = "arcgis",
        full_results = TRUE,
        quiet = TRUE
      ) %>%
      normalizza_arcgis()

    cache_arcgis <- bind_rows(cache_arcgis, nuovi_risultati) %>%
      distinct(indirizzo_geocoding, .keep_all = TRUE)

    write_csv(cache_arcgis, path_cache_arcgis)
  }

  # `residui_arcgis` contiene gia' le colonne lat/lon (NA per i residui).
  # Rinominiamo quindi esplicitamente i campi della cache prima del join,
  # evitando la creazione automatica di lat.x / lat.y.
  cache_arcgis_join <- cache_arcgis %>%
    rename(
      arcgis_lat = lat,
      arcgis_lon = long,
      arcgis_score = score
    )

  risultati_arcgis <- residui_arcgis %>%
    left_join(cache_arcgis_join, by = "indirizzo_geocoding")

  indirizzi <- indirizzi %>%
    rows_update(
      risultati_arcgis %>%
        filter(!is.na(arcgis_lat), !is.na(arcgis_lon)) %>%
        transmute(
          indirizzo_key,
          lat = arcgis_lat,
          lon = arcgis_lon,
          fonte_coordinate = "arcgis",
          metodo_match = if_else(e_snc, "arcgis_via_snc", "arcgis_fallback"),
          qualita_match = if_else(e_snc, "via_only_snc", "arcgis_da_validare"),
          necessita_revisione = TRUE,  # confermato/smentito dal TIER 5
          punteggio_match = arcgis_score,
          risolto = TRUE
        ),
      by = "indirizzo_key", unmatched = "ignore"
    )

  message(sprintf(
    "TIER 4 - risolti via ArcGIS: %d",
    sum(!is.na(risultati_arcgis$arcgis_lat))
  ))
}


## ------------------------------------------------------------
## 10. TIER 5 - VALIDAZIONE SPAZIALE SUL CONFINE DI PALERMO
## ------------------------------------------------------------

# Confine amministrativo = unione di tutte le sezioni di censimento.
# Il buffer serve solo ad assorbire l'imprecisione geometrica del
# confine stesso, non per "salvare" punti chiaramente fuori Palermo.
confine_palermo <- master_geo_finale %>%
  sf::st_union() %>%
  sf::st_transform(32633) %>%
  sf::st_buffer(BUFFER_CONFINE_METRI) %>%
  sf::st_transform(4326)

candidati_da_validare <- indirizzi %>%
  filter(risolto, !is.na(lat), !is.na(lon))

punti <- sf::st_as_sf(candidati_da_validare, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
dentro_confine <- sf::st_intersects(punti, confine_palermo, sparse = FALSE)[, 1]

fuori_confine_keys <- candidati_da_validare$indirizzo_key[!dentro_confine]

message(sprintf(
  "TIER 5 - punti fuori dal confine di Palermo (+%dm buffer): %d",
  BUFFER_CONFINE_METRI, length(fuori_confine_keys)
))

indirizzi <- indirizzi %>%
  mutate(
    lat = if_else(indirizzo_key %in% fuori_confine_keys, NA_real_, lat),
    lon = if_else(indirizzo_key %in% fuori_confine_keys, NA_real_, lon),
    qualita_match = if_else(indirizzo_key %in% fuori_confine_keys, "scartato_fuori_comune", qualita_match),
    necessita_revisione = if_else(indirizzo_key %in% fuori_confine_keys, TRUE, necessita_revisione),
    risolto = if_else(indirizzo_key %in% fuori_confine_keys, FALSE, risolto)
  )

# Match ArcGIS con punteggio alto e dentro il confine: possono uscire
# dalla revisione manuale automatica, restano tutti gli altri casi
# dubbi (fuzzy, snc, ArcGIS a bassa confidenza, fuori confine).
indirizzi <- indirizzi %>%
  mutate(
    necessita_revisione = if_else(
      fonte_coordinate == "arcgis" & !e_snc &
        !is.na(punteggio_match) & punteggio_match >= SOGLIA_ARCGIS_AFFIDABILE &
        !is.na(lat),
      FALSE,
      necessita_revisione
    )
  )


## ------------------------------------------------------------
## 11. TABELLA FINALE DEGLI INDIRIZZI UNICI (schema richiesto)
## ------------------------------------------------------------

indirizzi_finale <- indirizzi %>%
  mutate(
    fonte_coordinate = coalesce(fonte_coordinate, "nessuna"),
    metodo_match = coalesce(metodo_match, "non_risolto"),
    qualita_match = coalesce(qualita_match, "da_revisionare_manualmente")
  ) %>%
  select(
    indirizzo_key,
    indirizzo_originale,
    indirizzo_normalizzato,
    lat, lon,
    fonte_coordinate,
    metodo_match,
    qualita_match,
    necessita_revisione,
    # colonne aggiuntive di audit (non richieste esplicitamente, ma
    # utili per la tracciabilita' richiesta dal vincolo 5)
    e_snc,
    punteggio_match
  )

cat("\n===== RIEPILOGO QUALITA' MATCH (indirizzi unici) =====\n")
print(
  indirizzi_finale %>%
    count(qualita_match, necessita_revisione, sort = TRUE)
)

copertura <- indirizzi_finale %>%
  summarise(
    totale = n(),
    con_coordinate = sum(!is.na(lat)),
    percentuale = round(100 * sum(!is.na(lat)) / n(), 1)
  )
cat("\n===== COPERTURA COMPLESSIVA =====\n")
print(copertura)


## ------------------------------------------------------------
## 12. RIPORTO DELLE COORDINATE AGLI 8.403 RECORD AMMINISTRATIVI
## ------------------------------------------------------------

# NESSUNA deduplicazione qui: ogni struttura mantiene la propria riga,
# riceve semplicemente le coordinate del proprio indirizzo_key.
strutture_finale <- strutture %>%
  left_join(
    indirizzi_finale %>% select(-indirizzo_originale, -indirizzo_normalizzato),
    by = "indirizzo_key"
  )

stopifnot(nrow(strutture_finale) == nrow(strutture_raw))

cat("\n===== CONTROLLO INTEGRITA' RECORD AMMINISTRATIVI =====\n")
cat(sprintf("Record originali: %d | record dopo il join: %d\n",
            nrow(strutture_raw), nrow(strutture_finale)))
cat(sprintf("Record con coordinate: %d (%.1f%%)\n",
            sum(!is.na(strutture_finale$lat)),
            100 * mean(!is.na(strutture_finale$lat))))


## ------------------------------------------------------------
## 13. SALVATAGGIO OUTPUT
## ------------------------------------------------------------

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)

write_csv(indirizzi_finale, "data/processed/indirizzi_geocodificati.csv", na = "")
write_csv(strutture_finale, "data/processed/strutture_geocodificate.csv", na = "")
write_csv(
  indirizzi_finale %>% filter(necessita_revisione),
  "data/processed/indirizzi_da_rivedere.csv", na = ""
)

message("\nSalvati:")
message(" - data/processed/indirizzi_geocodificati.csv")
message(" - data/processed/strutture_geocodificate.csv")
message(" - data/processed/indirizzi_da_rivedere.csv  (subset per la revisione manuale)")
message("\nGeocodifica delle strutture completata.")


## ============================================================
## C. INTEGRAZIONE RICETTIVITA' + BASE GEOGRAFICO-CENSUARIA
## ============================================================

path_sezioni_census <- file.path(
  output_dir, "master_geo_census_2023_palermo.rds"
)
path_strutture_geocodificate <- file.path(
  output_dir, "strutture_geocodificate.csv"
)
path_output_master <- file.path(
  output_dir, "master_geo_census_ricettivo_2023_palermo.rds"
)
path_output_sezioni <- file.path(
  output_dir, "ricettivo_per_sezione.csv"
)

if (!file.exists(path_sezioni_census)) {
  stop(
    paste0(
      "Manca ", path_sezioni_census,
      ". Eseguire prima P03_unione_geografia_censimento.R."
    )
  )
}
if (!file.exists(path_strutture_geocodificate)) {
  stop("Manca l'output della fase B: ", path_strutture_geocodificate)
}

master_geo_census <- readRDS(path_sezioni_census)
if (!inherits(master_geo_census, "sf")) {
  stop("master_geo_census_2023_palermo.rds non è un oggetto sf.")
}

strutture_geo <- read_csv(
  path_strutture_geocodificate,
  show_col_types = FALSE
)

# Compatibilità con i nomi delle colonne del registro regionale.
trova_colonna <- function(dati, candidati, etichetta) {
  trovate <- candidati[candidati %in% names(dati)]
  if (length(trovate) == 0) {
    stop(
      paste0(
        "Colonna ", etichetta, " non trovata. Attese: ",
        paste(candidati, collapse = ", ")
      )
    )
  }
  trovate[1]
}

col_posti_letto <- trova_colonna(
  strutture_geo,
  c("Posti Letto", "Posti letto", "posti_letto", "Posti_Letto"),
  "posti letto"
)
col_camere <- trova_colonna(
  strutture_geo,
  c("Totale Camere", "Totale camere", "totale_camere", "Camere", "camere"),
  "camere"
)

if (!all(c("lat", "lon") %in% names(strutture_geo))) {
  stop("Nel file delle strutture geocodificate mancano lat e/o lon.")
}

n_strutture_totali <- nrow(strutture_geo)
n_strutture_con_coordinate <- sum(
  !is.na(strutture_geo$lat) & !is.na(strutture_geo$lon)
)

message("Strutture totali: ", n_strutture_totali)
message("Strutture con coordinate: ", n_strutture_con_coordinate)

strutture_sf <- strutture_geo %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  st_as_sf(
    coords = c("lon", "lat"),
    crs = 4326,
    remove = FALSE
  ) %>%
  st_transform(st_crs(master_geo_census))

# Associazione punto -> sezione censuaria.
strutture_sezioni <- st_join(
  strutture_sf,
  master_geo_census %>% select(geo_id_sezione),
  join = st_within,
  left = TRUE
)

n_non_associate <- sum(is.na(strutture_sezioni$geo_id_sezione))
message(
  "Strutture geocodificate non associate a una sezione: ",
  n_non_associate
)

# Aggregazione per sezione.
ricettivo_per_sezione <- strutture_sezioni %>%
  st_drop_geometry() %>%
  filter(!is.na(geo_id_sezione)) %>%
  mutate(
    .posti_letto = suppressWarnings(
      as.numeric(.data[[col_posti_letto]])
    ),
    .camere = suppressWarnings(
      as.numeric(.data[[col_camere]])
    )
  ) %>%
  group_by(geo_id_sezione) %>%
  summarise(
    n_strutture = n(),
    posti_letto = sum(.posti_letto, na.rm = TRUE),
    camere = sum(.camere, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(
  ricettivo_per_sezione,
  path_output_sezioni,
  na = ""
)

# Tutte le sezioni di P03 restano nel master; assenza di strutture = 0.
master_geo_census_ricettivo <- master_geo_census %>%
  left_join(
    ricettivo_per_sezione,
    by = "geo_id_sezione"
  ) %>%
  mutate(
    n_strutture = coalesce(n_strutture, 0L),
    posti_letto = coalesce(posti_letto, 0),
    camere = coalesce(camere, 0)
  )

# QC di conservazione.
if (nrow(master_geo_census_ricettivo) != nrow(master_geo_census)) {
  stop("Il numero di sezioni è cambiato dopo l'integrazione del ricettivo.")
}
if (anyDuplicated(master_geo_census_ricettivo$geo_id_sezione) > 0) {
  stop("geo_id_sezione non è univoca nel master finale.")
}

n_associate <- n_strutture_con_coordinate - n_non_associate
n_aggregate <- sum(
  master_geo_census_ricettivo$n_strutture,
  na.rm = TRUE
)

if (n_aggregate != n_associate) {
  stop(
    paste0(
      "QC fallito: strutture associate = ", n_associate,
      "; strutture aggregate = ", n_aggregate, "."
    )
  )
}

saveRDS(
  master_geo_census_ricettivo,
  path_output_master
)

cat(
  "\n",
  "============================================================\n",
  "P04 - PREPARAZIONE RICETTIVITA' COMPLETATA\n",
  "============================================================\n",
  "Record amministrativi: ", n_strutture_totali, "\n",
  "Record con coordinate: ", n_strutture_con_coordinate, "\n",
  "Record associati a sezione: ", n_associate, "\n",
  "Sezioni totali: ", nrow(master_geo_census_ricettivo), "\n",
  "Sezioni con almeno una struttura: ",
  sum(master_geo_census_ricettivo$n_strutture > 0), "\n",
  "Posti letto associati: ",
  sum(master_geo_census_ricettivo$posti_letto, na.rm = TRUE), "\n",
  "Camere associate: ",
  sum(master_geo_census_ricettivo$camere, na.rm = TRUE), "\n",
  "Output: ", path_output_master, "\n",
  "============================================================\n",
  sep = ""
)
