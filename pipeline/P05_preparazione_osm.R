## ============================================================
## P05_preparazione_osm.R
##
## Scarica i POI OpenStreetMap per l'intera area di Palermo e li
## classifica secondo la tassonomia funzionale del framework di
## Location Intelligence (competizione / servizi complementari /
## attrattori / generatori di domanda / gateway / supporto
## accessibilita' / contesto urbano / infrastruttura adiacente),
## poi li aggrega a livello di SEZIONE CENSUARIA (id_sezione).
##
## VERSIONE 6 - recepisce le decisioni dell'audit metodologico
## "Audit_Tassonomia_OSM_Palermo" (25/08/2026). Rispetto alla V3
## (changelog dettagliato in fondo al file):
##   - ogni riga della tassonomia ha ora un model_status esplicito
##     (CORE / CANDIDATE / RAW_ONLY): la raccolta di un tag NON
##     implica piu' automaticamente il suo ingresso nel modello;
##   - amenity=parcel_locker non e' piu' un competitor diretto
##     (macro_category "competition"): e' stato spostato in una
##     categoria neutra "adjacent_infrastructure", model_status
##     RAW_ONLY, con motivazione esplicita (vedi sezione 1);
##   - aggiunte 4 nuove regole, tutte CANDIDATE: amenity=hospital
##     + healthcare=hospital (generatori di domanda, sanita'),
##     leisure=stadium + amenity=events_venue (grandi attrattori
##     event-driven);
##   - NON aggiunto: aeroway=* (aeroporto - gestito in uno script
##     dedicato ai gateway, vedi nota in sezione 4bis), office=*
##     (nessun proxy OSM per pendolarismo/uffici, per decisione
##     esplicita), leisure=sports_centre/pitch/fitness_centre,
##     amenity=nightclub;
##   - nuovi controlli qualita' dedicati: osm_qc_tourism_attraction.csv,
##     osm_qc_beach.csv, osm_qc_competitor.csv, conteggio per
##     model_status;
##   - l'aggregazione per sezione (sezione 9) e' ora fatta a
##     grana piu' fine (sezione x macro_category x subcategory x
##     model_status, invece di sezione x macro_category x
##     subcategory) per non sommare mai insieme, sotto la stessa
##     etichetta, tag con model_status diverso (es. tourism=hotel,
##     CORE, e tourism=apartment, RAW_ONLY, che in V3 finivano
##     entrambi dentro "accommodation" senza distinzione). Il
##     dettaglio del singolo tag OSM resta disponibile nel dataset
##     a livello di POI e nel QC dedicato. Vedi nota nella sezione 9.
##
## Changelog completo delle versioni precedenti (V2, V3): vedi
## fondo del file, sezione "CHANGELOG STORICO".
##
## NON ANCORA FATTO IN QUESTO SCRIPT (di proposito, invariato
## rispetto alla V3): nessun peso, nessuno score, nessuna
## aggregazione di competitor e complementari nello stesso
## indicatore, nessun Opportunity Index. Solo raccolta,
## classificazione funzionale, georeferenziazione e aggregazione
## per sezione a livello di singola sottocategoria/tag. La
## selezione delle feature per il modello (incluso l'eventuale
## uso delle variabili CORE) e' un passo successivo, separato.
##
## INPUT:
##   data/processed/master_geo_sezioni_palermo.rds  (output di P01_preparazione_geografia_istat.R)
##
## OUTPUT:
##   data/processed/osm_poi_classificati.csv       (un record = un POI, con classificazione + model_status)
##   data/processed/osm_poi_classificati.geojson    (stesso dataset, come punti geografici)
##   data/processed/osm_per_sezione_long.csv        (conteggi e densita' per sezione x sottocategoria x model_status - schema V6, vedi nota)
##   data/processed/osm_qc_categorie.csv            (controllo qualita': conteggio per categoria/sottocategoria)
##   data/processed/osm_qc_model_status.csv         (NUOVO V6: conteggio per model_status)
##   data/processed/osm_qc_match_multiplo.csv       (POI che soddisfano piu' di una regola)
##   data/processed/osm_qc_nearest_fallback.csv     (POI dentro il Comune assegnati a una sezione solo via fallback)
##   data/processed/osm_qc_tourism_attraction.csv   (NUOVO V6: revisione manuale tourism=attraction)
##   data/processed/osm_qc_beach.csv                (NUOVO V6: revisione manuale spiagge/lidi)
##   data/processed/osm_qc_competitor.csv           (NUOVO V6: revisione manuale competitor diretti luggage storage)
## RUOLO NELLA PIPELINE:
##   preparazione della fonte OpenStreetMap utilizzata dai layer
##   territoriali successivi. Lo script interroga Overpass: una nuova
##   esecuzione può quindi riflettere lo stato corrente di OSM.
## ============================================================


## ------------------------------------------------------------
## 0. PACCHETTI
## ------------------------------------------------------------
## NOTA TECNICA (patch post-approvazione V6, nessuna modifica
## metodologica): httr2 sostituito da curl + jsonlite in sezione 3,
## unicamente per compatibilita' con ambienti Windows dove rlang
## resta bloccato a una versione che rompe la catena di dipendenze
## di httr2. Tassonomia, query Overpass, retry logic, join spaziale,
## QC e output NON sono stati toccati (vedi sezione 3).


library(sf)
library(curl)
library(jsonlite)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)

OVERPASS_URL <- "https://overpass-api.de/api/interpreter"


## ------------------------------------------------------------
## 1. TASSONOMIA FUNZIONALE DEI POI
## ------------------------------------------------------------
##
## Ogni riga e' una regola: "se il tag osm_key ha valore osm_value
## (o un valore qualsiasi, se osm_value = NA), il POI appartiene a
## macro_category/subcategory, con lo status model_status ai fini
## del modello". La priorita' (numero piu' basso = piu' importante)
## decide quale regola vince quando un POI ne soddisfa piu' di una.
##
## NUOVO IN V6: colonna model_status (CORE / CANDIDATE / RAW_ONLY).
## Significato (deciso nell'audit metodologico, non rinegoziato qui):
##   CORE      = razionale sufficientemente forte per essere candidata
##               al modello finale. NON significa ingresso automatico
##               nell'Opportunity Index (che resta un passo successivo,
##               separato, e non ancora costruito).
##   CANDIDATE = variabile esplorativa: va raccolta e sottoposta a
##               EDA/QC prima di decidere se usarla.
##   RAW_ONLY  = conservata nel dataset per descrizione/controllo/
##               analisi future, non candidata al modello corrente.
## Nessuna riga viene eliminata dalla raccolta solo perche' e'
## RAW_ONLY: la classificazione funzionale e l'uso nel modello sono
## esplicitamente due cose separate (vedi anche sezione 9).
##
## -- NOTA V6 SU amenity=parcel_locker (macro_category cambiata) --
## In V3, amenity=parcel_locker era classificato come competitor
## diretto (macro_category = "competition", stessa priorita' di
## luggage_locker/left_luggage). L'audit metodologico ha verificato
## che questo era un errore di classificazione: la tesi (cap. 4,
## discussione del caso Roma/ATAC) dichiara esplicitamente che i
## parcel locker (destinati al ritiro di acquisti online e alla
## gestione dei resi) NON sono competitor del luggage storage; la
## documentazione ufficiale OSM conferma che il tag e' definito
## specificamente per il ritiro/spedizione pacchi (parcel_pickup=yes
## di default), un fenomeno concettualmente distinto dal deposito
## bagagli. Da V6, amenity=parcel_locker e' quindi:
##   - macro_category propria e neutra: "adjacent_infrastructure"
##     (non piu' "competition"), per segnalare che si tratta di
##     un'infrastruttura di locker automatizzati adiacente, utile
##     come informazione sulla geografia delle reti di locker, MA
##     non interpretabile come concorrenza diretta;
##   - model_status = RAW_ONLY: raccolto e conservato, non promosso
##     al modello.
##
## -- NOTA V6 SU amenity=hospital / healthcare=hospital --
## Un ospedale puo' comparire in OSM con ENTRAMBI i tag sullo stesso
## nodo/way (amenity=hospital + healthcare=hospital come tag
## complementare, prassi corrente OSM). Per evitare duplicazioni,
## le due regole sotto puntano alla STESSA subcategory ("healthcare"):
## un POI con entrambi i tag soddisfa due regole (viene segnalato in
## match_multiplo, come da controllo qualita' gia' esistente) ma
## produce comunque una sola classificazione, non due righe separate;
## la query Overpass stessa restituisce l'elemento una sola volta
## (unione insiemistica, non concatenazione) anche se intercettato da
## piu' clausole della query.
##
## "competitor_indirect" resta dichiarata NOT_OBSERVABLE_FROM_OSM,
## come in V3: nessuna regola di classificazione esiste per questa
## sottocategoria, e nessuna va aggiunta simulandola con altri tag
## (es. shop=travel_agency NON e' un proxy affidabile). Il dettaglio
## e' in CATEGORIE_NON_OSSERVABILI_DA_OSM, subito dopo la tassonomia.
##
## NON AGGIUNTO IN V6 (decisioni esplicite, non riaperte qui):
##   - aeroway=aerodrome / aeroway=terminal: l'aeroporto Falcone-
##     Borsellino e' un gateway strategico ma e' esterno al confine
##     del Comune di Palermo (vedi nota dedicata dopo la sezione 4bis).
##     Non viene interrogato in questo script: sara' trattato in uno
##     script dedicato ai gateway, con una misura di prossimita'/
##     distanza dalle sezioni censuarie, non con un join point-in-polygon
##     che lo scarterebbe.
##   - office=* / office=government: nessun proxy OSM per pendolarismo
##     o concentrazione di uffici pubblici/privati. La componente
##     verra' eventualmente valutata tramite fonti amministrative piu'
##     appropriate (es. ISTAT, matrice del pendolarismo).
##   - leisure=sports_centre, leisure=pitch, leisure=fitness_centre,
##     amenity=nightclub: esclusi per decisione esplicita (troppo
##     numerosi/eterogenei o senza razionale sufficiente); non
##     vengono interrogati e non compaiono nemmeno incidentalmente
##     in altre clausole della query.

regole_tassonomia <- data.frame(
  priorita       = c( 1,  1,  2,
                      10, 10, 11, 12,
                      20, 20, 20, 20, 20, 21, 21,
                      30, 30, 30, 30, 30,
                      40, 40, 41, 49,
                      50, 50, 50, 50, 50, 55,
                      60, 60, 60, 60, 61, 61,
                      70, 70, 71, 71,
                      80, 81, 81,
                      90, 90, 90),
  macro_category = c("competition", "competition", "adjacent_infrastructure",
                      "gateway", "gateway", "gateway", "gateway",
                      "complementary_services", "complementary_services", "complementary_services",
                      "complementary_services", "complementary_services", "complementary_services",
                      "complementary_services",
                      "complementary_services", "complementary_services", "complementary_services",
                      "complementary_services", "complementary_services",
                      "complementary_services", "complementary_services", "complementary_services",
                      "complementary_services",
                      "attractors", "attractors", "attractors", "attractors", "attractors", "attractors",
                      "attractors", "attractors", "attractors", "attractors", "attractors", "attractors",
                      "demand_generators", "demand_generators", "demand_generators", "demand_generators",
                      "accessibility_support", "accessibility_support", "accessibility_support",
                      "urban_context", "urban_context", "urban_context"),
  subcategory    = c("competitor_direct", "competitor_direct", "parcel_locker",
                      "rail", "rail", "bus_terminal", "port",
                      "accommodation", "accommodation", "accommodation",
                      "accommodation", "accommodation", "accommodation",
                      "accommodation",
                      "food_leisure", "food_leisure", "food_leisure",
                      "food_leisure", "food_leisure",
                      "retail_destination", "retail_destination", "retail_destination",
                      "retail_shop",
                      "tourism_culture", "tourism_culture", "tourism_culture",
                      "tourism_culture", "tourism_culture", "tourism_culture",
                      "leisure", "leisure", "leisure", "leisure", "major_venue", "major_venue",
                      "university", "university", "healthcare", "healthcare",
                      "parking", "bicycle_parking", "bicycle_rental",
                      "pharmacy", "school", "park"),
  osm_key        = c("amenity", "amenity", "amenity",
                      "railway", "railway", "amenity", "amenity",
                      "tourism", "tourism", "tourism", "tourism", "tourism", "tourism", "tourism",
                      "amenity", "amenity", "amenity", "amenity", "amenity",
                      "shop", "shop", "amenity", "shop",
                      "tourism", "tourism", "tourism", "historic", "historic", "tourism",
                      "natural", "leisure", "amenity", "amenity", "leisure", "amenity",
                      "amenity", "amenity", "amenity", "healthcare",
                      "amenity", "amenity", "amenity",
                      "amenity", "amenity", "leisure"),
  osm_value      = c("luggage_locker", "left_luggage", "parcel_locker",
                      "station", "halt", "bus_station", "ferry_terminal",
                      "hotel", "hostel", "guest_house", "apartment", "motel", "chalet", "camp_site",
                      "restaurant", "cafe", "bar", "pub", "fast_food",
                      "mall", "department_store", "marketplace", NA,
                      "museum", "gallery", "viewpoint", "monument", "archaeological_site", "attraction",
                      "beach", "beach_resort", "cinema", "theatre", "stadium", "events_venue",
                      "university", "college", "hospital", "hospital",
                      "parking", "bicycle_parking", "bicycle_rental",
                      "pharmacy", "school", "park"),
  model_status   = c("CORE", "CORE", "RAW_ONLY",
                      "CORE", "CORE", "CORE", "CORE",
                      "CORE", "CORE", "CANDIDATE", "RAW_ONLY", "RAW_ONLY", "RAW_ONLY", "RAW_ONLY",
                      "CORE", "CORE", "CORE", "CORE", "CORE",
                      "CORE", "CORE", "CORE", "CORE",
                      "CORE", "CANDIDATE", "CANDIDATE", "CORE", "CORE", "CANDIDATE",
                      "CORE", "CANDIDATE", "CORE", "CORE", "CANDIDATE", "CANDIDATE",
                      "CORE", "CORE", "CANDIDATE", "CANDIDATE",
                      "CORE", "CANDIDATE", "CANDIDATE",
                      "RAW_ONLY", "RAW_ONLY", "RAW_ONLY"),
  decisione      = c("INVARIATO (V3)", "INVARIATO (V3)",
                      "RICLASSIFICATO V6 (era competition/competitor_direct, priorita 1 - vedi nota sopra)",
                      "INVARIATO (V3, ex n_stazioni_treno)", "INVARIATO (V3, ex n_stazioni_treno)",
                      "INVARIATO (V3)", "INVARIATO (V3)",
                      "INVARIATO (V3)", "INVARIATO (V3)", "INVARIATO (V3)",
                      "INVARIATO (V3) - model_status RAW_ONLY confermato in audit, NON usare come proxy locazioni brevi",
                      "INVARIATO (V3, bassa rilevanza urbana)", "INVARIATO (V3, bassa rilevanza urbana)",
                      "INVARIATO (V3, bassa rilevanza urbana)",
                      "INVARIATO (V3, ex n_poi_ristorazione)", "INVARIATO (V3, ex n_poi_ristorazione)",
                      "INVARIATO (V3, ex n_poi_ristorazione)", "INVARIATO (V3)",
                      "INVARIATO (V3, ex n_poi_ristorazione)",
                      "INVARIATO (V3)", "INVARIATO (V3)", "INVARIATO (V3)",
                      "INVARIATO (V3, ex n_poi_negozi, ora retail_shop)",
                      "INVARIATO (V3)", "INVARIATO (V3)", "INVARIATO (V3)",
                      "INVARIATO (V3)", "INVARIATO (V3)",
                      "INVARIATO (V3) - CANDIDATE confermato, QC dedicato aggiunto in V6 (osm_qc_tourism_attraction.csv)",
                      "INVARIATO (V3)",
                      "INVARIATO (V3) - CANDIDATE confermato, QC dedicato aggiunto in V6 (osm_qc_beach.csv)",
                      "INVARIATO (V3)", "INVARIATO (V3)",
                      "NUOVO V6", "NUOVO V6",
                      "INVARIATO (V3)", "INVARIATO (V3)",
                      "NUOVO V6", "NUOVO V6 (vedi nota su dedup con amenity=hospital)",
                      "INVARIATO (V3, volume potenzialmente alto)",
                      "INVARIATO (V3, RAW/CANDIDATE - non assumere come feature dell'Opportunity Index)",
                      "INVARIATO (V3, RAW/CANDIDATE - non assumere come feature dell'Opportunity Index)",
                      "INVARIATO (V3, ex n_farmacie)", "INVARIATO (V3, ex n_scuole)", "INVARIATO (V3, ex n_parchi)"),
  stringsAsFactors = FALSE
)

# Sottocategorie dichiarate nel framework ma NON osservabili da OSM:
# nessuna regola esiste per loro in regole_tassonomia sopra, e nessuna
# va creata simulandole con altri tag. Servono solo a documentare
# esplicitamente il gap, non a generare conteggi (restano fuori sia
# dalla query Overpass sia dall'aggregazione per sezione). INVARIATO
# rispetto a V3.
CATEGORIE_NON_OSSERVABILI_DA_OSM <- data.frame(
  macro_category = "competition",
  subcategory = "competitor_indirect",
  stato = "NOT_OBSERVABLE_FROM_OSM",
  motivazione = "Nessun tag OSM affidabile per il concetto (verificato su wiki.openstreetmap.org). Richiede censimento da fonti commerciali/web.",
  stringsAsFactors = FALSE
)

# Soglia oltre la quale una sottocategoria viene segnalata come
# "numerosita' anormalmente elevata" nel controllo qualita' (non
# comporta nessuna esclusione automatica, solo un messaggio).
# INVARIATO rispetto a V3.
SOGLIA_VOLUME_ANOMALO <- 3000


## ------------------------------------------------------------
## 2. FUNZIONE DI CLASSIFICAZIONE
## ------------------------------------------------------------
## NUOVO IN V6: restituisce anche model_status, letto dalla riga
## di regole_tassonomia che vince per priorita' (nessun'altra
## modifica alla logica di matching rispetto a V3).

classifica_poi <- function(tags, regole = regole_tassonomia) {

  if (is.null(tags) || length(tags) == 0) {
    return(list(
      macro_category = NA_character_,
      subcategory = NA_character_,
      osm_key = NA_character_,
      osm_value = NA_character_,
      model_status = NA_character_,
      match_multiplo = FALSE,
      categorie_alternative = NA_character_
    ))
  }

  match_ok <- vapply(seq_len(nrow(regole)), function(i) {
    chiave <- regole$osm_key[i]
    valore_atteso <- regole$osm_value[i]
    valore_tag <- tags[[chiave]]
    if (is.null(valore_tag)) return(FALSE)
    if (is.na(valore_atteso)) return(TRUE)  # NA = qualsiasi valore di quel tag
    identical(valore_tag, valore_atteso)
  }, logical(1))

  trovate <- regole[match_ok, , drop = FALSE]

  if (nrow(trovate) == 0) {
    return(list(
      macro_category = NA_character_,
      subcategory = NA_character_,
      osm_key = NA_character_,
      osm_value = NA_character_,
      model_status = NA_character_,
      match_multiplo = FALSE,
      categorie_alternative = NA_character_
    ))
  }

  trovate <- trovate[order(trovate$priorita), ]
  principale <- trovate[1, ]

  alternative <- if (nrow(trovate) > 1) {
    paste(unique(paste0(trovate$subcategory[-1], " (", trovate$osm_key[-1], "=",
                         ifelse(is.na(trovate$osm_value[-1]), "*", trovate$osm_value[-1]), ")")),
          collapse = "; ")
  } else {
    NA_character_
  }

  list(
    macro_category = principale$macro_category,
    subcategory = principale$subcategory,
    osm_key = principale$osm_key,
    osm_value = if (is.na(principale$osm_value)) tags[[principale$osm_key]] else principale$osm_value,
    model_status = principale$model_status,
    match_multiplo = nrow(trovate) > 1,
    categorie_alternative = alternative
  )
}


## ------------------------------------------------------------
## 3. FUNZIONE DI FETCH DA OVERPASS (con retry)
## ------------------------------------------------------------
## Query, semantica del retry (stesso meccanismo su HTTP 429/504) e
## timeout: INVARIATI rispetto alla V6 approvata. E' cambiato SOLO
## il livello di trasporto HTTP: da httr2 (request/req_body_form/
## req_timeout/req_error/req_perform/resp_status/resp_body_json) a
## curl + jsonlite, per compatibilita' con ambienti dove httr2 non
## e' installabile (dipendenza da rlang bloccata). La richiesta resta
## un POST application/x-www-form-urlencoded con un singolo campo
## "data" contenente la query (stessa forma prodotta da
## req_body_form(data = query)), stesso timeout in secondi, stesso
## codice di stato HTTP letto ed esaminato, stessa struttura a lista
## annidata restituita in caso di successo (jsonlite::fromJSON con
## simplifyVector = FALSE, per compatibilita' con l'accesso a
## el$type/el$id/el$lat/el$center$lat/el$center$lon/el$tags[[...]]
## usato in sezione 5, identico a quanto produceva resp_body_json()).

overpass_fetch_all <- function(bbox, max_retries = 5) {
  bbox_str <- paste(bbox["ymin"], bbox["xmin"], bbox["ymax"], bbox["xmax"], sep = ",")

  query <- sprintf('
    [out:json][timeout:180];
    (
      // 1. COMPETIZIONE - deposito bagagli / locker -----------------------
      // amenity=parcel_locker resta qui SOLO per la raccolta dati: dalla
      // classificazione (sezione 1) e classificato come adjacent_infrastructure/
      // RAW_ONLY, NON come competitor_direct (vedi nota V6 sopra).
      node["amenity"="luggage_locker"](%1$s);
      node["amenity"="left_luggage"](%1$s);
      node["amenity"="parcel_locker"](%1$s);
      way["amenity"="parcel_locker"](%1$s);

      // 2. SERVIZI COMPLEMENTARI - ricettivita ----------------------------
      node["tourism"~"^(hotel|hostel|guest_house|apartment|motel|chalet|camp_site)$"](%1$s);
      way["tourism"~"^(hotel|hostel|guest_house|apartment|motel|chalet|camp_site)$"](%1$s);

      // 3. SERVIZI COMPLEMENTARI - food & leisure ------------------------
      node["amenity"~"^(restaurant|cafe|bar|pub|fast_food)$"](%1$s);

      // 4. SERVIZI COMPLEMENTARI - retail --------------------------------
      node["shop"](%1$s);
      way["shop"~"^(mall|department_store)$"](%1$s);
      node["amenity"="marketplace"](%1$s);
      way["amenity"="marketplace"](%1$s);

      // 5. ATTRATTORI turismo/cultura -------------------------------------
      node["tourism"~"^(attraction|museum|gallery|viewpoint)$"](%1$s);
      way["tourism"~"^(attraction|museum|gallery|viewpoint)$"](%1$s);
      node["historic"~"^(monument|archaeological_site)$"](%1$s);
      way["historic"~"^(monument|archaeological_site)$"](%1$s);

      // 6. ATTRATTORI leisure / destinazioni urbane -----------------------
      node["natural"="beach"](%1$s);
      way["natural"="beach"](%1$s);
      node["leisure"="beach_resort"](%1$s);
      way["leisure"="beach_resort"](%1$s);
      node["amenity"~"^(cinema|theatre)$"](%1$s);

      // 6bis. ATTRATTORI - grandi venue / domanda event-driven (NUOVO V6) --
      // Aggiunte per analogia con il caso Amsterdam/Paradiso discusso
      // nellaudit (domanda concentrata nello spazio e nel tempo). Tag
      // verificati sul wiki OSM prima di scrivere la query.
      node["leisure"="stadium"](%1$s);
      way["leisure"="stadium"](%1$s);
      node["amenity"="events_venue"](%1$s);
      way["amenity"="events_venue"](%1$s);

      // 7. UNIVERSITA -------------------------------------------------------
      node["amenity"~"^(university|college)$"](%1$s);
      way["amenity"~"^(university|college)$"](%1$s);

      // 7bis. SANITA - generatore di domanda (NUOVO V6, CANDIDATE) ---------
      // amenity=hospital e healthcare=hospital possono comparire sullo
      // stesso elemento OSM (tag complementari, prassi corrente): questo
      // non produce righe duplicate, ne nella query (unione insiemistica
      // di Overpass) ne nella classificazione (stessa subcategory
      // "healthcare" per entrambe le regole, vedi sezione 1 e sezione 8).
      node["amenity"="hospital"](%1$s);
      way["amenity"="hospital"](%1$s);
      node["healthcare"="hospital"](%1$s);
      way["healthcare"="hospital"](%1$s);

      // 8. GATEWAY ferroviario (SFM) - NON i tram/bus AMAT, gia in GTFS ----
      node["railway"~"^(station|halt)$"](%1$s);
      way["railway"~"^(station|halt)$"](%1$s);

      // 9. GATEWAY bus - solo terminal, non le fermate urbane (gia AMAT) ---
      node["amenity"="bus_station"](%1$s);
      way["amenity"="bus_station"](%1$s);

      // 10. GATEWAY porto/traghetti -----------------------------------------
      node["amenity"="ferry_terminal"](%1$s);
      way["amenity"="ferry_terminal"](%1$s);

      // NOTA V6: nessuna clausola aeroway=* qui. L aeroporto Falcone-
      // Borsellino e un gateway strategico ma e esterno al confine del
      // Comune di Palermo: viene deliberatamente gestito in uno script
      // dedicato ai gateway, con una misura di distanza/prossimita dalle
      // sezioni censuarie, non con un join point-in-polygon che lo
      // scarterebbe (vedi nota dopo la sezione 4bis).

      // 11. SUPPORTO ACCESSIBILITA -------------------------------------------
      way["amenity"="parking"](%1$s);
      node["amenity"="parking"](%1$s);
      node["amenity"~"^(bicycle_parking|bicycle_rental)$"](%1$s);

      // 12. VECCHIE CATEGORIE - mantenute nel raw dataset, escluse dal modello
      node["amenity"="pharmacy"](%1$s);
      node["amenity"="school"](%1$s);
      way["leisure"="park"](%1$s);
      node["leisure"="park"](%1$s);

      // NOTA V6: nessuna clausola office=*, office=government,
      // leisure=sports_centre, leisure=pitch, leisure=fitness_centre,
      // amenity=nightclub. Esclusioni deliberate (vedi sezione 1):
      // nessun proxy OSM per pendolarismo/uffici; strutture sportive
      // minori/palestre giudicate troppo numerose o senza razionale
      // sufficiente per questa versione.
    );
    out center tags;
  ', bbox_str)

  for (attempt in seq_len(max_retries)) {
    corpo_richiesta <- paste0("data=", curl::curl_escape(query))

    handle <- curl::new_handle()
    curl::handle_setopt(
      handle,
      post = TRUE,
      postfields = corpo_richiesta,
      timeout = 200
    )
    curl::handle_setheaders(handle, "Content-Type" = "application/x-www-form-urlencoded")

    resp <- curl::curl_fetch_memory(OVERPASS_URL, handle = handle)

    status <- resp$status_code

    if (status == 200) {
      return(jsonlite::fromJSON(rawToChar(resp$content), simplifyVector = FALSE))
    }

    if (status == 429 || status == 504) {
      wait <- 30 * attempt
      message(sprintf(
        "Server Overpass occupato (HTTP %d), riprovo tra %ds (tentativo %d/%d)...",
        status, wait, attempt, max_retries
      ))
      Sys.sleep(wait)
    } else {
      stop(sprintf("Errore Overpass inatteso: HTTP %d", status))
    }
  }

  stop("Overpass continua a rispondere 429/504 dopo tutti i tentativi. Riprova tra qualche minuto.")
}


## ------------------------------------------------------------
## 4. LETTURA DELLE SEZIONI CENSUARIE - INVARIATA
## ------------------------------------------------------------

path_sezioni <- "data/processed/master_geo_sezioni_palermo.rds"

if (!file.exists(path_sezioni)) {
  stop(sprintf(
    "Manca %s. Esegui prima P01_preparazione_geografia_istat.R.",
    path_sezioni
  ))
}

sezioni <- readRDS(path_sezioni)

candidati_id <- c("SEZ21_ID", "geo_id_sezione", "id_sezione")
col_id_trovata <- candidati_id[candidati_id %in% names(sezioni)][1]

if (is.na(col_id_trovata)) {
  stop(
    "Non trovo nessuna colonna identificativa nota (",
    paste(candidati_id, collapse = ", "),
    ") nel file delle sezioni.\nColonne disponibili:\n",
    paste(names(sezioni), collapse = ", ")
  )
}
message("Colonna identificativa della sezione rilevata: ", col_id_trovata)

sezioni <- sezioni %>% rename(SEZ21_ID = all_of(col_id_trovata))

candidati_superficie <- c("superficie_km2", "geo_superficie_km2")
col_superficie_trovata <- candidati_superficie[candidati_superficie %in% names(sezioni)][1]

if (is.na(col_superficie_trovata)) {
  stop(
    "Non trovo nessuna colonna di superficie nota (",
    paste(candidati_superficie, collapse = ", "),
    ") nel file delle sezioni.\nColonne disponibili:\n",
    paste(names(sezioni), collapse = ", ")
  )
}
if (col_superficie_trovata != "superficie_km2") {
  sezioni <- sezioni %>% rename(superficie_km2 = all_of(col_superficie_trovata))
}

if (!"SEZ21_ID" %in% names(sezioni)) {
  stop("Il file delle sezioni deve avere una colonna 'SEZ21_ID'.")
}
if (is.na(st_crs(sezioni))) st_crs(sezioni) <- 4326

message(sprintf("Sezioni censuarie lette: %d", nrow(sezioni)))


## ------------------------------------------------------------
## 4bis. CONFINE COMUNALE - INVARIATO
## ------------------------------------------------------------
## Le sezioni di censimento ISTAT sono una tassellazione ufficiale
## del territorio comunale (nessun buco tra sezioni adiacenti): la
## loro unione produce quindi il confine amministrativo del Comune
## di Palermo, senza bisogno di un file di confine a parte. Questa
## geometria - non una soglia di distanza arbitraria - e' il criterio
## con cui si decide, in sezione 6, se un POI scaricato dal bounding
## box rettangolare di Overpass appartiene davvero a Palermo o a un
## comune limitrofo (Villabate, Monreale, ecc.) intercettato dal box.
## Logica invariata rispetto a V3.

confine_comune <- sezioni %>% st_union() %>% st_make_valid()

message(sprintf(
  "Confine comunale costruito per unione di %d sezioni (area: %.1f km2).",
  nrow(sezioni),
  as.numeric(st_area(confine_comune)) / 1e6
))

## --- NOTA METODOLOGICA V6: AEROPORTO FALCONE-BORSELLINO -----------
## Aeroporto Falcone-Borsellino: gateway strategico esterno al
## confine comunale. Sara' trattato separatamente mediante una
## misura di prossimita'/distanza dalle sezioni censuarie e non
## tramite assegnazione point-in-polygon.
##
## Motivazione: l'aeroporto si trova nel Comune di Cinisi, fuori dal
## confine_comune costruito sopra. Se fosse aggiunto alla query
## Overpass e sottoposto alla stessa logica di join POI -> sezione
## usata in sezione 6 per railway/bus_station/ferry_terminal (basata
## sull'appartenenza al confine comunale), verrebbe sistematicamente
## escluso dal filtro st_intersects(poi_sf, confine_comune) e
## finirebbe nel gruppo "POI fuori dal Comune di Palermo" invece di
## essere trattato come gateway esterno rilevante. Per questo motivo
## la feature aeroporto NON viene costruita in questo script: la sua
## costruzione (distanza dal gateway per ciascuna sezione, calcolata
## a prescindere dall'appartenenza al confine comunale) e' rinviata a
## uno script dedicato ai gateway strategici.
## --------------------------------------------------------------------


## ------------------------------------------------------------
## 5. DOWNLOAD ED ESTRAZIONE DEI POI (query ampliata V6, stesso principio)
## ------------------------------------------------------------

message("Scarico tutti i POI di Palermo in un'unica richiesta a Overpass (tassonomia V6)...")

bbox <- st_bbox(sezioni)
result <- overpass_fetch_all(bbox)

elements <- result$elements
message(sprintf("Ricevuti %d elementi da OSM.", length(elements)))

## NUOVO IN V6 rispetto a V3: viene salvato anche model_status per
## ciascun POI, oltre ai campi gia' presenti in V3 (osm_id, osm_type,
## name, operator, network, public_transport, railway, park_ride).
## Come in V3, ogni elemento viene mantenuto anche se non soddisfa
## nessuna regola di classificazione (macro_category/model_status
## restano NA invece di scartare la riga in silenzio).

poi_raw <- do.call(rbind, lapply(elements, function(el) {

  lat <- if (!is.null(el$lat)) el$lat else if (!is.null(el$center)) el$center$lat else NA_real_
  lon <- if (!is.null(el$lon)) el$lon else if (!is.null(el$center)) el$center$lon else NA_real_

  tags <- el$tags
  if (is.null(tags)) tags <- list()

  cls <- classifica_poi(tags)

  data.frame(
    osm_id = paste0(el$type, "/", el$id),
    osm_type = el$type,
    name = if (!is.null(tags[["name"]])) tags[["name"]] else NA_character_,
    lon = lon,
    lat = lat,
    macro_category = cls$macro_category,
    subcategory = cls$subcategory,
    osm_key = cls$osm_key,
    osm_value = cls$osm_value,
    model_status = cls$model_status,
    match_multiplo = cls$match_multiplo,
    categorie_alternative = cls$categorie_alternative,
    operator = if (!is.null(tags[["operator"]])) tags[["operator"]] else NA_character_,
    network = if (!is.null(tags[["network"]])) tags[["network"]] else NA_character_,
    public_transport = if (!is.null(tags[["public_transport"]])) tags[["public_transport"]] else NA_character_,
    railway = if (!is.null(tags[["railway"]])) tags[["railway"]] else NA_character_,
    park_ride = if (!is.null(tags[["park_ride"]])) tags[["park_ride"]] else NA_character_,
    source = "OpenStreetMap",
    stringsAsFactors = FALSE
  )
}))

message(sprintf("POI estratti (tutti, classificati o meno): %d", nrow(poi_raw)))


## ------------------------------------------------------------
## 6. JOIN SPAZIALE: POI -> SEZIONE CENSUARIA - INVARIATO
## ------------------------------------------------------------
## Logica di filtro territoriale, join primario st_within e
## fallback nearest documentato: INVARIATA rispetto a V3, come da
## indicazione esplicita di non toccare la logica spaziale gia'
## validata. Nessuna modifica in questa sezione.

poi_con_coord <- poi_raw %>% filter(!is.na(lon), !is.na(lat))
n_senza_coord <- nrow(poi_raw) - nrow(poi_con_coord)

poi_sf <- st_as_sf(poi_con_coord, coords = c("lon", "lat"), crs = 4326, remove = FALSE)

# 6.1 Filtro territoriale: dentro o fuori il confine del Comune di
# Palermo. st_intersects (non st_within) per non perdere i POI che
# cadono esattamente sul bordo esterno del Comune.
poi_sf$dentro_comune_palermo <- lengths(st_intersects(poi_sf, confine_comune)) > 0

poi_dentro_comune <- poi_sf %>% filter(dentro_comune_palermo)
poi_fuori_comune  <- poi_sf %>% filter(!dentro_comune_palermo)

message(sprintf(
  "POI fuori dal confine del Comune di Palermo (esclusi dal join per sezione, mantenuti nel dataset raw): %d su %d",
  nrow(poi_fuori_comune), nrow(poi_sf)
))

# 6.2 Join primario: punto dentro il poligono di sezione (st_within),
# solo sui POI gia' confermati dentro il Comune.
poi_within <- st_join(poi_dentro_comune, sezioni["SEZ21_ID"], join = st_within)

n_senza_sezione <- sum(is.na(poi_within$SEZ21_ID))
message(sprintf(
  "POI dentro il Comune assegnati direttamente a una sezione (punto dentro il poligono): %d su %d (%.1f%%)",
  nrow(poi_within) - n_senza_sezione, nrow(poi_within),
  100 * (nrow(poi_within) - n_senza_sezione) / nrow(poi_within)
))

poi_within$sezione_da_nearest_fallback <- FALSE

if (n_senza_sezione > 0) {

  # 6.3 Fallback DOCUMENTATO, solo per POI gia' confermati dentro il
  # confine comunale ma non catturati da nessun poligono di sezione.
  # Resta un fallback, MAI il criterio ordinario di assegnazione.

  senza_sezione <- poi_within %>% filter(is.na(SEZ21_ID))

  nearest_idx <- st_nearest_feature(senza_sezione, sezioni)
  senza_sezione$SEZ21_ID <- sezioni$SEZ21_ID[nearest_idx]
  senza_sezione$sezione_da_nearest_fallback <- TRUE

  message(sprintf(
    "POI dentro il Comune ma non catturati da nessun poligono di sezione, recuperati con la sezione piu' vicina (fallback documentato): %d",
    nrow(senza_sezione)
  ))

  poi_within <- poi_within %>%
    filter(!is.na(SEZ21_ID)) %>%
    bind_rows(senza_sezione)
}

# 6.4 Ricompone il dataset completo: POI dentro il Comune (con
# sezione assegnata) + POI fuori dal Comune (senza sezione, mantenuti
# per l'audit ma esclusi dall'aggregazione per sezione in sezione 9).
poi_fuori_comune$SEZ21_ID <- NA_character_
poi_fuori_comune$sezione_da_nearest_fallback <- NA

poi_classificati <- poi_within %>%
  bind_rows(poi_fuori_comune) %>%
  st_drop_geometry() %>%
  rename(id_sezione = SEZ21_ID)


## ------------------------------------------------------------
## 7. SALVATAGGIO DEL DATASET NORMALIZZATO (raw + classificato)
## ------------------------------------------------------------
## Invariato nella struttura rispetto a V3: poi_classificati ora
## contiene anche la colonna model_status (propagata dalla sezione 5).

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)

write_csv(poi_classificati, "data/processed/osm_poi_classificati.csv", na = "")
message("Salvato: data/processed/osm_poi_classificati.csv (", nrow(poi_classificati), " POI)")

poi_geo <- poi_classificati %>% filter(!is.na(lon), !is.na(lat))
poi_geo_sf <- st_as_sf(poi_geo, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
st_write(poi_geo_sf, "data/processed/osm_poi_classificati.geojson", delete_dsn = TRUE, quiet = TRUE)
message("Salvato: data/processed/osm_poi_classificati.geojson (", nrow(poi_geo_sf), " punti)")


## ------------------------------------------------------------
## 8. CONTROLLI DI QUALITA'
## ------------------------------------------------------------
## Struttura invariata rispetto a V3 per i controlli 8.1-8.9 (stessa
## logica, stesso ordine). NUOVO IN V6: 8.3bis (conteggio per
## model_status), 8.10bis (nota su co-localizzazione retail_destination/
## retail_shop), 8.12 (QC tourism=attraction), 8.13 (QC beach/lidi),
## 8.14 (QC competitor luggage storage). Il controllo AMAT (ex 8.8) e'
## rinumerato 8.15 e mantenuto identico nella logica, come richiesto
## esplicitamente ("controllo finale che le fermate AMAT ordinarie non
## siano state reintrodotte").

cat(
  "\n",
  "============================================================\n",
  "CONTROLLO QUALITA' - POI OSM CLASSIFICATI (V6)\n",
  "============================================================\n",
  sep = ""
)

# 8.1 Tabella categoria -> sottocategoria -> numero POI (invariato)
tabella_categorie <- poi_classificati %>%
  count(macro_category, subcategory, name = "numero_poi") %>%
  arrange(desc(numero_poi))

cat("\n-- Categoria -> sottocategoria -> numero POI --\n")
as.data.frame(tabella_categorie)

write_csv(tabella_categorie, "data/processed/osm_qc_categorie.csv", na = "")

# 8.2 Categorie previste dalla tassonomia ma con zero risultati (invariato)
attese <- regole_tassonomia %>% distinct(macro_category, subcategory)
zero_risultati <- attese %>%
  anti_join(
    tabella_categorie %>% filter(!is.na(subcategory)),
    by = c("macro_category", "subcategory")
  )
if (nrow(zero_risultati) > 0) {
  cat("\nATTENZIONE - sottocategorie previste ma con ZERO risultati:\n")
  print(zero_risultati, n = Inf)
} else {
  cat("\nNessuna sottocategoria con zero risultati.\n")
}

# 8.3 Categorie con numerosita' anormalmente elevata (invariato)
alto_volume <- tabella_categorie %>% filter(numero_poi > SOGLIA_VOLUME_ANOMALO)
if (nrow(alto_volume) > 0) {
  cat(sprintf("\nATTENZIONE - sottocategorie con piu' di %d POI (volume da verificare):\n", SOGLIA_VOLUME_ANOMALO))
  print(alto_volume)
} else {
  cat(sprintf("\nNessuna sottocategoria sopra la soglia di %d POI.\n", SOGLIA_VOLUME_ANOMALO))
}

# 8.3bis (NUOVO V6) Numerosita' per model_status - complessiva e per
# macro_category, cosi' da rendere immediatamente visibile quanti POI
# raccolti sono CORE, CANDIDATE o RAW_ONLY.
qc_model_status <- poi_classificati %>%
  filter(!is.na(model_status)) %>%
  count(model_status, name = "numero_poi") %>%
  arrange(match(model_status, c("CORE", "CANDIDATE", "RAW_ONLY")))

cat("\n-- Numerosita' complessiva per model_status --\n")
print(qc_model_status)

qc_model_status_dettaglio <- poi_classificati %>%
  filter(!is.na(model_status)) %>%
  count(macro_category, subcategory, osm_value, model_status, name = "numero_poi") %>%
  arrange(macro_category, subcategory, match(model_status, c("CORE", "CANDIDATE", "RAW_ONLY")))

cat("\n-- Numerosita' per model_status, dettaglio per tag --\n")
print(qc_model_status_dettaglio)

write_csv(qc_model_status_dettaglio, "data/processed/osm_qc_model_status.csv", na = "")
message("Salvato: data/processed/osm_qc_model_status.csv")

# 8.4 Duplicati di osm_id (invariato)
duplicati_id <- poi_classificati %>% count(osm_id, name = "n") %>% filter(n > 1)
cat(sprintf("\nosm_id duplicati: %d\n", nrow(duplicati_id)))
if (nrow(duplicati_id) > 0) print(head(duplicati_id, 20))

# 8.5 POI senza coordinate (invariato)
cat(sprintf("POI senza coordinate: %d\n", n_senza_coord))

# 8.6 POI senza nome (segnalati, NON eliminati) (invariato)
senza_nome <- poi_classificati %>%
  filter(is.na(name)) %>%
  count(macro_category, subcategory, name = "poi_senza_nome") %>%
  arrange(desc(poi_senza_nome))
cat("\nPOI senza nome, per categoria (mantenuti nel dataset):\n")
print(senza_nome)

# 8.7 POI fuori dal confine del Comune di Palermo (invariato)
n_fuori_comune_tot <- sum(!poi_classificati$dentro_comune_palermo, na.rm = TRUE)
cat(sprintf(
  "\nPOI fuori dal confine del Comune di Palermo (esclusi dall'aggregazione per sezione, mantenuti nel dataset raw): %d\n",
  n_fuori_comune_tot
))

# 8.7bis POI dentro il Comune assegnati a una sezione solo tramite
# fallback "sezione piu' vicina" (invariato: mai criterio ordinario).
n_fallback <- sum(poi_classificati$sezione_da_nearest_fallback, na.rm = TRUE)
cat(sprintf(
  "POI dentro il Comune assegnati a una sezione tramite fallback 'sezione piu' vicina' (nessun poligono li conteneva direttamente): %d\n",
  n_fallback
))
if (n_fallback > 0) {
  fallback_dettaglio <- poi_classificati %>%
    filter(sezione_da_nearest_fallback) %>%
    select(osm_id, name, macro_category, subcategory, model_status, id_sezione)
  write_csv(fallback_dettaglio, "data/processed/osm_qc_nearest_fallback.csv", na = "")
  message("Salvato: data/processed/osm_qc_nearest_fallback.csv (verificare manualmente)")
}

# 8.9 POI che soddisfano piu' di una regola di classificazione (invariato)
match_multipli <- poi_classificati %>%
  filter(match_multiplo) %>%
  select(osm_id, name, macro_category, subcategory, model_status, osm_key, osm_value, categorie_alternative)

cat(sprintf("\nPOI con classificazione ambigua (piu' di una regola soddisfatta): %d\n", nrow(match_multipli)))
if (nrow(match_multipli) > 0) {
  write_csv(match_multipli, "data/processed/osm_qc_match_multiplo.csv", na = "")
  message("Salvato: data/processed/osm_qc_match_multiplo.csv (rivedere manualmente prima di usare i dati)")
}

# 8.10 POI non classificati da nessuna regola (invariato)
non_classificati <- poi_classificati %>% filter(is.na(macro_category))
cat(sprintf("\nPOI scaricati ma non classificati da nessuna regola: %d\n", nrow(non_classificati)))
if (nrow(non_classificati) > 0) {
  message("Questi POI indicano un disallineamento tra la query Overpass e regole_tassonomia: controllare.")
}

# 8.10bis (NUOVO V6) Nota informativa su co-localizzazione concettuale
# retail_destination / retail_shop. NON e' un errore ne' una
# duplicazione fisica (un centro commerciale genera legittimamente
# molti nodi shop=* al proprio interno, cfr. audit sezione 4.2): e'
# solo una segnalazione utile per la futura fase di feature selection,
# quando si decidera' come combinare le variabili.
retail_dest_per_sezione <- poi_classificati %>%
  filter(subcategory == "retail_destination", !is.na(id_sezione)) %>%
  count(id_sezione, name = "n_retail_destination")
retail_shop_per_sezione <- poi_classificati %>%
  filter(subcategory == "retail_shop", !is.na(id_sezione)) %>%
  count(id_sezione, name = "n_retail_shop")
sezioni_con_entrambi <- inner_join(retail_dest_per_sezione, retail_shop_per_sezione, by = "id_sezione")
cat(sprintf(
  "\nNota co-localizzazione (non un errore): %d sezioni contengono sia retail_destination sia retail_shop. Un centro commerciale/mercato genera tipicamente molti nodi shop=* al proprio interno: le due sottocategorie NON vanno sommate insieme come se fossero fenomeni indipendenti in fase di modellazione.\n",
  nrow(sezioni_con_entrambi)
))

# 8.11 Sottocategorie dichiarate ma non osservabili da OSM (invariato)
cat("\nSottocategorie dichiarate NOT_OBSERVABLE_FROM_OSM (nessuna query, nessun conteggio):\n")
print(CATEGORIE_NON_OSSERVABILI_DA_OSM, row.names = FALSE)

# 8.12 (NUOVO V6) QC dedicato: tourism=attraction -----------------------
# Estrae tutti i POI la cui classificazione principale e' tourism=
# attraction (model_status CANDIDATE), per consentire una revisione
# manuale dei valori name= prima di decidere se promuovere la
# categoria. Nessuna esclusione o modifica automatica: solo export
# per controllo umano.
qc_tourism_attraction <- poi_classificati %>%
  filter(osm_key == "tourism", osm_value == "attraction") %>%
  select(osm_id, name, macro_category, subcategory, osm_key, osm_value,
         model_status, categorie_alternative, lon, lat, id_sezione)

cat(sprintf("\nQC tourism=attraction: %d POI da rivedere manualmente.\n", nrow(qc_tourism_attraction)))
write_csv(qc_tourism_attraction, "data/processed/osm_qc_tourism_attraction.csv", na = "")
message("Salvato: data/processed/osm_qc_tourism_attraction.csv (revisione manuale prima di eventuale promozione a CORE)")

# 8.13 (NUOVO V6) QC dedicato: spiagge e stabilimenti balneari/lidi -----
# Include sia natural=beach (CORE) sia leisure=beach_resort (CANDIDATE)
# per permettere una verifica visiva congiunta della copertura OSM
# nelle principali aree costiere del Comune (Mondello, Addaura,
# Sferracavallo e altre eventualmente intercettate). Nessun POI viene
# aggiunto o geocodificato manualmente: se la copertura risultasse
# insufficiente, il limite va documentato, non colmato qui.
# NOTA: il filtro include anche i POI in cui beach/beach_resort compare
# solo come categoria alternativa (es. una spiaggia taggata anche
# tourism=attraction, che vincerebbe come classificazione principale
# per priorita' piu' alta) - altrimenti la verifica di copertura
# costiera perderebbe silenziosamente questi casi.
qc_beach <- poi_classificati %>%
  filter(
    osm_value %in% c("beach", "beach_resort") |
      str_detect(coalesce(categorie_alternative, ""), "beach")
  ) %>%
  select(osm_id, name, macro_category, subcategory, osm_key, osm_value,
         model_status, categorie_alternative, lon, lat, id_sezione)

cat(sprintf("\nQC spiagge/lidi: %d POI (natural=beach + leisure=beach_resort) da rivedere manualmente.\n", nrow(qc_beach)))
write_csv(qc_beach, "data/processed/osm_qc_beach.csv", na = "")
message("Salvato: data/processed/osm_qc_beach.csv (verificare copertura su Mondello, Addaura, Sferracavallo e altre aree costiere)")

# 8.14 (NUOVO V6) QC dedicato: competitor diretti luggage storage -------
# Esporta tutti i competitor_direct (amenity=luggage_locker,
# amenity=left_luggage) con coordinate, per verificare se OSM
# intercetta servizi noti nell'area della Stazione Centrale di
# Palermo (es. Kipoint/KiBag). Il controllo e' solo un supporto alla
# lettura: nessun POI viene aggiunto o inventato. Se un competitor
# noto non compare tra i risultati, e' un limite di copertura OSM da
# documentare, non da correggere manualmente qui.
qc_competitor <- poi_classificati %>%
  filter(subcategory == "competitor_direct") %>%
  select(osm_id, name, macro_category, subcategory, osm_key, osm_value,
         model_status, lon, lat, id_sezione)

cat(sprintf("\nQC competitor luggage storage: %d POI (amenity=luggage_locker / left_luggage) da rivedere manualmente.\n", nrow(qc_competitor)))
write_csv(qc_competitor, "data/processed/osm_qc_competitor.csv", na = "")
message("Salvato: data/processed/osm_qc_competitor.csv (verificare copertura, in particolare area Stazione Centrale)")

nomi_noti_pattern <- "kipoint|kibag|ki point|ki bag"
match_nomi_noti <- qc_competitor %>%
  filter(!is.na(name), str_detect(str_to_lower(name), nomi_noti_pattern))
if (nrow(match_nomi_noti) > 0) {
  cat(sprintf(
    "\nTrovati %d record con nome compatibile con operatori noti (Kipoint/KiBag) - verificare comunque manualmente le coordinate:\n",
    nrow(match_nomi_noti)
  ))
  print(match_nomi_noti %>% select(osm_id, name, lon, lat, id_sezione))
} else {
  cat("\nNessun record con nome riconducibile a Kipoint/KiBag trovato nell'estrazione OSM: possibile gap di copertura per un competitor noto e attivo (verificare manualmente, non aggiungere il POI a mano in questo script).\n")
}

# 8.15 (ex 8.8) Verifica anti-duplicazione con le fermate AMAT (GTFS) ---
# INVARIATO rispetto a V3: la query Overpass non richiede in nessun
# punto highway=bus_stop, railway=tram_stop, railway=stop o
# public_transport=platform/stop_position (le fermate urbane sono gia'
# coperte dal GTFS AMAT): per costruzione non possono comparire qui.
# Controllo difensivo, nel caso il dataset OSM esponga in futuro questi
# valori anche sotto railway=*.
fermate_sospette <- poi_classificati %>%
  filter(railway %in% c("tram_stop", "stop"))
if (nrow(fermate_sospette) > 0) {
  warning(sprintf(
    "Trovate %d righe con railway in (tram_stop, stop): possibile sovrapposizione con le fermate AMAT. Verificare la query.",
    nrow(fermate_sospette)
  ))
} else {
  cat("\nNessuna sovrapposizione con fermate tram/bus AMAT (railway=tram_stop/stop non interrogato).\n")
}

cat("============================================================\n")


## ------------------------------------------------------------
## 9. AGGREGAZIONE PER SEZIONE (formato lungo, grana V6)
## ------------------------------------------------------------
## MODIFICATO IN V6 rispetto a V3. In V3 l'aggregazione era a grana
## sezione x macro_category x subcategory: questo sommava insieme,
## sotto un'unica etichetta "accommodation", tag con model_status
## diverso (es. tourism=hotel, CORE, insieme a tourism=apartment,
## RAW_ONLY - la stessa cosa accadeva per tourism_culture, con
## tourism=museum CORE sommato a tourism=gallery CANDIDATE, e per
## leisure, con natural=beach CORE sommato a leisure=beach_resort
## CANDIDATE). Questo contraddiceva il principio "non costruire somme
## tra categorie concettualmente diverse".
##
## Da V6, la grana dell'aggregazione include anche model_status: ogni
## riga del file lungo e' quindi sezione x macro_category x subcategory
## x model_status, cosi' che nessuna somma unisca mai un CORE con un
## CANDIDATE o un RAW_ONLY. Chi consuma il file (incluso il master
## dataset, gia' segnalato in V3 come da aggiornare per il nuovo
## schema) risale al totale per sottocategoria sommando le righe con
## model_status diversi solo se lo fa consapevolmente.
##
## NOTA TECNICA IMPORTANTE: la grana NON include osm_key/osm_value.
## Il motivo e' evitare un bug di disallineamento nel join: la regola
## "shop=*" (retail_shop) ha osm_value = NA nella tassonomia (qualsiasi
## valore di shop=*), ma il valore effettivo salvato per ogni POI in
## poi_classificati$osm_value e' lo shop specifico (es. "bakery",
## "clothes", ...). Se la chiave di join includesse osm_value, la riga
## segnaposto della griglia (osm_value = NA) non troverebbe MAI
## corrispondenza con le righe reali (osm_value = "bakery", ecc.), e i
## conteggi di retail_shop - la categoria a volume piu' alto della
## tassonomia - risulterebbero azzerati per errore. Aggregare fino al
## livello model_status (senza scendere a osm_key/osm_value) evita il
## problema e resta comunque sufficiente per non mescolare mai CORE,
## CANDIDATE e RAW_ONLY nella stessa somma: le uniche sottocategorie
## con model_status misto al loro interno (accommodation, tourism_culture,
## leisure) restano cosi' correttamente separate in righe distinte.

conteggio_per_sezione <- poi_classificati %>%
  filter(!is.na(id_sezione), !is.na(macro_category)) %>%
  count(id_sezione, macro_category, subcategory, model_status, name = "n_poi")

griglia_completa <- sezioni %>%
  st_drop_geometry() %>%
  select(id_sezione = SEZ21_ID, superficie_km2) %>%
  tidyr::crossing(
    regole_tassonomia %>% distinct(macro_category, subcategory, model_status)
  )

osm_per_sezione_long <- griglia_completa %>%
  left_join(conteggio_per_sezione, by = c("id_sezione", "macro_category", "subcategory", "model_status")) %>%
  mutate(
    n_poi = coalesce(n_poi, 0L),
    densita_poi_km2 = ifelse(
      is.na(superficie_km2) | superficie_km2 <= 0,
      NA_real_,
      n_poi / superficie_km2
    )
  ) %>%
  arrange(id_sezione, macro_category, subcategory, model_status)

write_csv(osm_per_sezione_long, "data/processed/osm_per_sezione_long.csv", na = "")
message("Salvato: data/processed/osm_per_sezione_long.csv (", nrow(osm_per_sezione_long), " righe sezione x sottocategoria x model_status)")

cat(
  "\nATTENZIONE PER I PROSSIMI SCRIPT DELLA PIPELINE:\n",
  "lo schema di questo file e' cambiato rispetto alla V3: la grana e' ora\n",
  "sezione x macro_category x subcategory x model_status (prima era sezione\n",
  "x macro_category x subcategory soltanto). Il motivo e' evitare di sommare,\n",
  "sotto la stessa etichetta di sottocategoria, tag con model_status diverso\n",
  "(es. hotel CORE insieme ad apartment RAW_ONLY dentro 'accommodation').\n",
  "04_build_master_dataset.R andra' aggiornato per leggere il nuovo schema\n",
  "prima di rieseguire la pipeline completa - non l'ho toccato in questo\n",
  "intervento. Per ottenere il totale storico per sola sottocategoria (come\n",
  "in V3, sommando insieme tutti i model_status): sum(n_poi) raggruppando\n",
  "solo per (id_sezione, macro_category, subcategory) - operazione possibile\n",
  "ma da fare consapevolmente, non piu' il default del file. Per il dettaglio\n",
  "del singolo tag OSM (osm_key/osm_value) entro ciascuna riga, usare invece\n",
  "il dataset a livello di POI (osm_poi_classificati.csv) o il QC\n",
  "osm_qc_model_status.csv, che lo riportano esplicitamente.\n",
  sep = ""
)

message("Estrazione e classificazione funzionale dei POI OSM (V6) completata.")


## ============================================================
## CHANGELOG STORICO (V2, V3) - INVARIATO, riportato per continuita'
## ============================================================
##
## VERSIONE 3 - correzioni puntuali post revisione tassonomia.
## Rispetto alla V2:
##   - il controllo territoriale NON usa piu' una soglia di distanza
##     arbitraria. Il confine del Comune di Palermo viene costruito
##     con st_union() delle sezioni censuarie e usato per filtrare i
##     POI PRIMA del join POI -> sezione (sezione 4bis e sezione 6).
##     st_nearest_feature() resta solo come fallback DOCUMENTATO;
##   - "retail" e' stata sdoppiata in retail_shop e retail_destination;
##   - "competitor_indirect" e' dichiarata esplicitamente
##     NOT_OBSERVABLE_FROM_OSM;
##   - bicycle_parking/bicycle_rental restano dati raw/candidate.
##
## VERSIONE 2 - revisione post audit metodologico tesi.
## Rispetto alla versione originale, la classificazione dei tag OSM
## (prima: classify_tags(), una categoria per elemento, POI senza
## categoria scartati silenziosamente) e' stata sostituita da un
## sistema a regole esplicite (regole_tassonomia + classifica_poi())
## che assegna macro_category + subcategory secondo un ordine di
## priorita' esplicito, non scarta piu' silenziosamente i POI senza
## regola, e segnala i POI con piu' di una regola soddisfatta.
## ============================================================

