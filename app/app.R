# ============================================================
# PALERMO LOCATION INTELLIGENCE · DSS · versione 04
#
# Prototipo di Digital Twin territoriale + Decision Support System
# per la localizzazione di una rete di smart locker a Palermo.
#
# 0. Panoramica   1. Territorio   2. Domanda
# 3. Screening    4. Decisione
#
# Il DSS legge gli output della pipeline (script 01-11) e NON
# ricalcola screening, punteggi MCDA o ranking. Ricalcola solo
# la rete (selezione progressiva con distanza minima), come
# descritto nella tesi (par. 6.8 e A.16).
#
# Novità rispetto alla 03:
# - esagoni disegnati una sola volta, poi cambia solo lo stile
#   (messaggio JavaScript "hexStyle") -> cambio scheda istantaneo;
# - palette della tesi (STAY verde acqua, MOVE lime, VISIT magenta,
#   ACCESS viola, evidenza blu elettrico, contesto e offerta neutri);
# - schermata "Panoramica" per la presentazione;
# - VISIT in "Domanda" = indicatore del modello (pct_visit);
# - percentili coerenti nella scheda del luogo e nel confronto.
#
# Aggiornamento 13/11/2026 (solo interfaccia e testi):
# - demo guidata con pop-up agganciati agli elementi dell'interfaccia;
# - Panoramica come pagina di presentazione di Luoghi (il concept) con il caso studio;
# - pie' di pagina con crediti e pop-up "Fonti e licenze".
# - nome della piattaforma: "Luoghi. Location Intelligence per nuovi servizi" (APP_NOME, APP_SOTTO),
#   payoff "Conoscere i territori. Progettare servizi migliori." (APP_PAYOFF);
# - Decisione: dati di contesto dei nodi in tabella ed esportazione CSV.
# ============================================================


# ============================================================
# 0. PACCHETTI
# ============================================================

library(shiny)
library(bslib)
library(sf)
library(dplyr)
library(leaflet)
library(DT)
library(htmltools)

`%||%` <- function(a, b) if (is.null(a)) b else a


# ============================================================
# 1. DATI
# ============================================================

processed_dir <- file.path("data", "processed")

hex_master <- readRDS(file.path(processed_dir, "hex_location_intelligence_FINAL_palermo.rds"))
hex_candidates <- readRDS(file.path(processed_dir, "hex_decision_candidates_FINAL_palermo.rds"))
visit_poi <- readRDS(file.path(processed_dir, "visit_poi_final_palermo.rds"))
travel_poi <- readRDS(file.path(processed_dir, "travel_interfaces_palermo.rds"))

# Offerta esistente verificata manualmente (64 location)
competitor_raw <- read.csv(
  file.path("data", "raw", "competitors_palermo_verifica_supply_4.csv"),
  stringsAsFactors = FALSE, fileEncoding = "UTF-8"
)
competitor_poi <- competitor_raw %>%
  filter(!is.na(LAT), !is.na(LON)) %>%
  st_as_sf(coords = c("LON", "LAT"), crs = 4326, remove = FALSE)

stopifnot(
  nrow(hex_master) == 2254,
  nrow(hex_candidates) > 0,
  nrow(visit_poi) == 150,
  nrow(travel_poi) == 54,
  nrow(competitor_poi) == 64,
  !anyDuplicated(hex_master$hex_id),
  !anyDuplicated(hex_candidates$hex_id)
)


# ============================================================
# 2. PREPARAZIONE (una sola volta all'avvio)
# ============================================================

hex_ll <- st_transform(hex_master, 4326)
hex_ids <- hex_master$hex_id
md <- st_drop_geometry(hex_master)                 # tabella attributi (veloce)
cd <- st_drop_geometry(hex_candidates)

md$profilo <- gsub("\\s+", "", md$profilo_smv)
md$is_cand <- md$hex_id %in% cd$hex_id
# Conteggi nell'esagono (punti che cadono dentro la cella): solo descrittivi, non entrano nel modello
# (i punti a meno di 25 m dalla griglia, es. i terminal sui moli del porto, vanno all'esagono più vicino)
n_in_hex <- function(pts) {
  pts <- st_transform(pts, st_crs(hex_master)); i <- st_nearest_feature(pts, hex_master)
  d <- as.numeric(st_distance(pts, hex_master[i, ], by_element = TRUE))
  tabulate(i[d <= 25], nbins = nrow(hex_master))
}
md$n_visit_hex  <- n_in_hex(visit_poi)
md$n_travel_hex <- n_in_hex(travel_poi)
md$n_supply_hex <- n_in_hex(competitor_poi)

# Punti rappresentativi (UTM per le distanze, WGS84 per la mappa)
hex_pts_utm <- suppressWarnings(st_point_on_surface(st_geometry(hex_master)))
hex_xy <- st_coordinates(hex_pts_utm)
hex_lonlat <- st_coordinates(st_transform(hex_pts_utm, 4326))
rownames(hex_xy) <- hex_ids
rownames(hex_lonlat) <- hex_ids

visit_xy <- st_coordinates(visit_poi)
travel_xy <- st_coordinates(st_transform(travel_poi, st_crs(hex_master)))
visit_ll <- st_transform(visit_poi, 4326)
travel_ll <- st_transform(travel_poi, 4326)

bb <- st_bbox(st_transform(hex_candidates, 4326))

# Luoghi simbolo con il nome breve con cui sono conosciuti (livello 1 = iconici, livello 2 = noti)
FAMOSI <- rbind(
  data.frame(liv = 1, n = c("Quattro Canti", "Teatro Massimo Vittorio Emanuele", "Politeama", "Cattedrale",
                            "Palazzo Reale o dei Normanni", "Stazione Centrale", "Palermo Centrale", "Vucciria", "Ballaro'", "Capo",
                            "Mondello", "Orto Botanico", "Fontana Pretoria", "Palermo (Siremar)", "Palermo (Liberty Lines)",
                            "Aeroporto Falcone Borsellino", "Parco Piersanti Mattarella (ex Giardino Inglese)", "Villa Giulia"),
             breve = c("Quattro Canti", "Teatro Massimo", "Politeama", "Cattedrale",
                       "Palazzo dei Normanni", "Stazione Centrale", "Stazione Centrale", "Vucciria", "Ballarò", "Mercato del Capo",
                       "Mondello", "Orto Botanico", "Piazza Pretoria", "Porto", "Porto", "Aeroporto", "Giardino Inglese", "Villa Giulia")),
  data.frame(liv = 2, n = c("Chiesa Santa Maria dell'Ammiraglio (detta Martorana)", "Chiesa di San Cataldo", "Porta Nuova",
                            "Palazzo Chiaramonte o Steri", "Galleria Regionale della Sicilia \"Palazzo Abatellis\"",
                            "Museo Archeologico Regionale \"A. Salinas\"",
                            "Spasimo (Chiesa di S. Maria dello Spasimo)", "Chiesa della Santissima Trinità o Magione",
                            "Chiesa di San Domenico", "Palazzo della Zisa", "Foro Italico", "Porta Felice",
                            "Chiesa di San Giovanni degli Eremiti", "Palazzo delle Aquile (o Pretorio)", "Villa Bonanno",
                            "Palazzo Butera", "Teatro Biondo", "Parco della Favorita", "Villa Trabia", "Castello a Mare",
                            "Palermo Notarbartolo", "Chiesa del Gesu' o di Casa Professa", "Teatro Garibaldi", "Via Roma / Rinascente",
                            "Palermo Libertà", "Villa Malfitano", "Giardino della Zisa", "Stand Florio", "Villa Sperlinga"),
             breve = c("Martorana", "San Cataldo", "Porta Nuova", "Steri", "Palazzo Abatellis", "Museo Salinas",
                       "Lo Spasimo", "La Magione", "San Domenico", "Zisa", "Foro Italico", "Porta Felice",
                       "San Giovanni degli Eremiti", "Palazzo delle Aquile", "Villa Bonanno", "Palazzo Butera", "Teatro Biondo",
                       "Parco della Favorita", "Villa Trabia", "Castello a Mare", "Stazione Notarbartolo", "Casa Professa",
                       "Teatro Garibaldi", "Via Roma", "Via Libertà", "Villa Malfitano", "Zisa", "Stand Florio", "Villa Sperlinga"))
)

# Nome leggibile di ogni microarea: prima un luogo iconico entro 450 m, poi un luogo noto
# entro 450 m, infine il punto di riferimento più vicino entro 400 m. Il codice HEX resta l'identificativo.
landmarks <- rbind(data.frame(n = visit_poi$nome, st_coordinates(visit_poi)),
                   data.frame(n = travel_poi$nome_interfaccia, st_coordinates(st_transform(travel_poi, st_crs(hex_master)))))
landmarks$liv <- FAMOSI$liv[match(landmarks$n, FAMOSI$n)]
landmarks$breve <- ifelse(is.na(landmarks$liv), landmarks$n, FAMOSI$breve[match(landmarks$n, FAMOSI$n)])
via_lib <- grepl("^Via Libert", landmarks$n)
landmarks$breve[via_lib] <- "Via Libertà"; landmarks$liv[via_lib] <- 2
hex_nome <- vapply(seq_along(hex_ids), function(i) {
  d <- sqrt((landmarks$X - hex_xy[i, 1])^2 + (landmarks$Y - hex_xy[i, 2])^2)
  for (ok in list(landmarks$liv %in% 1 & d <= 450, landmarks$liv %in% 2 & d <= 450, d <= 400))
    if (any(ok)) return(landmarks$breve[ok][which.min(d[ok])])
  NA_character_
}, "")
names(hex_nome) <- hex_ids
# Nomi fissati a mano dove la regola dà un nome poco riconoscibile (stessi valori nello script 11C)
NOMI_MANUALI <- c(HEX_1453 = "Via Libertà / Via Paternò")
hex_nome[names(NOMI_MANUALI)] <- NOMI_MANUALI
nome_di <- function(id) ifelse(is.na(hex_nome[id]), id, paste0("presso ", hex_nome[id]))


# ============================================================
# 3. PALETTE (identica alle figure della tesi)
# ============================================================

COL_STAY <- "#00C2A8"; COL_MOVE <- "#A3E635"; COL_MOVE_DARK <- "#6A9C0F"
COL_VISIT <- "#FF2D95"; COL_ACCESS <- "#8B5CF6"
COL_EB <- "#1F3BFF"                       # blu elettrico: evidenza
COL_EB_LIGHT <- "#DDE2FF"                 # candidati come contesto
COL_INK <- "#111827"; COL_MUTED <- "#5B6675"; COL_GRID <- "#FFFFFF"

PAL_STAY   <- c("#E6FAF7", "#A7EDE3", "#4FD8C5", "#00C2A8", "#00897A", "#00574E")
PAL_MOVE   <- c("#F4FCE3", "#D9F99D", "#BEF264", "#A3E635", "#6A9C0F", "#3F6212")
PAL_VISIT  <- c("#FFE4F1", "#FFB3D7", "#FF70B5", "#FF2D95", "#C2126E", "#7A0B45")
PAL_ACCESS <- c("#F5F1FE", "#E2D7FC", "#C4AEFA", "#A07CF7", "#7442E0", "#4C1D95")
PAL_CONTEXT <- c("#F6F7F9", "#DDE3EA", "#B4C0CD", "#8496AA", "#56697F", "#2E3D50")
PAL_RANK   <- c("#1F3BFF", "#5B70FF", "#97A5FF", "#C9D1FF")   # rank 1 -> ultimo

DIM <- list(
  STAY   = list(col = COL_STAY,   pal = PAL_STAY,   var = "pct_stay",   high = "stay_high",
                titolo = "STAY", sotto = "Accommodation gap", breve = "Accommodation gap",
                testo = "Tra il check-out e la partenza, o tra l'arrivo e il check-in: chi soggiorna in affitti brevi e case vacanza non sa dove lasciare i propri oggetti.",
                formula = "Posti letto in ricettività autonoma (affitti brevi, case e appartamenti per vacanze) entro 500 m, trasformati in rango percentile sulla città.",
                fonte = "Regione Siciliana · Osservatorio Turistico (strutture ricettive)."),
  MOVE   = list(col = COL_MOVE,   pal = PAL_MOVE,   var = "pct_move",   high = "move_high",
                titolo = "MOVE", sotto = "Travel/Transit gap", breve = "Travel/Transit gap",
                testo = "Tra un mezzo e l'altro (treno, nave, navetta per l'aeroporto, bus interurbano) restano ore di attesa con bagagli e borse.",
                formula = "Distanza dall'interfaccia più vicina per ciascuna delle quattro tipologie, in rango percentile inverso: vale la migliore delle quattro.",
                fonte = "OpenStreetMap; operatori di trasporto (navette per l'aeroporto)."),
  VISIT  = list(col = COL_VISIT,  pal = PAL_VISIT,  var = "pct_visit",  high = "visit_high",
                titolo = "VISIT", sotto = "Urban Activity gap", breve = "Urban Activity gap",
                testo = "Musei, mare, mercati, spettacoli, shopping: luoghi da vivere senza zaini e borse al seguito.",
                formula = "Entro 500 m: 50% intensità (rango massimo tra le sei famiglie di destinazioni) + 50% varietà (famiglie presenti su sei).",
                fonte = "Comune di Palermo (Palermo Welcome); OpenStreetMap."),
  ACCESS = list(col = COL_ACCESS, pal = PAL_ACCESS, var = "pct_access", high = "access_high",
                titolo = "ACCESS", sotto = "Raggiungibilità · condizione abilitante", breve = "Condizione abilitante",
                testo = "Senza trasporto pubblico il luogo non è raggiungibile: è la condizione necessaria perché il bisogno diventi un servizio.",
                formula = "Corse distinte del trasporto pubblico urbano alle fermate entro 500 m, trasformate in rango percentile sulla città.",
                fonte = "AMAT Palermo · orari del trasporto pubblico (GTFS).")
)

PROFILE_COL <- c(
  "STAY+MOVE+VISIT" = COL_EB, "STAY+MOVE" = "#2FBF71", "STAY+VISIT" = "#7A5AC8",
  "MOVE+VISIT" = "#FF9F43", "STAY" = "#8FE9DC", "MOVE" = "#C7F07A", "VISIT" = "#FFA8D2"
)

VISIT_LAB <- c(CULTURA_HERITAGE = "Cultura e patrimonio", SPETTACOLO = "Spettacolo",
               URBAN_LEISURE = "Parchi e spazi verdi", MARE_COSTA = "Mare e costa",
               MERCATI_STORICI = "Mercati storici", RETAIL_DESTINATION = "Destinazioni commerciali")
VISIT_COL <- c(CULTURA_HERITAGE = "#FF2D95", SPETTACOLO = "#A3155E", URBAN_LEISURE = "#FF8CC6",
               MARE_COSTA = "#FFD1E8", MERCATI_STORICI = "#5E0835", RETAIL_DESTINATION = "#FFFFFF")

MOVE_LAB <- c(rail = "Ferrovia", airport_bus = "Navette aeroporto", port = "Porto passeggeri",
              bus_interurbano = "Bus interurbano")
MOVE_COL <- c(rail = "#6A9C0F", airport_bus = "#A3E635", port = "#2F4A0B", bus_interurbano = "#4D7C0F")

SUPPLY_LAB <- c(AUTOMATICO_H24 = "Automatico H24", AUTOMATICO_NON_H24 = "Automatico non H24",
                ASSISTITO = "Assistito", NON_VERIFICABILE = "Non verificabile")
# Offerta esistente: scala arancio (complementare al blu dei nodi, visibile sul satellite)
SUPPLY_COL <- c(AUTOMATICO_H24 = "#FF6A00", AUTOMATICO_NON_H24 = "#FFA31A",
                ASSISTITO = "#FFD166", NON_VERIFICABILE = "#FFF1CC")
SUPPLY_R <- c(AUTOMATICO_H24 = 9, AUTOMATICO_NON_H24 = 7.5, ASSISTITO = 6, NON_VERIFICABILE = 5)


# ============================================================
# 4. FUNZIONI DI SUPPORTO
# ============================================================

fmt <- function(x, d = 0) {
  ifelse(is.na(x), "n.d.",
         formatC(round(x, d), format = "f", digits = d, big.mark = ".", decimal.mark = ","))
}

# Indicatori della domanda (cap. 5-6 della tesi): variabile mostrata sulla mappa e sintesi
DEM_IND <- list(
  STAY = list(var = "posti_letto_autonoma_500m", tit = "Posti letto autonomi entro 500 m",
              nome = "Posti letto in ricettività autonoma entro 500 m dal centro dell'esagono"),
  MOVE = list(var = "dist_travel_nearest_m", tit = "Distanza dall'interfaccia più vicina",
              nome = "Distanza dall'interfaccia di viaggio più vicina, per tipologia: ferrovia, porto, navette per l'aeroporto, bus interurbani"),
  VISIT = list(var = "n_visit_family_500m", tit = "Famiglie di destinazioni entro 500 m",
               nome = "Destinazioni urbane entro 500 m: intensità e varietà (famiglie presenti su sei)"),
  ACCESS = list(var = "corse_distinte_amat_500m", tit = "Corse AMAT entro 500 m",
                nome = "Corse distinte del trasporto pubblico alle fermate entro 500 m (giorno feriale tipo, 16 giugno 2026)")
)

# scala continua 0-1 (percentili) con la palette di una dimensione
COL_ND <- "#F6D7B0"   # dato non disponibile (beige: distinto dalla scala dei valori)

pal01 <- function(cols) colorNumeric(c("#FFFFFF", cols[-1]), domain = c(0, 1), na.color = "#FFFFFF")

# scala a classi per variabili di contesto
pal_bins <- function(x, cols, bins = NULL) {
  if (is.null(bins)) bins <- unique(as.numeric(quantile(x, seq(0, 1, length.out = 7), na.rm = TRUE)))
  if (length(bins) < 3) return(colorNumeric(cols, domain = range(x, na.rm = TRUE), na.color = "#FFFFFF"))
  colorBin(cols, domain = x, bins = bins, na.color = "#FFFFFF")
}

SCENARI <- list(
  balanced      = list(label = "Bilanciato",           pesi = "25 · 25 · 25 · 25", score = "score_balanced",      rank = "rank_balanced"),
  accommodation = list(label = "Accommodation",        pesi = "40 · 20 · 20 · 20", score = "score_accommodation", rank = "rank_accommodation"),
  transit       = list(label = "Transit",              pesi = "20 · 40 · 20 · 20", score = "score_transit",       rank = "rank_transit"),
  visitor       = list(label = "Destinazioni urbane",  pesi = "20 · 20 · 40 · 20", score = "score_visitor",       rank = "rank_visitor")
)
scenario_choices <- setNames(names(SCENARI), vapply(SCENARI, function(s) paste0(s$label, "  (", s$pesi, ")"), ""))

# Scenario di riferimento della tesi
BASE <- list(scenario = "balanced", pool = 150, spacing = 800, nodes = 10)

# Rete: percorre il ranking e tiene un candidato solo se dista almeno
# 'dmin' metri (linea d'aria, punti rappresentativi) dai nodi già scelti.
build_network <- function(ids_ranked, dmin = 800, n = 10) {
  if (!length(ids_ranked)) return(character(0))
  xy <- hex_xy[ids_ranked, , drop = FALSE]
  sel <- integer(0)
  for (i in seq_len(nrow(xy))) {
    if (!length(sel) || all(sqrt((xy[sel, 1] - xy[i, 1])^2 + (xy[sel, 2] - xy[i, 2])^2) >= dmin)) sel <- c(sel, i)
    if (length(sel) >= n) break
  }
  ids_ranked[sel]
}

N_CAND <- nrow(cd)
N_ACC <- sum(md$access_high %in% TRUE)
PCT_CAND <- 100 * N_CAND / nrow(md)

# Copertura indicativa della rete: elementi entro 500 m in linea d'aria da almeno un nodo.
# Posti letto: esagoni il cui punto rappresentativo cade entro 500 m da un nodo.
PL_TOT <- sum(md$posti_letto_autonoma, na.rm = TRUE)
within500 <- function(P, N) {
  if (!nrow(N)) return(rep(FALSE, nrow(P)))
  d <- vapply(seq_len(nrow(N)), function(j) sqrt((P[, 1] - N[j, 1])^2 + (P[, 2] - N[j, 2])^2), numeric(nrow(P)))
  apply(matrix(d, nrow(P)) <= 500, 1, any)
}
coverage <- function(ids) {
  N <- hex_xy[ids, , drop = FALSE]
  h <- within500(hex_xy, N)
  list(pl = 100 * sum(md$posti_letto_autonoma[h], na.rm = TRUE) / PL_TOT,
       visit = sum(within500(visit_xy, N)), move = sum(within500(travel_xy, N)),
       noh24 = sum(cd$n_supply_h24_500m[match(ids, cd$hex_id)] %in% c(0, NA)), n = length(ids))
}
net_of <- function(scen = "balanced", dist = 800) {
  build_network(head(cd[order(cd[[paste0("rank_", scen)]]), ], 150)$hex_id, dist, 10)
}
NET_BASE <- net_of()
COV <- list(base = coverage(NET_BASE), transit = coverage(net_of("transit")),
            visitor = coverage(net_of("visitor")), d500 = coverage(net_of("balanced", 500)))
H24_BASE <- cd$n_supply_h24_500m[match(NET_BASE, cd$hex_id)]
nomi_elenco <- function(x) if (length(x) < 2) x else paste0(paste(x[-length(x)], collapse = ", "), " e ", x[length(x)])
CMP_B <- which(H24_BASE %in% c(0, NA))[1]          # primo nodo senza H24 vicino
# Offerta esistente letta con il modello: microarea, rank, profilo e copertura entro 500 m
sup_xy <- st_coordinates(st_transform(competitor_poi, st_crs(hex_master)))
sup_hex <- hex_ids[vapply(st_intersects(st_transform(competitor_poi, st_crs(hex_master)), hex_master),
                          function(i) if (length(i)) i[1] else NA_integer_, 1L)]
sup_rank <- cd$rank_balanced[match(sup_hex, cd$hex_id)]
cov_pts <- function(N) {
  h <- within500(hex_xy, N)
  list(pl = 100 * sum(md$posti_letto_autonoma[h], na.rm = TRUE) / PL_TOT,
       visit = sum(within500(visit_xy, N)), move = sum(within500(travel_xy, N)),
       mare = sum(within500(visit_xy[visit_poi$macro_famiglia == "MARE_COSTA", , drop = FALSE], N)))
}
is_h24 <- competitor_poi$tipo_supply == "AUTOMATICO_H24"
SUP <- list(
  n = nrow(competitor_poi), n_h24 = sum(is_h24),
  in_cand = sum(!is.na(sup_rank)), in_top20 = sum(sup_rank <= 20, na.rm = TRUE),
  all = cov_pts(sup_xy), h24 = cov_pts(sup_xy[is_h24, , drop = FALSE]),
  rete = cov_pts(hex_xy[NET_BASE, , drop = FALSE]),
  insieme = cov_pts(rbind(hex_xy[NET_BASE, , drop = FALSE], sup_xy[is_h24, , drop = FALSE])),
  n_mare = sum(visit_poi$macro_famiglia == "MARE_COSTA")
)
# Raggiunti sia dagli H24 esistenti sia dalla rete (stessa regola dei 500 m)
entrambi_pts <- function(P) within500(P, sup_xy[is_h24, , drop = FALSE]) & within500(P, hex_xy[NET_BASE, , drop = FALSE])
SUP$entrambi <- list(pl = 100 * sum(md$posti_letto_autonoma[entrambi_pts(hex_xy)], na.rm = TRUE) / PL_TOT,
                     visit = sum(entrambi_pts(visit_xy)), move = sum(entrambi_pts(travel_xy)))
sup_popup <- paste0(
  "<b>", htmlEscape(competitor_poi$location_name), "</b><br>", SUPPLY_LAB[competitor_poi$tipo_supply],
  "<br><span style='color:#5B6675'>",
  ifelse(is.na(sup_rank), "Si trova in una microarea fuori dallo screening",
         paste0("Si trova in una microarea ", sup_rank, "ª su ", N_CAND, " nel ranking Bilanciato")),
  "</span>")

SHARED <- list(transit = length(intersect(net_of("transit"), NET_BASE)),
               visitor = length(intersect(net_of("visitor"), NET_BASE)),
               d500 = length(intersect(net_of("balanced", 500), NET_BASE)))

# Mappe di base senza chiave API (Esri): satellite + nomi di luoghi e strade
ESRI_LABELS <- "https://server.arcgisonline.com/ArcGIS/rest/services/Reference/World_Boundaries_and_Places/MapServer/tile/{z}/{y}/{x}"
ESRI_GRAY_LABELS <- "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Reference/MapServer/tile/{z}/{y}/{x}"

# Legenda dei nodi (marker circolari, non quadrati)
NODE_LEGEND <- HTML(paste0(
  "<div class='node-leg'><b>Nodi della rete</b>",
  "<div><span class='nd' style='background:#1F3BFF;border:2.5px solid #fff'></span>nessun deposito H24 entro 500 m</div>",
  "<div><span class='nd' style='background:#1F3BFF;border:4px solid #FF6A00'></span>deposito H24 entro 500 m</div>",
  "<div><span class='nd' style='width:20px;height:20px;background:rgba(31,59,255,.15);border:1.5px dashed #fff;outline:1px solid #8896aa'></span>raggio di 500 m</div></div>"))

# Stile vuoto (griglia)
STYLE_EMPTY <- list(fill = rep("#FFFFFF", length(hex_ids)), op = rep(0.10, length(hex_ids)))


# ============================================================
# 5. CSS + JAVASCRIPT
# ============================================================

dss_css <- "
:root { --eb:#1F3BFF; --ink:#111827; --muted:#5B6675; --line:#E5E9EF; }
body { background:#FFFFFF; color:var(--ink); }
.navbar { border-bottom:1px solid var(--line); box-shadow:none; position:sticky; top:0; z-index:1030; background:#fff; }
.navbar-brand { font-weight:700; letter-spacing:-.01em; }
.payoff { font-size:15px; font-weight:600; color:var(--ink); margin-bottom:10px; letter-spacing:-.01em; }
.concept .c-payoff { margin-top:4px; font-size:15px; font-weight:600; color:var(--ink); }
.navbar-brand .brand-sub { font-weight:500; color:var(--muted); font-size:13px; margin-left:10px; letter-spacing:0; }
.navbar-brand .dot { display:inline-block; width:10px; height:10px; border-radius:50%; background:var(--eb); margin-right:8px; }
.nav-link { font-weight:500; }
.nav-link.active { color:var(--eb) !important; box-shadow: inset 0 -3px 0 var(--eb); }

/* Panoramica */
.ov { max-width:1180px; margin:0 auto; padding:22px 8px 10px 8px; }
.ov-hero { position:relative; overflow:hidden; border-radius:24px; padding:54px 52px 50px 52px; color:#fff;
  background: radial-gradient(circle at 70% 0%, rgba(31,59,255,.45), transparent 40%),
              radial-gradient(circle at 10% 110%, rgba(0,194,168,.25), transparent 40%),
              linear-gradient(135deg, #040A22 0%, #0A1B55 100%);
  display:grid; grid-template-columns:1.15fr .85fr; gap:24px; align-items:center; }
.ov-hero > * { animation: ovUp .8s ease both; }
.ov-hero > div:nth-child(2) { animation-delay:.2s; }
@keyframes ovUp { from { opacity:0; transform:translateY(16px); } to { opacity:1; transform:none; } }
.ov-brand { display:flex; align-items:baseline; gap:12px; flex-wrap:wrap; }
.ov-brand b { font-size:30px; font-weight:800; letter-spacing:-.03em; }
.ov-brand span { color:#AEB8E6; font-size:15px; font-weight:500; }
.ov-hero h1 { font-size:54px; font-weight:800; letter-spacing:-.035em; line-height:1.03; margin:26px 0 18px 0; }
.ov-hero h1 .g { background:linear-gradient(90deg, #8EA2FF 0%, #5EEAD4 100%); -webkit-background-clip:text; background-clip:text; color:transparent; }
.ov-hero p.lead { color:#C9D1F2; font-size:19px; max-width:560px; margin:0; }
.ov-hero .chips { display:flex; gap:8px; flex-wrap:wrap; margin-top:22px; }
.ov-hero .chips span { border:1px solid rgba(255,255,255,.22); border-radius:20px; padding:5px 13px; font-size:13px; color:#E3E8FA; background:rgba(255,255,255,.05); }
.ov-hero .cta { margin-top:28px; }
.ov-hero .btn-eb { background:#fff; color:#0A1B55; font-size:16px; padding:12px 24px; box-shadow:0 8px 30px rgba(31,59,255,.45); }
.ov-hero .btn-eb:hover { background:#EEF1FF; color:#0A1B55; }
.ov-hero .btn-line { background:transparent; color:#fff; border:1px solid rgba(255,255,255,.35); font-weight:600; padding:12px 22px; border-radius:10px; }
.ov-hero .btn-line:hover { background:rgba(255,255,255,.08); color:#fff; }
.ov-svg { width:100%; height:auto; }
.ov-svg .hx { animation: hxIn .6s ease both; }
@keyframes hxIn { from { opacity:0; } to { opacity:1; } }
.ov-svg .lk { stroke:#FFFFFF; stroke-opacity:.75; stroke-width:2; stroke-dasharray:6 6; animation: dash 1.2s linear infinite; }
@keyframes dash { to { stroke-dashoffset:-12; } }
.ov-svg .pl { fill:#8EA2FF; fill-opacity:.55; transform-box:fill-box; transform-origin:center; animation: pulse 2.4s ease-out infinite; }
@keyframes pulse { 0% { transform:scale(.6); opacity:.9; } 100% { transform:scale(3.2); opacity:0; } }
.ov h3 { font-size:14px; font-weight:800; letter-spacing:.08em; text-transform:uppercase; color:var(--eb); margin:46px 0 14px 0; }
.ov .ov-problem { font-size:22px; font-weight:600; letter-spacing:-.01em; max-width:900px; border-left:4px solid var(--eb); padding:4px 0 4px 20px; line-height:1.4; }
.ov .ov-problem span { color:var(--muted); font-weight:500; }
.ov-steps { display:grid; grid-template-columns:repeat(4, 1fr); gap:14px; }
.ov-step { background:#F7F8FA; border-radius:16px; padding:20px; position:relative; transition: transform .2s ease, box-shadow .2s ease; }
.ov-step:hover { transform:translateY(-3px); box-shadow:0 10px 28px rgba(17,24,39,.08); }
.ov-step .n { width:38px; height:38px; border-radius:50%; background:var(--eb); color:#fff; font-weight:800; display:flex; align-items:center; justify-content:center; font-size:17px; }
.ov-step .t { font-weight:800; font-size:18px; margin-top:14px; }
.ov-step .d { color:var(--muted); font-size:14.5px; margin-top:6px; }
.ov-step a { display:inline-block; margin-top:10px; font-weight:700; font-size:14px; color:var(--eb); text-decoration:none; }
.ov-case { margin-top:46px; border-radius:22px; padding:34px 36px; background:#EEF1FF; }
.ov-case .k { font-size:13px; font-weight:800; letter-spacing:.08em; text-transform:uppercase; color:var(--eb); }
.ov-case h2 { font-size:32px; font-weight:800; letter-spacing:-.02em; margin:8px 0 20px 0; }
.ov-case .grid4 { display:grid; grid-template-columns:repeat(4, 1fr); gap:14px; }
.ov-case .it { background:#fff; border-radius:14px; padding:18px; }
.ov-case .it .lab { font-size:12px; font-weight:800; letter-spacing:.06em; text-transform:uppercase; color:var(--muted); }
.ov-case .it .v { font-size:17px; font-weight:700; margin-top:8px; line-height:1.35; }
.ov-case .go { margin-top:24px; display:flex; gap:16px; align-items:center; flex-wrap:wrap; }
.ov-case .go .btn-eb { font-size:17px; padding:14px 28px; box-shadow:0 8px 24px rgba(31,59,255,.35); }
.ov-datab { background:#F7F8FA; }
.ov-datab .fonti-tab { background:#fff; border-radius:14px; overflow:hidden; font-size:14px; }
.ov-datab .fonti-tab th, .ov-datab .fonti-tab td { padding:9px 14px; }
.ov-two { display:grid; grid-template-columns:1fr 1fr; gap:34px; }
.ov ul.c-list { padding-left:0; list-style:none; }
.ov ul.c-list li { padding:10px 0; border-bottom:1px solid var(--line); font-size:16px; }
.hero { padding:42px 8px 10px 8px; max-width:1180px; margin:0 auto; }
.hero .kicker { color:var(--eb); font-weight:700; letter-spacing:.08em; text-transform:uppercase; font-size:13px; }
.hero h1 { font-size:46px; font-weight:800; letter-spacing:-.02em; line-height:1.08; margin:10px 0 14px 0; }
.hero p.lead { color:var(--muted); font-size:19px; max-width:820px; }
.funnel { display:grid; grid-template-columns:repeat(4, 1fr); gap:18px; margin:34px 0 10px 0; }
.funnel .step { border-top:4px solid #D7DCE3; padding:16px 4px 6px 4px; }
.funnel .step.last { border-top-color:var(--eb); }
.funnel .num { font-size:54px; font-weight:800; letter-spacing:-.03em; line-height:1; }
.funnel .step.last .num { color:var(--eb); }
.funnel .lab { font-weight:600; margin-top:8px; }
.funnel .sub { color:var(--muted); font-size:14px; margin-top:4px; }
.dims { display:grid; grid-template-columns:repeat(4, 1fr); gap:14px; margin:12px 0 8px 0; }
.dims-sub { color:var(--muted); font-size:16px; margin-top:4px; }
.dim { border-radius:14px; padding:16px 18px; background:#F7F8FA; }
.dim .tag { display:inline-block; font-weight:800; font-size:13px; letter-spacing:.06em; padding:3px 10px; border-radius:20px; color:#fff; }
.dim .t { font-weight:700; margin-top:10px; }
.dim .d { color:var(--muted); font-size:14px; margin-top:4px; }
.sint-list li { margin-bottom:8px; font-size:16px; }
.sint-tab { font-size:14px; margin-top:6px; max-width:620px; }
.sint-tab th { color:var(--muted); font-weight:600; }
.sint-tab tr.tot td { font-weight:800; color:var(--eb); }
.sint-tab tr.sub-row td { color:var(--muted); font-style:italic; font-size:13px; border-top:none; }
.cta { margin-top:26px; display:flex; gap:12px; flex-wrap:wrap; }
.btn-eb { background:var(--eb); color:#fff; border:none; font-weight:600; padding:10px 20px; border-radius:10px; }
.btn-eb:hover { background:#1630D6; color:#fff; }
.btn-ghost { background:#fff; color:var(--ink); border:1px solid var(--line); font-weight:600; padding:10px 20px; border-radius:10px; }

/* Pannelli */
.panel-title { font-size:20px; font-weight:800; letter-spacing:-.01em; margin-bottom:2px; }
.panel-sub { color:var(--muted); font-size:13.5px; margin-bottom:10px; }
.kpi { font-size:34px; font-weight:800; letter-spacing:-.02em; line-height:1.05; }
.kpi.eb { color:var(--eb); }
.kpi-lab { color:var(--muted); font-size:13px; }
.note { color:var(--muted); font-size:12.5px; }
.crediti { margin-top:30px; padding-top:14px; border-top:1px solid var(--line); }
.crediti .cr-nome { font-weight:800; font-size:15px; color:var(--ink); }
.crediti .cr-sub { color:var(--muted); font-size:13px; margin-top:2px; }
.chip { display:inline-block; font-size:12px; font-weight:700; padding:2px 9px; border-radius:20px; color:#fff; margin-right:4px; }
.chip.off { background:#E5E9EF !important; color:#8A94A3; }
.bslib-sidebar-layout > .sidebar { background:#FAFBFC; border-right:1px solid var(--line); }
.map-wrap { height: calc(100vh - 92px); min-height:520px; border-radius:14px; overflow:hidden; border:1px solid var(--line); }
.map-wrap { position:sticky; top:64px; align-self:flex-start; }
.bslib-sidebar-layout > .main { overflow:visible !important; }
.map-wrap-dec { height: 64vh; min-height:480px; border-radius:14px; overflow:hidden; border:1px solid var(--line); }
.kpi-row { display:grid; grid-template-columns:repeat(4, 1fr); gap:12px; margin:10px 0 14px 0; }
.kpi-row.five { grid-template-columns:repeat(5, 1fr); }
.scen-line { margin-top:4px; font-size:15px; }
.kpi-card { border:1px solid var(--line); border-radius:12px; padding:12px 14px; }
.tile { border-radius:12px; padding:12px 14px; background:#F7F8FA; height:100%; }
.tile .v { font-size:28px; font-weight:800; }
.bar { height:6px; border-radius:6px; background:#E5E9EF; margin-top:6px; overflow:hidden; }
.bar > span { display:block; height:100%; border-radius:6px; }
.leaflet-container { background:#F4F6F8; font-family:inherit; }
.leaflet-popup-content { font-size:13px; line-height:1.45; }
.legend { font-size:12px !important; line-height:1.5; }
.leaflet-control-layers-expanded { font-size:12px; padding:6px 10px; border-radius:8px; }
.node-leg { background:#fff; padding:8px 10px; border-radius:6px; font-size:12px; line-height:1.9; box-shadow:0 1px 5px rgba(0,0,0,.25); }
.node-leg .nd { display:inline-block; width:16px; height:16px; border-radius:50%; vertical-align:middle; margin-right:7px; box-sizing:border-box; }
.legend i { border-radius:50%; border:1px solid rgba(0,0,0,.35); }
.nodo-label { font-weight:800 !important; color:#fff !important; font-size:12px !important; }
.hex-pop b.h { font-size:14px; }
table.dataTable td { font-variant-numeric: tabular-nums; }
/* Percorso guidato */
.tour-bar { position:fixed; left:50%; bottom:18px; transform:translateX(-50%); z-index:2000; width:min(880px, 94vw);
  background:#0B1530; color:#fff; border-radius:16px; padding:14px 18px; display:none; gap:16px; align-items:center;
  box-shadow:0 12px 36px rgba(11,21,48,.35); }
body.tour-on .tour-bar { display:flex; }
body.tour-on:not(.tour-float) .map-wrap { height: calc(100vh - 210px); }
body.tour-on:not(.tour-float) { padding-bottom:130px; }
body.tour-on:not(.tour-float) .map-wrap-dec { height: calc(100vh - 330px); min-height:380px; }
body.tour-float .map-wrap { height: calc(100vh - 120px); }
body.tour-float .map-wrap-dec { height: calc(100vh - 260px); min-height:400px; }
#tour_full { display:none; }
body.tour-fullon #tour_full { display:flex; position:fixed; inset:0; z-index:1995; align-items:center; justify-content:center; padding:24px 40px 130px 40px; overflow:auto;
  background:radial-gradient(1200px 600px at 80% 0%, #2A3CFF 0%, rgba(42,60,255,0) 60%), linear-gradient(160deg, #0B1530 0%, #111C46 100%); color:#fff; animation: tfIn .45s ease; }
@keyframes tfIn { from { opacity:0; transform:scale(.985); } to { opacity:1; transform:none; } }
#tour_full .tf-in { max-width:1050px; width:100%; }
#tour_full .tf-k { font-size:14px; font-weight:800; letter-spacing:.1em; text-transform:uppercase; color:#8FA0FF; }
#tour_full h2 { font-size:clamp(26px, 5vh, 44px); font-weight:800; letter-spacing:-.02em; line-height:1.1; margin:8px 0 12px 0; }
#tour_full .tf-lead { margin:0; font-size:clamp(15px, 2.3vh, 19px); color:#D9DEF5; max-width:900px; }
#tour_full .tf-dims { display:grid; grid-template-columns:repeat(3, 1fr); gap:14px; margin-top:14px; }
#tour_full .tf-d { background:rgba(255,255,255,.07); border-radius:16px; padding:14px 16px; }
#tour_full .tf-d b { font-size:26px; font-weight:900; display:block; }
#tour_full .tf-d span { font-size:13px; font-weight:700; letter-spacing:.05em; text-transform:uppercase; color:#C9D0EE; }
#tour_full .tf-d p { font-size:clamp(13px, 1.95vh, 15.5px); color:#E3E8FA; margin:8px 0 0 0; line-height:1.38; }
#tour_full .tf-acc { margin-top:12px; background:rgba(255,255,255,.07); border-radius:14px; padding:14px 18px; font-size:16px; color:#E3E8FA; }
#tour_full .tf-acc b { font-size:18px; font-weight:900; }
#tour_full .tf-foot { margin-top:14px; font-size:clamp(14px, 2.1vh, 17px); color:#AEB8E6; }
#tour_full .tf-fun { display:flex; align-items:stretch; gap:14px; margin-top:24px; }
#tour_full .tf-fun > div { flex:1; background:rgba(255,255,255,.07); border-radius:16px; padding:20px; font-size:16px; color:#D9DEF5; }
#tour_full .tf-fun > div.last { background:#1F3BFF; color:#fff; }
#tour_full .tf-fun span { display:block; font-size:52px; font-weight:900; color:#fff; line-height:1; margin-bottom:6px; }
#tour_full .tf-fun small { font-size:13.5px; opacity:.85; }
#tour_full .tf-fun i { align-self:center; font-style:normal; font-size:34px; color:#8FA0FF; }
body.tour-fullon .tour-bar { z-index:2001; }
#tour_full .tf-ind { margin-top:10px; padding-top:8px; border-top:1px solid rgba(255,255,255,.14); font-size:14.5px; color:#fff; font-weight:600; }
#tour_full .tf-ind em, #tour_full .tf-ind2 em { display:block; font-style:normal; font-size:11.5px; font-weight:800; letter-spacing:.08em; text-transform:uppercase; color:#8FA0FF; margin-bottom:3px; }
#tour_full .tf-ind2 { display:block; margin-top:8px; font-weight:600; color:#fff; }
#tour_full .tf-rule { display:flex; flex-wrap:wrap; align-items:center; gap:12px; margin-top:26px; font-size:22px; font-weight:800; }
#tour_full .tf-rule .c { padding:12px 18px; border-radius:12px; color:#fff; }
#tour_full .tf-rule .op { color:#8FA0FF; font-size:20px; }
#tour_full .tf-rule .par { color:#8FA0FF; font-size:40px; font-weight:300; }
#tour_full .tf-two { display:grid; grid-template-columns:1fr 1fr; gap:18px; margin-top:22px; }
#tour_full .tf-two > div { background:rgba(255,255,255,.07); border-radius:16px; padding:20px; }
#tour_full .tf-two p { font-size:15.5px; color:#D9DEF5; margin:12px 0 0 0; }
#tour_full .tf-n { font-size:13px; font-weight:800; letter-spacing:.08em; text-transform:uppercase; color:#8FA0FF; }
#tour_full .tf-eq { margin-top:10px; font-size:19px; font-weight:700; color:#fff; background:rgba(31,59,255,.35); border-radius:10px; padding:12px 14px; line-height:1.4; }
/* Demo guidata: pop-up agganciato all'elemento */
body.tour-float .tour-bar { bottom:auto; transform:none; flex-wrap:wrap; gap:10px; padding:14px 16px;
  transition: left .25s ease, top .25s ease; }
body.tour-float .tour-bar > div { flex: 1 1 100% !important; order:-1; }
body.tour-float .tour-dots span { width:9px; }
.tour-hl { outline:3px solid #1F3BFF !important; outline-offset:4px; border-radius:10px;
  box-shadow:0 0 0 8px rgba(31,59,255,.18) !important; animation: tourPulse 1.6s ease-in-out infinite; }
/* Pop-up leggeri (Panoramica): bianchi, compatti, nell'angolo in basso a destra */
body.tour-light .tour-bar { background:rgba(255,255,255,.97); color:var(--ink); border:1px solid var(--line); box-shadow:0 -4px 24px rgba(17,24,39,.12); padding:10px 16px; bottom:10px; width:min(980px, 96vw); }
body.tour-light .tour-bar .tb-title { font-size:16px; }
body.tour-light .tour-bar .tb-text { font-size:13.5px; }
body.tour-light { padding-bottom:140px !important; }
body.tour-light .tour-bar .ghost { background:#F3F4F6; color:var(--ink); border-color:var(--line); }
body.tour-light .tour-bar .tb-step { color:var(--eb); }
body.tour-light .tour-bar .tb-title { color:var(--ink); }
body.tour-light .tour-bar .tb-text { color:#374151; }
body.tour-light .tour-dots span { background:#D7DCE3; }
body.tour-light .tour-dots span.on { background:var(--eb); }
body.tour-light .tour-hl { outline:2px solid rgba(31,59,255,.55) !important; outline-offset:6px; box-shadow:none !important; animation:none; }
@keyframes tourPulse { 0%,100% { box-shadow:0 0 0 6px rgba(31,59,255,.10); } 50% { box-shadow:0 0 0 12px rgba(31,59,255,.28); } }
/* Scheda Il concept */
.concept { max-width:1120px; margin:0 auto; padding:34px 8px 10px 8px; }
.concept .c-badge { display:inline-block; font-size:12px; font-weight:700; letter-spacing:.06em; text-transform:uppercase;
  color:#5B6675; border:1px solid var(--line); border-radius:20px; padding:4px 12px; }
.concept .c-brand { margin-top:22px; font-size:15px; color:var(--muted); }
.concept .c-brand b { color:var(--eb); font-size:24px; font-weight:800; letter-spacing:-.02em; margin-right:8px; }
.concept h1 { font-size:50px; font-weight:800; letter-spacing:-.03em; line-height:1.05; margin:14px 0 14px 0; max-width:900px; }
.concept p.lead { color:var(--muted); font-size:20px; max-width:820px; }
.concept h3 { font-size:14px; font-weight:800; letter-spacing:.08em; text-transform:uppercase; color:var(--eb); margin:44px 0 14px 0; }
.concept .c-problem { font-size:19px; max-width:860px; border-left:4px solid var(--eb); padding:4px 0 4px 18px; }
.concept .c-grid { display:grid; grid-template-columns:repeat(4, 1fr); gap:14px; }
.concept .c-grid.three { grid-template-columns:repeat(3, 1fr); }
.concept .c-card { background:#F7F8FA; border-radius:14px; padding:18px; height:100%; }
.concept .c-card .n { font-size:30px; font-weight:800; color:var(--eb); line-height:1; }
.concept .c-card .t { font-weight:800; font-size:17px; margin-top:10px; }
.concept .c-card .d { color:var(--muted); font-size:14.5px; margin-top:6px; }
.concept .c-card a { display:inline-block; margin-top:10px; font-weight:700; font-size:14px; color:var(--eb); text-decoration:none; }
.concept ul.c-list { padding-left:0; list-style:none; }
.concept ul.c-list li { padding:9px 0; border-bottom:1px solid var(--line); font-size:16px; }
.concept ul.c-list li b { color:var(--ink); }
.concept .c-proof { background:#0B1530; color:#fff; border-radius:16px; padding:26px 28px; display:flex; gap:28px; align-items:center; }
.concept .c-proof .big { font-size:64px; font-weight:800; letter-spacing:-.03em; color:#8EA2FF; line-height:1; white-space:nowrap; }
.concept .c-proof .txt { font-size:17px; color:#E3E8F7; }
.concept .c-proof .txt .note { color:#AEB8D6; display:block; margin-top:8px; font-size:13px; }
.concept .c-cta { margin-top:40px; padding:30px; border-radius:16px; background:#EEF1FF; display:flex; gap:14px; flex-wrap:wrap; align-items:center; }
.concept .c-cta .q { flex:1 1 320px; font-size:22px; font-weight:800; letter-spacing:-.01em; }
/* Pie' di pagina */
.site-foot { border-top:1px solid var(--line); margin-top:28px; padding:12px 16px 16px 16px; color:var(--muted); font-size:12px; line-height:1.5; text-align:center; }
.site-foot a { color:var(--muted); text-decoration:underline; text-underline-offset:2px; cursor:pointer; }
.site-foot a:hover { color:var(--eb); }
.fonti-list li { margin-bottom:6px; }
.tv-grp { margin-bottom:9px; }
.tv-gh { font-size:11.5px; font-weight:700; color:#111827; text-transform:uppercase; letter-spacing:.03em; margin-bottom:4px; }
.tv-src { display:block; font-weight:400; text-transform:none; letter-spacing:0; color:#5B6675; font-size:11px; }
.tv-row { display:flex; flex-wrap:wrap; gap:5px; }
.tv-btn { border:1px solid #D5DAE1; background:#fff; border-radius:999px; padding:3px 10px; font-size:12px; color:#111827; cursor:pointer; line-height:1.5; }
.tv-btn:hover { border-color:#1F3BFF; color:#1F3BFF; }
.tv-btn.on { background:#1F3BFF; border-color:#1F3BFF; color:#fff; }
.tv-fonti { display:inline-block; margin-top:4px; font-size:12px; font-weight:600; }
.fonti-tab { width:100%; font-size:13px; border-collapse:collapse; }
.fonti-tab th { text-align:left; border-bottom:2px solid #111827; padding:6px 8px; font-size:12px; text-transform:uppercase; letter-spacing:.03em; }
.fonti-tab td { border-bottom:1px solid #E5E7EB; padding:6px 8px; vertical-align:top; }
.fonti-tab td:last-child { white-space:nowrap; font-weight:600; }
.ter-stats table { width:100%; margin-top:6px; }
.ter-stats td { padding:3px 0; vertical-align:top; }
.ter-stats td:last-child { text-align:right; padding-left:10px; white-space:nowrap; }
.dem-big .lab { font-size:11px; font-weight:800; letter-spacing:.07em; text-transform:uppercase; color:#5B6675; }
.dem-big .ind { font-size:13.5px; font-weight:600; color:#111827; margin:2px 0 10px 0; }
.dem-big .two { display:grid; grid-template-columns:1.3fr 1fr; gap:10px; border-top:1px solid #E5E7EB; padding-top:10px; }
.dem-big .big { font-size:20px; font-weight:900; line-height:1.15; margin-top:2px; }
.proof-card { display:flex; gap:16px; align-items:center; margin-top:16px; background:#EEF1FF; border-radius:14px; padding:14px 18px; font-size:14px; color:#374151; }
.proof-card .num { font-size:34px; font-weight:900; color:#1F3BFF; white-space:nowrap; }
.sint-forwho { margin-top:30px; padding-top:22px; border-top:1px solid #E5E7EB; }
.dim-box { margin-top:10px; padding:10px 12px; background:#F7F8FA; border-radius:10px; font-size:12.5px; color:#374151; line-height:1.45; }
.scr-funnel { margin:4px 0 10px 0; }
.scr-funnel .fs { display:flex; gap:10px; align-items:baseline; padding:6px 10px; border-radius:8px; background:#F3F4F6; margin-bottom:4px; font-size:12.5px; }
.scr-funnel .fs .n { font-weight:800; font-size:17px; min-width:52px; }
.scr-funnel .fs.acc { background:#F0EBFE; margin-left:10px; }
.scr-funnel .fs.cand { background:#E7EAFF; margin-left:20px; }
.scr-funnel .fs.cand .n { color:var(--eb); }
.prof-row { display:flex; align-items:center; gap:8px; font-size:12.5px; margin:3px 0; }
.prof-row .lab { width:122px; flex:none; }
.prof-row .bar { height:9px; border-radius:5px; flex:none; }
.prof-row .n { font-weight:700; }
.tour-bar .tb-step { font-size:12px; font-weight:700; letter-spacing:.08em; color:#8EA2FF; text-transform:uppercase; }
.tour-bar .tb-title { font-size:19px; font-weight:800; letter-spacing:-.01em; line-height:1.2; }
.tour-bar .tb-text { font-size:14px; color:#C8D1E8; margin-top:2px; }
.tour-bar .btn { background:#1F3BFF; color:#fff; border:none; border-radius:10px; font-weight:700; min-width:46px; }
.tour-bar .btn.ghost { background:transparent; border:1px solid #33416B; color:#C8D1E8; }
.tour-dots { display:flex; gap:4px; margin-top:8px; }
.tour-dots span { width:18px; height:4px; border-radius:3px; background:#33416B; }
.tour-dots span.on { background:#1F3BFF; }
.btn-tour { background:#1F3BFF !important; color:#fff !important; border-radius:9px; padding:6px 14px !important; font-weight:700; }
/* ---------- Mobile ---------- */
@media (max-width: 700px) {
  .hero { padding:18px 4px 8px 4px; }
  .hero h1 { font-size:27px !important; }
  .hero p.lead { font-size:15.5px; }
  .funnel { gap:12px; margin-top:20px; }
  .funnel .num { font-size:38px; }
  .dims { grid-template-columns:1fr !important; }
  .cta .btn { width:100%; }
  .kpi-row, .kpi-row.five { grid-template-columns:repeat(2, 1fr) !important; gap:8px; }
  .kpi { font-size:24px; }
  .kpi-card { padding:8px 10px; }
  .scen-line { font-size:13px; }
  .map-wrap { height:60vh; min-height:340px; position:static; }
  .map-wrap-dec { height:58vh; min-height:340px; }
  body.tour-on .map-wrap, body.tour-on .map-wrap-dec { height:52vh; }
  body.tour-on { padding-bottom:150px; }
  .tour-bar { bottom:6px; width:97vw; padding:9px 9px; gap:7px; border-radius:12px; }
  .tour-bar .tb-title { font-size:15px; }
  .tour-bar .tb-text { font-size:12.5px; }
  .tour-bar .tb-step { font-size:10.5px; }
  .tour-bar .btn { min-width:34px; padding:6px 8px; }
  .tour-dots span { width:9px; }
  .leaflet-control-layers-expanded { font-size:10.5px; padding:3px 6px; }
  .legend { font-size:10.5px !important; }
  .node-leg { font-size:10.5px; line-height:1.6; }
  .sint-tab { font-size:12.5px; }
  .navbar-brand { font-size:16px; }
  .navbar-brand .brand-sub { display:none; }
  .concept h1 { font-size:30px; }
  .ov-hero { grid-template-columns:1fr; padding:34px 24px; }
  .ov-hero h1 { font-size:34px; }
  .ov-svg { display:none; }
  .ov-steps, .ov-case .grid4, .ov-two { grid-template-columns:1fr; }
  .concept .c-grid, .concept .c-grid.three { grid-template-columns:1fr; }
  .concept .c-proof { flex-direction:column; align-items:flex-start; }
}
@media (max-width: 900px) {
  .funnel, .dims, .kpi-row { grid-template-columns:repeat(2, 1fr); }
  .hero h1 { font-size:32px; }
}
"

dss_js <- paste0("
(function(){
  var DSS_B = [[", bb[['ymin']], ",", bb[['xmin']], "],[", bb[['ymax']], ",", bb[['xmax']], "]];
  function withMap(id, fn, tries){
    tries = tries || 0;
    var w = window.HTMLWidgets ? HTMLWidgets.find('#' + id) : null;
    var m = w && w.getMap ? w.getMap() : null;
    if (m && m.layerManager) { fn(m); }
    else if (tries < 60) { setTimeout(function(){ withMap(id, fn, tries + 1); }, 200); }
  }
  // Cambia solo lo stile degli esagoni gia' disegnati (veloce)
  var LAST = {};
  function applyStyle(msg){
    withMap(msg.map, function(m){
      var lm = m.layerManager;
      for (var i = 0; i < msg.ids.length; i++) {
        var l = lm.getLayer('shape', msg.ids[i]);
        if (!l) continue;
        var st = { fillColor: msg.fill[i], fillOpacity: msg.op[i] };
        if (msg.stroke) { st.color = msg.stroke[i]; }
        if (msg.weight) { st.weight = msg.weight[i]; }
        if (msg.sop !== undefined) { st.opacity = msg.sop; }
        l.setStyle(st);
      }
    });
  }
  Shiny.addCustomMessageHandler('hexStyle', function(msg){ LAST[msg.map] = msg; applyStyle(msg); });
  Shiny.addCustomMessageHandler('flyTo', function(msg){
    setTimeout(function(){ withMap(msg.map, function(m){ m.invalidateSize(); m.flyTo([msg.lat, msg.lng], msg.zoom || 15, { duration: 1.4 }); }); }, msg.delay || 350);
  });
  Shiny.addCustomMessageHandler('scrollToEl', function(msg){
    setTimeout(function(){
      var el = msg.sel ? document.querySelector(msg.sel) : null;
      if (el) { var y = el.getBoundingClientRect().top + window.pageYOffset - 70; window.scrollTo({ top: y, behavior: 'smooth' }); }
      else window.scrollTo({ top: 0, behavior: 'smooth' });
    }, msg.delay || 300);
  });
  Shiny.addCustomMessageHandler('fitCity', function(msg){
    setTimeout(function(){ withMap(msg.map, function(m){ m.invalidateSize(); var on = document.body.classList.contains('tour-on'), wide = window.innerWidth >= 700; var pb = (on && !wide) ? [0, 170] : ((on && wide) ? [190, 20] : [0, 0]); var tl = (on && wide) ? [Math.min(450, window.innerWidth * 0.3), 10] : [0, 10]; m.flyToBounds([[msg.s, msg.w],[msg.n, msg.e]], { duration: 1.0, paddingTopLeft: tl, paddingBottomRight: pb }); }); }, 350);
  });
  // Percorso guidato: frecce, PagGiù/PagSu (anche dal telecomando per slide)
  document.addEventListener('keydown', function(e){
    var el = e.target || {}, t = el.tagName || '', ty = (el.type || '').toLowerCase();
    var typing = t === 'TEXTAREA' || (t === 'INPUT' && /text|search|number/.test(ty)) || el.isContentEditable;
    if (typing) return;
    if (!document.body.classList.contains('tour-on')) return;
    if (e.key === 'ArrowRight' || e.key === 'PageDown') { Shiny.setInputValue('tour_key', 'next', {priority: 'event'}); e.preventDefault(); e.stopPropagation(); }
    if (e.key === 'ArrowLeft'  || e.key === 'PageUp')   { Shiny.setInputValue('tour_key', 'prev', {priority: 'event'}); e.preventDefault(); e.stopPropagation(); }
    if (e.key === 'Escape') { Shiny.setInputValue('tour_key', 'stop', {priority: 'event'}); }
  }, true);
  Shiny.addCustomMessageHandler('tourOn', function(on){
    document.body.classList.toggle('tour-on', !!on);
    if (!on) { TOUR_SEL = null; TOUR_LIGHT = false; document.body.classList.remove('tour-light'); placeTour(false); }
    if (document.activeElement && document.activeElement !== document.body) document.activeElement.blur();
  });
  // Demo guidata: il riquadro diventa un pop-up accanto all'elemento evidenziato
  var TOUR_SEL = null, HL = null;
  function visibleEl(sel){
    var els = document.querySelectorAll(sel);
    for (var i = 0; i < els.length; i++) {
      var e = els[i];
      if (e.offsetWidth === 0 && getComputedStyle(e).display === 'contents') e = e.parentElement;   // uiOutput
      var c = e.closest('.shiny-input-container');
      if (c && c !== e && c.offsetWidth > 0) return c;          // controlli: evidenzia tutto il controllo
      if (e.offsetWidth > 0 && e.offsetHeight > 0) return e;
    }
    return null;
  }
  var TOUR_LIGHT = false;
  function placeTour(scroll){
    var bar = document.querySelector('.tour-bar'); if (!bar) return;
    document.body.classList.toggle('tour-light', !!(TOUR_LIGHT && TOUR_SEL));
    if (HL) { HL.classList.remove('tour-hl'); HL = null; }
    var el = (TOUR_SEL && document.body.classList.contains('tour-on')) ? visibleEl(TOUR_SEL) : null;
    if (!el || window.innerWidth < 700) {
      document.body.classList.remove('tour-float'); bar.style.left = ''; bar.style.top = ''; bar.style.width = ''; return;
    }
    el.classList.add('tour-hl'); HL = el;
    var vw = window.innerWidth, vh = window.innerHeight, m = 14, W = Math.min(410, vw * 0.28 + 20, vw - 24);
    if (TOUR_LIGHT) {
      // Panoramica: la sezione sale in alto, il pop-up e' una barra bassa in fondo allo schermo e non copre il contenuto
      if (scroll) { var yy = el.getBoundingClientRect().top + window.pageYOffset - 70; window.scrollTo({ top: Math.max(0, yy), behavior: 'smooth' }); }
      document.body.classList.remove('tour-float'); bar.style.left = ''; bar.style.top = ''; bar.style.width = '';
      return;
    }
    if (scroll) {
      var r0 = el.getBoundingClientRect();
      if (r0.top < 64 || r0.top > vh - 120) {
        var y = r0.top + window.pageYOffset - 90; window.scrollTo({ top: Math.max(0, y), behavior: 'smooth' });
        setTimeout(function(){ placeTour(false); }, 450); return;
      }
    }
    document.body.classList.add('tour-float');
    bar.style.width = W + 'px';
    var h = bar.offsetHeight || 170, r = el.getBoundingClientRect(), x, y;
    var big = r.width > vw * 0.45 && r.height > vh * 0.35;
    if (big) { x = r.left + 12; y = Math.max(r.top, 64) + 12; }                  // dentro la mappa, in alto a sinistra (la mappa si sposta a destra)
    else if (vw - r.right > W + 2 * m) { x = r.right + m; y = r.top; }          // a destra
    else if (r.left > W + 2 * m) { x = r.left - W - m; y = r.top; }             // a sinistra
    else if (vh - r.bottom > h + 2 * m) { x = r.left; y = r.bottom + m; }       // sotto
    else { x = r.left; y = r.top - h - m; }                                      // sopra
    x = Math.max(12, Math.min(x, vw - W - 12)); y = Math.max(64, Math.min(y, vh - h - 12));
    bar.style.left = x + 'px'; bar.style.top = y + 'px';
  }
  Shiny.addCustomMessageHandler('tourFull', function(msg){
    var o = document.getElementById('tour_full');
    if (!o) { o = document.createElement('div'); o.id = 'tour_full'; document.body.appendChild(o); }
    if (!msg || !msg.on) { document.body.classList.remove('tour-fullon'); return; }
    o.innerHTML = '<div class=\"tf-in\"><div class=\"tf-k\">' + msg.k + '</div><h2>' + msg.h + '</h2>' + msg.b + '</div>';
    document.body.classList.add('tour-fullon');
  });
  Shiny.addCustomMessageHandler('tourTarget', function(msg){
    TOUR_SEL = (msg && msg.sel) ? msg.sel : null; TOUR_LIGHT = !!(msg && msg.light);
    [150, 600, 1300].forEach(function(t, k){ setTimeout(function(){ placeTour(k === 1); }, t); });
  });
  window.addEventListener('scroll', function(){ if (TOUR_SEL) placeTour(false); }, { passive: true });
  function refreshMaps(){
    document.querySelectorAll('.leaflet').forEach(function(el){
      try {
        var w = HTMLWidgets.find('#' + el.id), m = w && w.getMap ? w.getMap() : null;
        if (!m) return;
        m.invalidateSize();
        var vis = el.offsetWidth > 0 && el.offsetHeight > 0;
        if (vis && !m._dssFit) { m.fitBounds(DSS_B); m._dssFit = true; }
        if (vis && !m._dssVis && LAST[el.id]) applyStyle(LAST[el.id]);
        m._dssVis = vis;
      } catch(e){}
    });
  }
  setInterval(refreshMaps, 1500);
  function countUp(){
    document.querySelectorAll('.countup').forEach(function(el){
      var target = parseInt(el.getAttribute('data-target'), 10), t0 = null, dur = 1400;
      function step(ts){
        if (!t0) t0 = ts;
        var p = Math.min((ts - t0) / dur, 1), e = 1 - Math.pow(1 - p, 3);
        el.textContent = String(Math.round(target * e)).replace(/\\B(?=(\\d{3})+(?!\\d))/g, '.');
        if (p < 1) requestAnimationFrame(step);
      }
      requestAnimationFrame(step);
    });
  }
  $(document).on('shiny:connected', function(){ setTimeout(countUp, 250); setTimeout(refreshMaps, 300); });
  $(document).on('shown.bs.tab', function(e){
    setTimeout(refreshMaps, 60);
    if (e.target && e.target.getAttribute('data-value') === 'Panoramica') setTimeout(countUp, 100);
  });
  window.addEventListener('resize', function(){ setTimeout(refreshMaps, 100); setTimeout(function(){ placeTour(false); }, 150); });
  function tvSync(v){ $('.tv-btn').removeClass('on'); $('.tv-btn[data-v=\"' + v + '\"]').addClass('on'); }
  $(document).on('click', '.tv-btn', function(){
    var v = $(this).attr('data-v');
    var r = $('input[name=ter_var][value=\"' + v + '\"]');
    r.prop('checked', true).trigger('change'); tvSync(v);
  });
  $(document).on('shiny:inputchanged', function(e){ if (e.name === 'ter_var') tvSync(e.value); });
  $(document).on('change', 'input[name=ter_var]', function(){ tvSync($(this).val()); });
})();
")


# ============================================================
# 6. ELEMENTI UI RIUTILIZZABILI
# ============================================================

APP_NOME <- "Luoghi"
APP_SOTTO <- "Location Intelligence per nuovi servizi"
APP_PAYOFF <- "Conoscere i territori. Progettare servizi migliori."

chip <- function(txt, col) span(class = "chip", style = paste0("background:", col, ";"), txt)

map_box <- function(id, cls = "map-wrap") div(class = cls, leafletOutput(id, height = "100%"))

# Territorio: solo dati dell'esagono (nessun raggio di 500 m), raggruppati per fonte.
# tipo: count = conteggio (0 in bianco) · quota = % sui residenti · dist = distanza dal centro dell'esagono · ctx = valore di contesto
PAL_SUPPLY <- c("#FFF5EB", "#FFE0BF", "#FFC78A", "#FFA31A", "#FF6A00", "#B34700")
TER_META <- list(
  EMPTY = list(lab = "Solo griglia", tipo = "none", tit = "Griglia", testo = "2.254 celle esagonali con passo di 300 m: l'unità comune su cui sono integrati tutti i dati."),
  posti_letto_autonoma = list(lab = "Posti letto autonomi", tipo = "count", pal = PAL_STAY, tit = "Posti letto autonomi",
    testo = "Posti letto in affitti brevi, case e appartamenti per vacanze che si trovano dentro l'esagono."),
  posti_letto_alberghiera = list(lab = "Posti letto alberghieri", tipo = "count", pal = PAL_STAY, tit = "Posti letto alberghieri",
    testo = "Posti letto in alberghi e strutture alberghiere che si trovano dentro l'esagono."),
  n_strutture_ricettive = list(lab = "Strutture ricettive", tipo = "count", pal = PAL_STAY, tit = "Strutture ricettive",
    testo = "Numero di strutture ricettive di ogni tipo dentro l'esagono."),
  popolazione_residente = list(lab = "Residenti", tipo = "count", pal = PAL_CONTEXT, tit = "Residenti",
    testo = "Residenti stimati nell'esagono, ripartendo le sezioni di censimento in proporzione all'area."),
  densita_residenti_km2 = list(lab = "Densità", tipo = "ctx", pal = PAL_CONTEXT, tit = "Residenti per km²",
    testo = "Residenti per km² nell'esagono."),
  quota_0_14 = list(lab = "Under 15", tipo = "quota", pal = PAL_CONTEXT, tit = "Under 15 (% residenti)",
    num = "popolazione_0_14", den = "popolazione_residente", testo = "Quota di residenti con meno di 15 anni."),
  quota_65_plus = list(lab = "Over 65", tipo = "quota", pal = PAL_CONTEXT, tit = "Over 65 (% residenti)",
    num = "popolazione_65_plus", den = "popolazione_residente", testo = "Quota di residenti con 65 anni e più."),
  quota_famiglie_unipersonali = list(lab = "Famiglie unipersonali", tipo = "quota", pal = PAL_CONTEXT, tit = "Famiglie unipersonali (%)",
    num = "famiglie_unipersonali", den = "famiglie_totali", testo = "Quota di famiglie composte da una sola persona."),
  quota_occupati_15_64 = list(lab = "Occupati", tipo = "quota", pal = PAL_CONTEXT, tit = "Occupati (% 15-64 anni)",
    num = "occupati_15_64", den = "popolazione_15_64", testo = "Occupati sulla popolazione di 15-64 anni."),
  quota_titolo_terziario = list(lab = "Istruzione terziaria", tipo = "quota", pal = PAL_CONTEXT, tit = "Istruzione terziaria (%)",
    num = "titolo_terziario", den = "popolazione_9_plus", testo = "Residenti con titolo di studio terziario sulla popolazione di 9 anni e più."),
  quota_stranieri = list(lab = "Stranieri", tipo = "quota", pal = PAL_CONTEXT, tit = "Stranieri (% residenti)",
    num = "residenti_stranieri", den = "popolazione_residente", testo = "Quota di residenti con cittadinanza straniera."),
  reddito_medio_cap = list(lab = "Reddito medio del CAP", tipo = "ctx", pal = PAL_CONTEXT, tit = "Reddito medio (€)",
    testo = "Reddito medio IRPEF del CAP prevalente: un valore alla scala del CAP, non una stima a 300 m."),
  canone_mq_centrale_commerciale = list(lab = "Canone dei negozi", tipo = "ctx", pal = PAL_CONTEXT, tit = "€/m² mese",
    bins = c(4, 6, 8, 10, 12, 15, 20, 27), testo = "Valore centrale della locazione dei negozi nella zona OMI dell'esagono."),
  n_visit_hex = list(lab = "Destinazioni urbane", tipo = "count", pal = PAL_VISIT, tit = "Destinazioni nell'esagono",
    testo = "Destinazioni urbane (cultura, spettacolo, parchi, mare, mercati, commercio) che si trovano dentro l'esagono."),
  n_travel_hex = list(lab = "Interfacce di viaggio", tipo = "count", pal = PAL_MOVE, tit = "Interfacce nell'esagono",
    testo = "Stazioni, porto passeggeri, fermate delle navette per l'aeroporto e dei bus interurbani dentro l'esagono. 53 delle 54: l'aeroporto è a Punta Raisi, fuori dal territorio comunale."),
  n_supply_hex = list(lab = "Depositi esistenti", tipo = "count", pal = PAL_SUPPLY, tit = "Depositi nell'esagono",
    testo = "Depositi bagagli già presenti dentro l'esagono, di ogni tipo."),
  corse_distinte_amat_300m = list(lab = "Corse del trasporto pubblico", tipo = "count", pal = PAL_ACCESS, tit = "Corse entro 300 m",
    testo = "Corse distinte in un giorno feriale tipo (16/06/2026) alle fermate entro 300 m dal centro dell'esagono: la stessa misura di ACCESS, alla scala dell'esagono. Nella Domanda il raggio sale a 500 m."),
  dist_amat_nearest_m = list(lab = "Fermata più vicina", tipo = "dist", pal = PAL_ACCESS, tit = "Distanza dalla fermata",
    testo = "Distanza dal centro dell'esagono alla fermata AMAT più vicina."),
  dist_travel_nearest_m = list(lab = "Interfaccia di viaggio più vicina", tipo = "dist", pal = PAL_MOVE, tit = "Distanza dall'interfaccia",
    testo = "Distanza dal centro dell'esagono alla più vicina tra stazioni, porto passeggeri, navette per l'aeroporto e bus interurbani."),
  dist_visit_nearest_m = list(lab = "Destinazione urbana più vicina", tipo = "dist", pal = PAL_VISIT, tit = "Distanza dalla destinazione",
    testo = "Distanza dal centro dell'esagono alla più vicina delle 150 destinazioni urbane."),
  dist_supply_verified_nearest_m = list(lab = "Deposito più vicino", tipo = "dist", pal = PAL_SUPPLY, tit = "Distanza dal deposito",
    testo = "Distanza dal centro dell'esagono al deposito bagagli verificato più vicino."),
  dist_supply_h24_nearest_m = list(lab = "Deposito H24 più vicino", tipo = "dist", pal = PAL_SUPPLY, tit = "Distanza dal deposito H24",
    testo = "Distanza dal centro dell'esagono al deposito automatico H24 più vicino.")
)
TER_GROUPS <- list(
  list(g = "Popolazione", src = "ISTAT · Censimento permanente, 31/12/2023", v = c("popolazione_residente", "densita_residenti_km2")),
  list(g = "Reddito", src = "MEF · redditi IRPEF per CAP, 2024", v = "reddito_medio_cap"),
  list(g = "Mercato immobiliare", src = "Agenzia delle Entrate · OMI, I semestre 2026", v = "canone_mq_centrale_commerciale"),
  list(g = "Destinazioni e viaggio", src = "Comune di Palermo · OpenStreetMap · operatori di trasporto", v = c("n_visit_hex", "n_travel_hex")),
  list(g = "Trasporto pubblico", src = "AMAT · GTFS 08/06–31/07/2026", v = "corse_distinte_amat_300m"),
  list(g = "Ricettività", src = "Regione Siciliana · registro al 31/08/2026", v = c("n_strutture_ricettive", "posti_letto_autonoma", "posti_letto_alberghiera")),
  list(g = "Offerta esistente", src = "Operatori di deposito · verifica al 27/09/2026", v = "n_supply_hex")
)
territory_meta <- TER_META
territory_vars <- setNames(names(TER_META), vapply(TER_META, `[[`, "", "lab"))

ter_buttons <- function() {
  div(id = "ter_btns",
    div(class = "tv-row", style = "margin-bottom:8px;", tags$button(type = "button", class = "tv-btn on", `data-v` = "EMPTY", "Solo griglia")),
    lapply(TER_GROUPS, function(g) div(class = "tv-grp",
      div(class = "tv-gh", g$g, span(class = "tv-src", g$src)),
      div(class = "tv-row", lapply(g$v, function(v) tags$button(type = "button", class = "tv-btn", `data-v` = v, TER_META[[v]]$lab))))))
}

# Fonti e aggiornamento dei dati (Tabella A.4 della tesi)
FONTI_TAB <- list(
  c("Griglia e basi territoriali", "ISTAT · basi territoriali", "Sezioni di censimento 2021"),
  c("Popolazione residente", "ISTAT · Censimento permanente", "Popolazione al 31/12/2023"),
  c("Strutture ricettive e posti letto", "Regione Siciliana · Osservatorio Turistico", "Registro al 31/08/2026"),
  c("Civici e CAP", "Comune di Palermo · Open Data (ANNCSU)", "Aggiornamento 14/04/2026"),
  c("Reddito medio per CAP", "MEF · Dipartimento delle Finanze", "Redditi IRPEF 2024"),
  c("Canoni dei negozi", "Agenzia delle Entrate · OMI", "I semestre 2026"),
  c("Fermate e corse del trasporto pubblico", "AMAT Palermo · GTFS (Open Data Comune)", "Feed valido 08/06–31/07/2026"),
  c("Navette per l'aeroporto", "Prestia e Comandè", "Fermate verificate al 10/09/2026"),
  c("Stazioni, porto, terminal bus", "OpenStreetMap · Overpass API", "Consultazione al 10/11/2026"),
  c("Destinazioni urbane", "Comune di Palermo · Palermo Welcome e PUMS; OpenStreetMap", "PUMS: quadro conoscitivo 04/2024"),
  c("Offerta esistente (64 depositi)", "Operatori di deposito bagagli", "Verifica al 27/09/2026"),
  c("Mappe di base", "OpenStreetMap; Esri World Imagery", "Servizi in linea")
)


# ============================================================
# 7. UI
# ============================================================

theme <- bs_theme(
  version = 5,
  bg = "#FFFFFF", fg = COL_INK, primary = COL_EB,
  base_font = font_google("Inter", local = FALSE),
  heading_font = font_google("Inter", local = FALSE),
  "border-radius" = "10px"
)

CREDITI <- div(class = "crediti",
  div(class = "cr-nome", "Federica Palumbo"),
  div(class = "cr-sub", "Master in Data Science per le Amministrazioni Pubbliche e Private · Università degli Studi di Palermo"))

ui <- page_navbar(
  id = "main_tab",
  title = tags$span(tags$span(class = "dot"), paste0(APP_NOME, "."), tags$span(class = "brand-sub", APP_SOTTO)),
  window_title = paste0(APP_NOME, ". ", APP_SOTTO),
  theme = theme,
  fillable = FALSE,
  header = tags$head(tags$style(HTML(dss_css)), tags$script(HTML(dss_js))),

  # ----------------------------------------------------------
  # 0. PANORAMICA
  # ----------------------------------------------------------
  nav_panel(
    "Panoramica",
    div(class = "ov",
      div(class = "ov-hero",
        div(
          div(class = "ov-brand", tags$b(paste0(APP_NOME, ".")), span(APP_SOTTO)),
          h1("Conoscere i territori.", br(), span(class = "g", "Progettare servizi migliori.")),
          p(class = "lead", "Scopri dove aprire, prima ancora di avere clienti. Leggiamo i segnali della città, microarea per microarea, per indicarti dove si concentrano le condizioni più favorevoli al tuo nuovo servizio."),
          div(class = "chips", span(paste0(length(FONTI_TAB) - 1, " fonti di dati aperti")), span("Microaree di 300 m"), span("Bisogni, non segmenti"), span("Priorità del decisore")),
          div(class = "cta",
            actionButton("go_tour", "▶  Avvia la demo guidata", class = "btn-eb"),
            actionButton("go_how", "Come funziona ↓", class = "btn-line"))
        ),
        div(HTML("<svg class='ov-svg' viewBox='0 0 520 440' xmlns='http://www.w3.org/2000/svg' aria-hidden='true'><polygon class='hx' style='animation-delay:0.00s' points='72.0,40.0 56.0,67.7 24.0,67.7 8.0,40.0 24.0,12.3 56.0,12.3' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.07' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.06s' points='72.0,98.9 56.0,126.6 24.0,126.6 8.0,98.9 24.0,71.2 56.0,71.2' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.13' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.12s' points='72.0,157.8 56.0,185.5 24.0,185.5 8.0,157.8 24.0,130.1 56.0,130.1' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.22' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.18s' points='72.0,216.7 56.0,244.3 24.0,244.3 8.0,216.7 24.0,189.0 56.0,189.0' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.24' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.24s' points='72.0,275.6 56.0,303.2 24.0,303.2 8.0,275.6 24.0,247.9 56.0,247.9' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.22' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.30s' points='72.0,334.4 56.0,362.1 24.0,362.1 8.0,334.4 24.0,306.8 56.0,306.8' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.15' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.06s' points='123.0,69.4 107.0,97.1 75.0,97.1 59.0,69.4 75.0,41.8 107.0,41.8' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.22' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.12s' points='123.0,128.3 107.0,156.0 75.0,156.0 59.0,128.3 75.0,100.7 107.0,100.7' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.33' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.18s' points='123.0,187.2 107.0,214.9 75.0,214.9 59.0,187.2 75.0,159.5 107.0,159.5' fill='#FF2D95' fill-opacity='0.24' stroke='#FFFFFF' stroke-opacity='0.42' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.24s' points='123.0,246.1 107.0,273.8 75.0,273.8 59.0,246.1 75.0,218.4 107.0,218.4' fill='#7B8CFF' fill-opacity='0.29' stroke='#FFFFFF' stroke-opacity='0.42' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.30s' points='123.0,305.0 107.0,332.7 75.0,332.7 59.0,305.0 75.0,277.3 107.0,277.3' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.35' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.36s' points='123.0,363.9 107.0,391.6 75.0,391.6 59.0,363.9 75.0,336.2 107.0,336.2' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.24' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.12s' points='174.0,40.0 158.0,67.7 126.0,67.7 110.0,40.0 126.0,12.3 158.0,12.3' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.26' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.18s' points='174.0,98.9 158.0,126.6 126.0,126.6 110.0,98.9 126.0,71.2 158.0,71.2' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.42' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.24s' points='174.0,157.8 158.0,185.5 126.0,185.5 110.0,157.8 126.0,130.1 158.0,130.1' fill='#7B8CFF' fill-opacity='0.90' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.30s' points='174.0,216.7 158.0,244.3 126.0,244.3 110.0,216.7 126.0,189.0 158.0,189.0' fill='#FF2D95' fill-opacity='0.57' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.36s' points='174.0,275.6 158.0,303.2 126.0,303.2 110.0,275.6 126.0,247.9 158.0,247.9' fill='#00C2A8' fill-opacity='0.40' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.42s' points='174.0,334.4 158.0,362.1 126.0,362.1 110.0,334.4 126.0,306.8 158.0,306.8' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.44' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.18s' points='225.0,69.4 209.0,97.1 177.0,97.1 161.0,69.4 177.0,41.8 209.0,41.8' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.44' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.24s' points='225.0,128.3 209.0,156.0 177.0,156.0 161.0,128.3 177.0,100.7 209.0,100.7' fill='#8B5CF6' fill-opacity='0.52' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.30s' points='225.0,187.2 209.0,214.9 177.0,214.9 161.0,187.2 177.0,159.5 209.0,159.5' fill='#7B8CFF' fill-opacity='0.63' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.36s' points='225.0,246.1 209.0,273.8 177.0,273.8 161.0,246.1 177.0,218.4 209.0,218.4' fill='#7B8CFF' fill-opacity='0.90' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.42s' points='225.0,305.0 209.0,332.7 177.0,332.7 161.0,305.0 177.0,277.3 209.0,277.3' fill='#8B5CF6' fill-opacity='0.40' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.48s' points='225.0,363.9 209.0,391.6 177.0,391.6 161.0,363.9 177.0,336.2 209.0,336.2' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.46' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.24s' points='276.0,40.0 260.0,67.7 228.0,67.7 212.0,40.0 228.0,12.3 260.0,12.3' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.37' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.30s' points='276.0,98.9 260.0,126.6 228.0,126.6 212.0,98.9 228.0,71.2 260.0,71.2' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.36s' points='276.0,157.8 260.0,185.5 228.0,185.5 212.0,157.8 228.0,130.1 260.0,130.1' fill='#00C2A8' fill-opacity='0.69' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.42s' points='276.0,216.7 260.0,244.3 228.0,244.3 212.0,216.7 228.0,189.0 260.0,189.0' fill='#7B8CFF' fill-opacity='0.46' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.48s' points='276.0,275.6 260.0,303.2 228.0,303.2 212.0,275.6 228.0,247.9 260.0,247.9' fill='#7B8CFF' fill-opacity='0.69' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.54s' points='276.0,334.4 260.0,362.1 228.0,362.1 212.0,334.4 228.0,306.8 260.0,306.8' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.30s' points='327.0,69.4 311.0,97.1 279.0,97.1 263.0,69.4 279.0,41.8 311.0,41.8' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.46' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.36s' points='327.0,128.3 311.0,156.0 279.0,156.0 263.0,128.3 279.0,100.7 311.0,100.7' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.42s' points='327.0,187.2 311.0,214.9 279.0,214.9 263.0,187.2 279.0,159.5 311.0,159.5' fill='#7B8CFF' fill-opacity='0.34' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.48s' points='327.0,246.1 311.0,273.8 279.0,273.8 263.0,246.1 279.0,218.4 311.0,218.4' fill='#A3E635' fill-opacity='0.52' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.54s' points='327.0,305.0 311.0,332.7 279.0,332.7 263.0,305.0 279.0,277.3 311.0,277.3' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.60s' points='327.0,363.9 311.0,391.6 279.0,391.6 263.0,363.9 279.0,336.2 311.0,336.2' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.36s' points='378.0,40.0 362.0,67.7 330.0,67.7 314.0,40.0 330.0,12.3 362.0,12.3' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.31' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.42s' points='378.0,98.9 362.0,126.6 330.0,126.6 314.0,98.9 330.0,71.2 362.0,71.2' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.48s' points='378.0,157.8 362.0,185.5 330.0,185.5 314.0,157.8 330.0,130.1 362.0,130.1' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.54s' points='378.0,216.7 362.0,244.3 330.0,244.3 314.0,216.7 330.0,189.0 362.0,189.0' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.60s' points='378.0,275.6 362.0,303.2 330.0,303.2 314.0,275.6 330.0,247.9 362.0,247.9' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.66s' points='378.0,334.4 362.0,362.1 330.0,362.1 314.0,334.4 330.0,306.8 362.0,306.8' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.42s' points='429.0,69.4 413.0,97.1 381.0,97.1 365.0,69.4 381.0,41.8 413.0,41.8' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.31' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.48s' points='429.0,128.3 413.0,156.0 381.0,156.0 365.0,128.3 381.0,100.7 413.0,100.7' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.44' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.54s' points='429.0,187.2 413.0,214.9 381.0,214.9 365.0,187.2 381.0,159.5 413.0,159.5' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.60s' points='429.0,246.1 413.0,273.8 381.0,273.8 365.0,246.1 381.0,218.4 413.0,218.4' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.48' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.66s' points='429.0,305.0 413.0,332.7 381.0,332.7 365.0,305.0 381.0,277.3 413.0,277.3' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.44' stroke-width='1.4'/><polygon class='hx' style='animation-delay:0.72s' points='429.0,363.9 413.0,391.6 381.0,391.6 365.0,363.9 381.0,336.2 413.0,336.2' fill='none' fill-opacity='0.00' stroke='#FFFFFF' stroke-opacity='0.31' stroke-width='1.4'/><line class='lk' x1='142.0' y1='157.8' x2='193.0' y2='246.1'/><line class='lk' x1='193.0' y1='246.1' x2='244.0' y2='157.8'/><line class='lk' x1='193.0' y1='246.1' x2='244.0' y2='275.6'/><line class='lk' x1='142.0' y1='157.8' x2='193.0' y2='128.3'/><line class='lk' x1='193.0' y1='128.3' x2='244.0' y2='157.8'/><g transform='translate(142.0,151.8)'><circle class='pl' style='animation-delay:0.00s' cx='0' cy='6' r='10'/><path d='M0,-24 C-10,-24 -16,-16 -16,-8 C-16,4 0,16 0,16 C0,16 16,4 16,-8 C16,-16 10,-24 0,-24 Z' fill='#FFFFFF'/><circle cx='0' cy='-9' r='6' fill='#1F3BFF'/></g><g transform='translate(193.0,240.1)'><circle class='pl' style='animation-delay:0.45s' cx='0' cy='6' r='10'/><path d='M0,-24 C-10,-24 -16,-16 -16,-8 C-16,4 0,16 0,16 C0,16 16,4 16,-8 C16,-16 10,-24 0,-24 Z' fill='#FFFFFF'/><circle cx='0' cy='-9' r='6' fill='#1F3BFF'/></g><g transform='translate(244.0,151.8)'><circle class='pl' style='animation-delay:0.90s' cx='0' cy='6' r='10'/><path d='M0,-24 C-10,-24 -16,-16 -16,-8 C-16,4 0,16 0,16 C0,16 16,4 16,-8 C16,-16 10,-24 0,-24 Z' fill='#FFFFFF'/><circle cx='0' cy='-9' r='6' fill='#1F3BFF'/></g><g transform='translate(244.0,269.6)'><circle class='pl' style='animation-delay:1.35s' cx='0' cy='6' r='10'/><path d='M0,-24 C-10,-24 -16,-16 -16,-8 C-16,4 0,16 0,16 C0,16 16,4 16,-8 C16,-16 10,-24 0,-24 Z' fill='#FFFFFF'/><circle cx='0' cy='-9' r='6' fill='#1F3BFF'/></g><g transform='translate(193.0,122.3)'><circle class='pl' style='animation-delay:1.80s' cx='0' cy='6' r='10'/><path d='M0,-24 C-10,-24 -16,-16 -16,-8 C-16,4 0,16 0,16 C0,16 16,4 16,-8 C16,-16 10,-24 0,-24 Z' fill='#FFFFFF'/><circle cx='0' cy='-9' r='6' fill='#1F3BFF'/></g></svg>"))
      ),

      h3(id = "ov_problem", "Il problema"),
      div(class = "ov-problem", "Stai lanciando un servizio nuovo: non hai storico, non hai clienti, non hai ricerche di mercato. ",
          span("Eppure devi decidere dove aprire, e una scelta sbagliata costa mesi di affitto e di lavoro.")),

      h3(id = "ov_how", "Come funziona, in 4 passi"),
      div(id = "ov_steps", class = "ov-steps",
        div(class = "ov-step", div(class = "n", "1"), div(class = "t", "Mappiamo la città"),
            div(class = "d", "Microaree di 300 metri, ciascuna con dati pubblici su turismo, trasporti, attrazioni, residenti, redditi e affitti."),
            actionLink("cg_1", "Territorio →")),
        div(class = "ov-step", div(class = "n", "2"), div(class = "t", "Leggiamo i bisogni"),
            div(class = "d", "Intercettiamo il bisogno dalle caratteristiche del luogo: chi lo frequenta, perché ci arriva, che cosa vi si trova."),
            actionLink("cg_2", "Domanda →")),
        div(class = "ov-step", div(class = "n", "3"), div(class = "t", "Selezioniamo le zone"),
            div(class = "d", "Teniamo le microaree raggiungibili dove almeno un bisogno è forte."),
            actionLink("cg_3", "Screening →")),
        div(class = "ov-step", div(class = "n", "4"), div(class = "t", "Decidiamo secondo le priorità"),
            div(class = "d", "Ordiniamo le zone secondo le priorità del decisore: il modello aiuta a scegliere una singola location o una rete di location."),
            actionLink("cg_4", "Decisione →"))
      ),

      div(id = "ov_case", class = "ov-case",
        div(class = "k", "Il caso studio"),
        h2("Uno smart locker per oggetti personali, a Palermo"),
        div(class = "grid4",
          div(class = "it", div(class = "lab", "Il servizio"), div(class = "v", "Deposito automatico H24 per bagagli e oggetti personali, gestito da app.")),
          div(class = "it", div(class = "lab", "Il fattore distintivo"), div(class = "v", "Una rete di nodi: lasci il bagaglio in un punto, lo riprendi in un altro.")),
          div(class = "it", div(class = "lab", "Il mercato oggi"), div(class = "v", paste0(SUP$n, " luoghi con deposito bagagli, prevalentemente per turisti; solo ", SUP$n_h24, " automatici H24."))),
          div(class = "it", div(class = "lab", "La sfida"), div(class = "v", "Nessuna vendita, nessun utente: la domanda non è ancora osservabile."))
        )
      ),

      div(id = "ov_data", class = "ov-case ov-datab",
        div(class = "k", "I dati raccolti per il caso"),
        h2(paste0(length(FONTI_TAB) - 1, " fonti pubbliche, riunite in ogni esagono")),
        tags$table(class = "fonti-tab",
          tags$tr(tags$th("Dato"), tags$th("Fonte"), tags$th("Riferimento temporale")),
          lapply(FONTI_TAB, function(r) tags$tr(tags$td(r[1]), tags$td(r[2]), tags$td(r[3])))),
        p(class = "note", style = "margin-top:10px;", "Fonti pubbliche e verificabili, integrate sugli stessi esagoni di 300 m. OpenStreetMap: © OpenStreetMap contributors, licenza ODbL.")),

      p(class = "note", style = "margin-top:22px;",
        "Il modello segnala condizioni territoriali favorevoli: non stima fatturato né garantisce clienti, e non sostituisce le valutazioni su costi, immobili e vincoli."),
      CREDITI
    )
  ),

  # ----------------------------------------------------------
  # 1. TERRITORIO
  # ----------------------------------------------------------
  nav_panel(
    "1 · Territorio",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 330,
        div(class = "panel-title", "Il territorio"),
        div(class = "panel-sub", "Il prototipo di Digital Twin: ogni esagono riunisce tutte le informazioni."),
        div(class = "note", style = "margin-bottom:8px;", "Per ogni esagono, i dati di tutte le fonti: ciò che c'è dentro la cella. Nella scheda Domanda gli stessi dati, contati entro 500 m, diventano i segnali della domanda."),
        div(style = "display:none;", radioButtons("ter_var", NULL, choices = territory_vars, selected = "EMPTY")),
        div(id = "ter_stats_box", uiOutput("ter_note"), uiOutput("ter_stats")),
        hr(),
        ter_buttons(),
        actionLink("fonti_open2", "Fonti e aggiornamento dei dati →", class = "tv-fonti"),
        hr(),
        tags$b("Sulla mappa, i punti"),
        checkboxInput("ter_visit", HTML(paste0(chip("Destinazioni", COL_VISIT), " 150 destinazioni urbane")), FALSE),
        checkboxInput("ter_move", HTML(paste0(chip("Viaggio", COL_MOVE_DARK), " 54 interfacce di viaggio")), FALSE),
        checkboxInput("ter_supply", HTML(paste0(chip("Offerta", "#FF6A00"), " 64 depositi esistenti")), FALSE),
        div(class = "note", "Clicca un esagono o un punto per i dettagli.")
      ),
      map_box("map_ter")
    )
  ),

  # ----------------------------------------------------------
  # 2. DOMANDA
  # ----------------------------------------------------------
  nav_panel(
    "2 · Domanda",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 330,
        div(class = "panel-title", "Domanda potenziale"),
        div(class = "panel-sub", "Per ogni dimensione: indicatore, percentile, esagoni alti."),
        div(style = "display:none;", radioButtons("dem_mode", NULL, c("Una dimensione" = "single", "Condizioni contemporanee" = "combine"), selected = "single")),
        radioButtons("dem_scale", "Sulla mappa", c("1 · Indicatore" = "ind", "2 · Percentile" = "pct", "3 · Esagoni alti" = "high"), selected = "ind", inline = TRUE),
        conditionalPanel("input.dem_mode == 'single'",
          radioButtons("dem_dim", NULL, choiceNames = lapply(names(DIM), function(k) HTML(paste0(chip(k, DIM[[k]]$col), " ", DIM[[k]]$breve))),
                       choiceValues = names(DIM), selected = "STAY")),
        conditionalPanel("input.dem_mode == 'combine'",
          checkboxGroupInput("dem_combo", "Esagoni con valore alto in…", choiceNames = lapply(names(DIM), function(k) HTML(paste0(chip(k, DIM[[k]]$col), " ", DIM[[k]]$breve))),
                             choiceValues = names(DIM), selected = c("STAY", "MOVE"))),
        uiOutput("dem_note")
      ),
      map_box("map_dem")
    )
  ),

  # ----------------------------------------------------------
  # 3. SCREENING
  # ----------------------------------------------------------
  nav_panel(
    "3 · Screening",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 360,
        div(class = "panel-title", "Screening"),
        div(class = "panel-sub", HTML("<b>ACCESS alto</b> e almeno una tra <b>STAY, MOVE, VISIT</b>.")),
        div(style = "display:flex; gap:18px; margin:6px 0 10px 0;",
            div(div(class = "kpi eb", fmt(N_CAND)), div(class = "kpi-lab", "candidati")),
            div(div(class = "kpi", paste0(fmt(PCT_CAND, 1), "%")), div(class = "kpi-lab", "della griglia"))),
        div(id = "scr_funnel", class = "scr-funnel",
          div(class = "fs", span(class = "n", "2.254"), span("microaree della città")),
          div(class = "fs acc", span(class = "n", fmt(N_ACC)), span(HTML("<b>1 · raggiungibili</b>: ACCESS nel 20% più alto"))),
          div(class = "fs cand", span(class = "n", fmt(N_CAND)), span(HTML("<b>2 · candidate</b>: + STAY o MOVE nel 20% più alto, o almeno una destinazione VISIT")))),
        radioButtons("scr_stage", NULL, c("1 · Raggiungibili" = "access", "2 · Candidate" = "cand"), selected = "cand", inline = TRUE),
        checkboxInput("scr_profiles", "Colora per profilo STAY–MOVE–VISIT", TRUE),
        div(id = "scr_summary",
          tags$b(paste0("Le ", fmt(N_CAND), " candidate per profilo")),
          div(style = "margin-top:6px;", lapply(names(PROFILE_COL), function(k) {
            n <- sum(md$is_cand & md$profilo == k)
            div(class = "prof-row", span(class = "lab", k),
                span(class = "bar", style = paste0("width:", round(90 * n / max(table(md$profilo[md$is_cand]))), "px; background:", PROFILE_COL[[k]], ";")),
                span(class = "n", n), span(class = "note", paste0(fmt(100 * n / N_CAND, 1), "%")))
          })),
          div(class = "note", style = "margin-top:4px;",
              paste0(fmt(100 * sum(md$is_cand & grepl("+", md$profilo, fixed = TRUE)) / N_CAND, 1), "% combina almeno due occasioni d'uso."))),
        uiOutput("scr_detail")
      ),
      map_box("map_scr")
    )
  ),

  # ----------------------------------------------------------
  # 4. DECISIONE
  # ----------------------------------------------------------
  nav_panel(
    "4 · Decisione",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 330,
        div(class = "panel-title", "Configura la rete"),
        div(class = "panel-sub", "La rete scorre il ranking e tiene solo i candidati alla distanza minima scelta."),
        selectInput("dec_scen", "Scenario di pesi (STAY · MOVE · VISIT · ACCESS)", scenario_choices, BASE$scenario),
        sliderInput("dec_n", "Numero di nodi", 3, 30, BASE$nodes, 1),
        radioButtons("dec_dist", "Distanza minima tra i nodi", c("500 m" = "500", "800 m" = "800"), as.character(BASE$spacing), inline = TRUE),
        checkboxInput("dec_supply", HTML(paste0(chip("Offerta", "#FF6A00"), " Mostra l'offerta esistente")), FALSE),
        checkboxInput("dec_radius", "Mostra il raggio di 500 m dei nodi", TRUE),
        accordion(open = FALSE,
          accordion_panel("Opzioni avanzate",
            sliderInput("dec_pool", "Pool del ranking", 20, N_CAND, BASE$pool, 5),
            selectInput("dec_prof", "Solo profilo", c("Tutti" = "ALL", names(PROFILE_COL)), "ALL"),
            selectInput("dec_lens", "Lente competitiva", c("Tutti i candidati" = "all", "Senza H24 entro 500 m" = "no_h24",
                                                          "Senza offerta verificata entro 500 m" = "no_ver"), "all"),
            div(class = "note", "I filtri restringono il pool ma non cambiano i punteggi MCDA.")
          )
        ),
        actionButton("dec_reset", "Ripristina lo scenario della tesi", class = "btn-ghost", style = "width:100%; margin-top:8px;")
      ),
      uiOutput("dec_kpi"),
      map_box("map_dec", "map-wrap-dec"),
      layout_columns(
        id = "dec_cards",
        col_widths = c(6, 6),
        card(card_header("Il luogo selezionato"),
             textInput("addr", NULL, placeholder = "Cerca un indirizzo a Palermo, es. Via Roma 25"),
             div(style = "display:flex; gap:8px;",
                 actionButton("addr_go", "Cerca", class = "btn-ghost"),
                 uiOutput("addr_pick", inline = TRUE)),
             uiOutput("place_card")),
        card(card_header("Confronto tra due luoghi"),
             div(class = "note", "Seleziona un luogo sulla mappa e salvalo come A o B. Vale anche per microaree non candidate."),
             div(style = "display:flex; gap:8px; margin:6px 0;",
                 textInput("place_name", NULL, placeholder = "Nome del luogo (facoltativo)"),
                 actionButton("save_a", "Salva come A", class = "btn-ghost"),
                 actionButton("save_b", "Salva come B", class = "btn-ghost")),
             uiOutput("compare"))
      ),
      card(card_header(div(style = "display:flex; justify-content:space-between; align-items:center;",
                           span("Graduatoria dei candidati"),
                           div(style = "display:flex; gap:16px; align-items:center; flex-wrap:wrap;",
                             radioButtons("tab_mode", NULL, c("Solo i nodi della rete" = "net", "Tutto il pool" = "pool"),
                                          selected = "net", inline = TRUE),
                             checkboxInput("tab_ctx", "Dati di contesto", FALSE),
                             downloadButton("dl_csv", "Scarica CSV", class = "btn-ghost btn-sm")))),
           DTOutput("dec_table"),
           div(class = "note", style = "margin-top:6px;",
               "Il CSV contiene le righe mostrate con tutti i dettagli: dimensioni, dati di contesto, offerta vicina e coordinate. Separatore ';', decimali con la virgola."))
    )
  ),

  # ----------------------------------------------------------
  # 5. SINTESI
  # ----------------------------------------------------------
  nav_panel(
    "5 · Sintesi",
    div(class = "hero",
      div(class = "kicker", "La risposta al problema: dove aprire i primi nodi"),
      h1("Una rete che completa l'offerta di oggi, dove il mercato non arriva ancora"),
      layout_columns(col_widths = c(7, 5),
        div(
          h4(style = "font-weight:800; margin-top:18px;", "Cosa aggiunge la rete all'offerta automatica di oggi"),
          tags$table(class = "table table-sm sint-tab",
            tags$thead(tags$tr(tags$th(""), tags$th("Posti letto"), tags$th("Destinazioni"), tags$th("Interfacce"))),
            tags$tbody(
              tags$tr(tags$td(paste0("Automatici H24 esistenti (", SUP$n_h24, ")")),
                      tags$td(paste0(fmt(SUP$h24$pl), "%")), tags$td(paste0(SUP$h24$visit, "/150")), tags$td(paste0(SUP$h24$move, "/54"))),
              tags$tr(tags$td("Rete proposta (10)"),
                      tags$td(paste0(fmt(SUP$rete$pl), "%")), tags$td(paste0(SUP$rete$visit, "/150")), tags$td(paste0(SUP$rete$move, "/54"))),
              tags$tr(class = "tot", tags$td("Insieme"),
                      tags$td(paste0(fmt(SUP$insieme$pl), "%")), tags$td(paste0(SUP$insieme$visit, "/150")), tags$td(paste0(SUP$insieme$move, "/54"))),
              tags$tr(class = "sub-row", tags$td("di cui raggiunti da entrambi"),
                      tags$td(paste0(fmt(SUP$entrambi$pl), "%")), tags$td(SUP$entrambi$visit), tags$td(SUP$entrambi$move)))),
          div(id = "sint_proof", class = "proof-card", div(class = "num", paste0(SUP$in_cand, "/", SUP$n)),
              div(tags$b("La prova"), br(), paste0("depositi esistenti cadono in microaree candidate (", SUP$in_top20,
                                     " nella Top 20): il mercato si è già posizionato dove il modello vede le condizioni migliori, senza che il modello usasse i loro dati."))),
          div(class = "note", style = "margin-top:14px;",
              "Copertura indicativa: distanze in linea d'aria dal punto rappresentativo del nodo. Il DSS non sostituisce la decisione: la rende trasparente, confrontabile e ripetibile.")
        ),
        div(class = "map-wrap-dec", style = "height:560px;", leafletOutput("map_sint", height = "100%"))
      ),
      div(id = "ov_forwho", class = "ov-two sint-forwho",
        div(h3("Per chi"),
          tags$ul(class = "c-list",
            tags$li(tags$b("Imprese e startup"), " che aprono punti fisici: retail, servizi, locker, mobilità, ristorazione."),
            tags$li(tags$b("Franchising e reti"), " che vogliono espandersi in una nuova città."),
            tags$li(tags$b("Pubbliche amministrazioni"), " che devono localizzare sportelli o servizi di prossimità e capire quali aree sono meno servite."))),
        div(h3(paste("Perché", APP_NOME)),
          tags$ul(class = "c-list",
            tags$li(tags$b("Dati aperti:"), " fonti pubbliche, accessibili e verificabili da chiunque."),
            tags$li(tags$b("Trasparente:"), " si vede perché una zona è consigliata, non solo che lo è."),
            tags$li(tags$b("Interattivo:"), " si cambiano le priorità e la mappa si aggiorna."),
            tags$li(tags$b("Replicabile:"), " la stessa analisi su un'altra città o un altro servizio.")))
      )
    )
  ),

  nav_spacer(),
  nav_item(actionLink("tour_start", "▶  Demo guidata", class = "btn-tour")),
  footer = tagList(
    div(class = "site-foot",
      paste0("© 2026 Federica Palumbo · ", APP_NOME, ", prototipo sviluppato per la tesi di Master in Data Science per le Amministrazioni Pubbliche e Private, Università degli Studi di Palermo · "),
      actionLink("fonti_open", "Dati: © OpenStreetMap contributors (ODbL), ISTAT, Regione Siciliana, Comune di Palermo (incl. ANNCSU), AMAT, MEF, Agenzia delle Entrate – OMI, operatori di trasporto e deposito bagagli")),
    div(class = "tour-bar",
      actionButton("tour_prev", "◀", class = "ghost"),
      div(style = "flex:1; min-width:0; overflow-wrap:anywhere;", uiOutput("tour_text")),
      actionButton("tour_next", "▶"),
      actionButton("tour_stop", "✕", class = "ghost", title = "Esci (Esc)")))
)


# ============================================================
# 8. SERVER
# ============================================================

addr_cache <- new.env(parent = emptyenv())

server <- function(input, output, session) {

  # ---------- utilità di stile ----------
  hex_style <- function(map, fill, op, stroke = COL_GRID, weight = 0.6, sop = 0.45) {
    n <- length(hex_ids)
    msg <- list(map = map, ids = hex_ids, fill = unname(fill), op = unname(op),
                stroke = rep_len(unname(stroke), n), weight = rep_len(weight, n), sop = sop)
    session$sendCustomMessage("hexStyle", msg)
  }

  base_map <- function() {
    leaflet(options = leafletOptions(preferCanvas = TRUE, zoomSnap = 0.25, keyboard = FALSE)) %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
      addTiles(urlTemplate = ESRI_LABELS, group = "Satellite", options = tileOptions(opacity = 0.9)) %>%
      addProviderTiles(providers$OpenStreetMap.Mapnik, group = "OpenStreetMap") %>%
      addLayersControl(baseGroups = c("OpenStreetMap", "Satellite"), position = "topright",
                       options = layersControlOptions(collapsed = FALSE)) %>%
      hideGroup("Satellite") %>%
      fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]]) %>%
      addPolygons(data = hex_ll, layerId = ~hex_id, group = "hex",
                  fillColor = "#FFFFFF", fillOpacity = 0.10,
                  color = COL_GRID, weight = 0.6, opacity = 0.45)
  }

  hex_popup <- function(map, id, html) {
    leafletProxy(map, session = session) %>% clearPopups() %>%
      addPopups(lng = hex_lonlat[id, 1], lat = hex_lonlat[id, 2], popup = html,
                options = popupOptions(closeButton = TRUE, autoPan = FALSE))
  }

  # ==========================================================
  # PANORAMICA
  # ==========================================================
  observeEvent(input$go_how, session$sendCustomMessage("scrollToEl", list(sel = "#ov_how")))

  # ==========================================================
  # IL CONCEPT · PIE' DI PAGINA
  # ==========================================================
  observeEvent(input$cg_1, nav_select("main_tab", "1 · Territorio"))
  observeEvent(input$cg_2, nav_select("main_tab", "2 · Domanda"))
  observeEvent(input$cg_3, nav_select("main_tab", "3 · Screening"))
  observeEvent(input$cg_4, nav_select("main_tab", "4 · Decisione"))
  show_fonti <- function() showModal(modalDialog(
    title = "Fonti e aggiornamento dei dati", easyClose = TRUE, size = "l", footer = modalButton("Chiudi"),
    tags$table(class = "fonti-tab",
      tags$tr(tags$th("Dato"), tags$th("Fonte"), tags$th("Riferimento temporale")),
      lapply(FONTI_TAB, function(r) tags$tr(tags$td(r[1]), tags$td(r[2]), tags$td(r[3])))),
    p(class = "note", style = "margin-top:10px;", "OpenStreetMap: © OpenStreetMap contributors, licenza ODbL. I dati sono utilizzati secondo le licenze e le condizioni d'uso delle rispettive fonti. Elaborazione propria; dettaglio dei link nella Tabella A.4 della tesi."),
    p(class = "note", paste0("© 2026 Federica Palumbo · ", APP_NOME, ", prototipo sviluppato per la tesi di Master in Data Science per le Amministrazioni Pubbliche e Private, Università degli Studi di Palermo.")))
  )
  observeEvent(input$fonti_open, show_fonti())
  observeEvent(input$fonti_open2, show_fonti())


  # ==========================================================
  # 1. TERRITORIO
  # ==========================================================
  output$map_ter <- renderLeaflet({
    vp <- visit_ll; tp <- travel_ll; cp <- competitor_poi
    base_map() %>%
      addCircleMarkers(data = vp, group = "visit", radius = 5.5, weight = 1.6, color = "#A3155E",
                       fillColor = unname(VISIT_COL[vp$macro_famiglia]), fillOpacity = 1,
                       popup = paste0("<b>", htmlEscape(vp$nome), "</b><br>", VISIT_LAB[vp$macro_famiglia])) %>%
      addCircleMarkers(data = tp, group = "move", radius = 6, weight = 1.6, color = "#2F4A0B",
                       fillColor = unname(MOVE_COL[tp$modalita]), fillOpacity = 1,
                       popup = paste0("<b>", htmlEscape(tp$nome_interfaccia), "</b><br>", MOVE_LAB[tp$modalita])) %>%
      addCircleMarkers(data = cp, group = "supply", radius = unname(SUPPLY_R[cp$tipo_supply]), weight = 2, color = "#3B1A00",
                       fillColor = unname(SUPPLY_COL[cp$tipo_supply]), fillOpacity = 1, popup = sup_popup) %>%
      hideGroup(c("visit", "move", "supply"))
  })
  outputOptions(output, "map_ter", suspendWhenHidden = FALSE)

  observe({
    v <- input$ter_var; req(v)
    p <- leafletProxy("map_ter") %>% removeControl("leg_var")
    m <- TER_META[[v]]; req(m)
    if (v == "EMPTY") { hex_style("map_ter", rep(COL_EB, length(hex_ids)), rep(0.06, length(hex_ids)), stroke = COL_EB, weight = 0.9, sop = 0.75); return() }
    x <- md[[v]]; nd <- is.na(x)
    if (m$tipo == "count" && max(x, na.rm = TRUE) <= 10) {
      lv <- 0:max(x, na.rm = TRUE); pc <- c("#E9ECF1", colorRampPalette(m$pal[4:6])(length(lv) - 1))
      fill <- ifelse(nd, COL_ND, pc[pmin(x, max(lv)) + 1]); op <- ifelse(nd, 0.55, ifelse(x > 0, 0.95, 0.45))
      nn <- as.numeric(table(factor(x, levels = lv))); keep <- nn > 0
      cols <- pc[keep]; labs <- paste0(lv, " (", fmt(nn), ifelse(nn == 1, " esagono)", " esagoni)"))[keep]
    } else if (m$tipo == "count") {
      # zero = bianco; valori positivi in classi
      xx <- ifelse(!nd & x > 0, x, NA)
      pal <- pal_bins(xx, m$pal[-1])
      fill <- ifelse(nd, COL_ND, ifelse(x > 0, pal(xx), "#FFFFFF")); op <- ifelse(nd, 0.55, 0.82)
      br <- attr(pal, "colorArgs")$bins
      fb <- function(z) vapply(z, function(u) if (u < 10 && abs(u - round(u)) > 1e-9) fmt(u, 1) else fmt(u), "")
      cols <- c("#FFFFFF", pal(head(br, -1) + diff(br) / 2)); labs <- c("0", paste0(fb(head(br, -1)), "–", fb(br[-1])))
    } else if (m$tipo == "dist") {
      br <- c(0, 250, 500, 1000, 2000, 4000, ceiling(max(x, na.rm = TRUE)))
      pc <- c(m$pal[6], m$pal[5], m$pal[4], m$pal[3], m$pal[2], "#FFFFFF")
      pal <- colorBin(pc, domain = x, bins = br, na.color = COL_ND)
      fill <- pal(x); op <- rep(0.82, length(x))
      cols <- pc; labs <- c("fino a 250 m", "250–500 m", "500 m–1 km", "1–2 km", "2–4 km", paste0("4–", fmt(br[7] / 1000, 1), " km"))
    } else {
      xs <- if (m$tipo == "quota") 100 * x else x
      pal <- pal_bins(xs, m$pal, m$bins)
      fill <- ifelse(nd, COL_ND, pal(xs)); op <- ifelse(nd, 0.55, 0.82)
      br <- attr(pal, "colorArgs")$bins
      dg <- if (m$tipo == "quota") 0 else 0
      cols <- pal(head(br, -1) + diff(br) / 2)
      labs <- paste0(fmt(head(br, -1), dg), "–", fmt(br[-1], dg), if (m$tipo == "quota") "%" else "")
    }
    if (any(nd)) { cols <- c(cols, COL_ND); labs <- c(labs, "dato non disponibile") }
    hex_style("map_ter", fill, op)
    p %>% addLegend("bottomright", colors = cols, labels = labs, title = m$tit, opacity = 0.9, layerId = "leg_var")
  })

  # Sintesi descrittiva della variabile (stessi valori della tesi, cap. 6)
  TER_STATS <- local({
    n <- nrow(md); pct <- function(k) paste0(fmt(100 * k / n, 1), "%"); npc <- function(k) paste0(fmt(k), " · ", pct(k))
    st <- lapply(names(TER_META), function(v) {
      m <- TER_META[[v]]; x <- md[[v]]
      switch(m$tipo,
        count = list(c("Esagoni con almeno 1", npc(sum(x > 0, na.rm = TRUE))),
                     c("Totale città", fmt(sum(x, na.rm = TRUE))),
                     c("Mediana dove presente", fmt(median(x[x > 0], na.rm = TRUE))),
                     c("Massimo in un esagono", fmt(max(x, na.rm = TRUE)))),
        quota = list(c("Valore cittadino", paste0(fmt(100 * sum(md[[m$num]], na.rm = TRUE) / sum(md[[m$den]], na.rm = TRUE), 1), "%")),
                     c("Mediana degli esagoni", paste0(fmt(100 * median(x, na.rm = TRUE), 1), "%")),
                     c("Esagoni con dato", npc(sum(!is.na(x))))),
        dist = list(c("Distanza mediana", paste0(fmt(median(x, na.rm = TRUE) / 1000, 2), " km")),
                    c("Esagoni entro 500 m", npc(sum(x <= 500, na.rm = TRUE))),
                    c("Distanza massima", paste0(fmt(max(x, na.rm = TRUE) / 1000, 1), " km"))),
        NULL)
    })
    names(st) <- names(TER_META)
    de <- md$densita_residenti_km2
    re <- md$reddito_medio_cap; rcap <- unique(md[!is.na(re), c("cap_prevalente", "reddito_medio_cap")])
    om <- md$canone_mq_centrale_commerciale
    st$EMPTY <- list(c("Esagoni", fmt(n)), c("Passo della griglia", "300 m"), c("Sistema di riferimento", "EPSG:32633"))
    st$densita_residenti_km2 <- list(c("Residenti complessivi", fmt(sum(md$popolazione_residente, na.rm = TRUE))),
                                     c("Densità mediana", paste0(fmt(median(de, na.rm = TRUE)), " ab./km²")),
                                     c("Densità massima", paste0(fmt(max(de, na.rm = TRUE)), " ab./km²")))
    st$reddito_medio_cap <- list(c("Esagoni con dato", npc(sum(!is.na(re)))),
                                 c("CAP rappresentati", fmt(nrow(rcap))),
                                 c("Media dei CAP", paste0(fmt(mean(rcap$reddito_medio_cap)), " €")),
                                 c("Minimo · massimo", paste0(fmt(min(rcap$reddito_medio_cap)), " € · ", fmt(max(rcap$reddito_medio_cap)), " €")))
    st$canone_mq_centrale_commerciale <- list(c("Esagoni con quotazione", npc(sum(!is.na(om)))),
                                              c("Zone OMI con quotazione", fmt(length(unique(md$zona_omi_id[!is.na(om)])))),
                                              c("Valore centrale minimo", paste0(fmt(min(om, na.rm = TRUE), 2), " €/m² mese")),
                                              c("Valore centrale mediano", paste0(fmt(median(om, na.rm = TRUE), 2), " €/m² mese")),
                                              c("Valore centrale massimo", paste0(fmt(max(om, na.rm = TRUE), 2), " €/m² mese")))
    st
  })
  output$ter_stats <- renderUI({
    v <- req(input$ter_var); st <- TER_STATS[[v]]; req(st)
    div(class = "dim-box ter-stats",
        tags$b("In sintesi"),
        tags$table(lapply(st, function(r) tags$tr(tags$td(r[1]), tags$td(tags$b(r[2]))))))
  })

  output$ter_note <- renderUI({
    v <- req(input$ter_var); m <- TER_META[[v]]; req(m)
    nd <- if (v %in% names(md)) sum(is.na(md[[v]])) else 0
    perche <- if (v == "canone_mq_centrale_commerciale") " (fuori dalle zone OMI con quotazione dei negozi)."
              else if (v == "reddito_medio_cap") " (nessun civico con CAP attribuibile)." else " (nessun residente censito)."
    div(class = "note", m$testo,
        if (nd > 0) tagList(br(), tags$b(paste0("In beige: ", fmt(nd), " microaree senza dato")), perche))
  })

  # livelli puntuali: punti + legenda insieme
  point_layer <- function(on, grp, cols, labs, tit) {
    p <- leafletProxy("map_ter") %>% removeControl(paste0("leg_", grp))
    if (isTRUE(on)) {
      p %>% showGroup(grp) %>%
        addLegend("bottomleft", colors = unname(cols[names(labs)]), labels = unname(labs), title = tit,
                  opacity = 1, layerId = paste0("leg_", grp))
    } else hideGroup(p, grp)
  }
  observe(point_layer(input$ter_visit, "visit", VISIT_COL, VISIT_LAB, "Destinazioni urbane"))
  observe(point_layer(input$ter_move, "move", MOVE_COL, MOVE_LAB, "Interfacce di viaggio"))
  observe(point_layer(input$ter_supply, "supply", SUPPLY_COL, SUPPLY_LAB, "Offerta esistente"))

  ter_card <- function(id) {
    r <- md[match(id, md$hex_id), ]
    riga <- function(lab, val) paste0("<tr><td>", lab, "</td><td style='text-align:right;padding-left:10px'><b>", val, "</b></td></tr>")
    sez <- function(txt) paste0("<tr><td colspan='2' style='padding-top:5px;color:#5B6675;font-size:11px;text-transform:uppercase;letter-spacing:.03em'>", txt, "</td></tr>")
    q <- function(x) if (is.na(x)) "n.d." else paste0(fmt(100 * x, 1), "%")
    km <- function(x) if (x < 1000) paste0(fmt(x), " m") else paste0(fmt(x / 1000, 2), " km")
    paste0(
      "<div class='hex-pop' style='min-width:270px'><b class='h'>", nome_di(id), "</b><br><span class='note'>", id, " · esagono di 300 m · dati dentro l'esagono</span>",
      "<table style='width:100%;margin-top:4px;font-size:12.5px'>",
      sez("Popolazione"),
      riga("Residenti", fmt(r$popolazione_residente)),
      riga("Densità", if (is.na(r$densita_residenti_km2)) "n.d." else paste0(fmt(r$densita_residenti_km2), " ab./km²")),
      sez("Economia"),
      riga("Reddito medio del CAP", if (is.na(r$reddito_medio_cap)) "n.d." else paste0(fmt(r$reddito_medio_cap), " €")),
      riga("Canone negozi OMI", if (is.na(r$canone_mq_centrale_commerciale)) "n.d." else paste0(fmt(r$canone_mq_centrale_commerciale, 2), " €/m² mese")),
      sez("Destinazioni, viaggio e trasporti"),
      riga("Destinazioni urbane", fmt(r$n_visit_hex)),
      riga("Interfacce di viaggio", fmt(r$n_travel_hex)),
      riga("Corse AMAT entro 300 m", fmt(r$corse_distinte_amat_300m)),
      sez("Ricettività e offerta"),
      riga("Strutture ricettive", fmt(r$n_strutture_ricettive)),
      riga("Posti letto autonomi", fmt(r$posti_letto_autonoma)),
      riga("Posti letto alberghieri", fmt(r$posti_letto_alberghiera)),
      riga("Depositi bagagli esistenti", fmt(r$n_supply_hex)),
      "</table></div>")
  }
  observeEvent(input$map_ter_shape_click, {
    id <- input$map_ter_shape_click$id; req(id %in% hex_ids)
    hex_popup("map_ter", id, ter_card(id))
  })


  # ==========================================================
  # 2. DOMANDA
  # ==========================================================
  output$map_dem <- renderLeaflet(base_map())
  outputOptions(output, "map_dem", suspendWhenHidden = FALSE)

  observe({
    req(input$dem_mode)
    p <- leafletProxy("map_dem") %>% removeControl("leg_dem")
    if (input$dem_mode == "single") {
      d <- DIM[[req(input$dem_dim)]]
      if (identical(input$dem_scale, "high")) {
        k <- input$dem_dim; hi <- md[[d$high]] %in% TRUE
        hex_style("map_dem", ifelse(hi, d$col, "#FFFFFF"), ifelse(hi, 0.85, 0.10))
        p %>% addLegend("bottomright", colors = c(d$col, "#FFFFFF"), opacity = 0.9, layerId = "leg_dem",
                        labels = c(paste0(k, " alto · ", DEM_SOGLIA[[k]], " (", fmt(sum(hi)), " esagoni)"), "sotto la soglia"),
                        title = paste(k, "· esagoni alti"))
        return()
      }
      if (identical(input$dem_scale, "ind")) {
        k <- input$dem_dim; iv <- DEM_IND[[k]]; xr <- md[[iv$var]]
        if (k == "MOVE") {
          br <- c(0, 250, 500, 1000, 1650, 3000, 5000, ceiling(max(xr, na.rm = TRUE)))
          palr <- colorBin(rev(c("#FFFFFF", PAL_MOVE[2:6], PAL_MOVE[6])), domain = xr, bins = br, na.color = COL_ND)
          hex_style("map_dem", palr(xr), rep(0.82, length(xr)))
          p %>% addLegend("bottomright", colors = palr(head(br, -1) + diff(br) / 2), opacity = 0.9, layerId = "leg_dem",
                          labels = paste0(fmt(head(br, -1) / 1000, 2), "–", fmt(br[-1] / 1000, 2), " km"), title = iv$tit)
        } else if (k == "VISIT") {
          lv <- 0:max(xr, na.rm = TRUE); cols <- c("#FFFFFF", colorRampPalette(PAL_VISIT[3:6])(length(lv) - 1))
          hex_style("map_dem", cols[xr + 1], rep(0.82, length(xr)))
          p %>% addLegend("bottomright", colors = cols, opacity = 0.9, layerId = "leg_dem",
                          labels = paste0(lv, ifelse(lv == 1, " famiglia", " famiglie"), " (", fmt(as.numeric(table(factor(xr, levels = lv)))), " esagoni)"), title = iv$tit)
        } else {
          xx <- ifelse(xr > 0, xr, NA); palr <- pal_bins(xx, d$pal[-1])
          fill <- ifelse(is.na(xr) | xr <= 0, "#FFFFFF", palr(xx))
          hex_style("map_dem", fill, rep(0.82, length(xr)))
          brr <- attr(palr, "colorArgs")$bins
          p %>% addLegend("bottomright", colors = c("#FFFFFF", palr(head(brr, -1) + diff(brr) / 2)), opacity = 0.9, layerId = "leg_dem",
                          labels = c("0", paste0(fmt(head(brr, -1)), "–", fmt(brr[-1]))), title = iv$tit)
        }
        return()
      }
      x <- md[[d$var]]
      if (input$dem_dim == "MOVE") {
        # MOVE: classi per sestili, come la mappa delle distanze nel Territorio (valori bassi verso il bianco)
        br <- unique(as.numeric(quantile(x, seq(0, 1, length.out = 7), na.rm = TRUE)))
        palq <- colorBin(c("#FFFFFF", PAL_MOVE[c(2, 3, 4, 5, 6)]), domain = x, bins = br, na.color = "#FFFFFF")
        hex_style("map_dem", palq(x), rep(0.82, length(x)))
        mid <- head(br, -1) + diff(br) / 2
        k <- length(br)
        p %>% addLegend("bottomright", colors = palq(mid), opacity = 0.9, layerId = "leg_dem",
                        labels = c(paste0(fmt(br[1], 2), "–", fmt(br[2], 2), " · più lontano"),
                                   paste0(fmt(br[2:(k - 2)], 2), "–", fmt(br[3:(k - 1)], 2)),
                                   paste0(fmt(br[k - 1], 2), "–1 · più vicino")),
                        title = "MOVE · percentile sulla città (sestili)")
        return()
      }
      # il bianco parte dal valore minimo: le microaree a pari merito sul minimo
      # (es. nessun posto letto, nessuna corsa) restano bianche come nel Territorio
      xmin <- min(x, na.rm = TRUE)
      pal <- colorNumeric(c("#FFFFFF", d$pal[-1]), domain = c(xmin, 1), na.color = "#FFFFFF")
      hex_style("map_dem", pal(x), rep(0.82, length(x)))
      lab_min <- c(STAY = "nessun posto letto", MOVE = "più lontano dalle interfacce",
                   VISIT = "nessuna destinazione", ACCESS = "nessuna corsa")[[input$dem_dim]]
      tappe <- c(xmin, xmin + (1 - xmin) * c(0.25, 0.5, 0.75), 1)
      p %>% addLegend("bottomright", colors = pal(tappe), opacity = 0.9, layerId = "leg_dem",
                      labels = c(paste0(fmt(xmin, 2), " · minimo (", lab_min, ")"), fmt(tappe[2:4], 2), "1 · il più alto"),
                      title = paste(d$titolo, "· percentile sulla città"))
    } else {
      dims <- input$dem_combo
      ok <- if (length(dims)) Reduce(`&`, lapply(dims, function(k) md[[DIM[[k]]$high]] %in% TRUE)) else rep(FALSE, nrow(md))
      hex_style("map_dem", ifelse(ok, COL_EB, "#FFFFFF"), ifelse(ok, 0.8, 0.10))
      p %>% addLegend("bottomright", colors = COL_EB, opacity = 1, layerId = "leg_dem",
                      labels = if (length(dims)) paste("Alto in", paste(dims, collapse = " + ")) else "Nessuna dimensione scelta",
                      title = "Condizioni contemporanee")
    }
  })

  DEM_STATS <- local({
    n <- nrow(md); pc <- function(k) paste0(fmt(k), " · ", fmt(100 * k / n, 1), "%")
    pl <- md$posti_letto_autonoma_500m; di <- md$dist_travel_nearest_m; fa <- md$n_visit_family_500m; co <- md$corse_distinte_amat_500m
    hi <- function(k) md[[DIM[[k]]$high]] %in% TRUE
    list(
      STAY = list(c("Esagoni esposti (≥ 1 posto letto)", pc(sum(pl > 0, na.rm = TRUE))),
                  c("Mediana negli esagoni esposti", fmt(median(pl[pl > 0], na.rm = TRUE))),
                  c("Soglia STAY alto (P80)", paste0("≥ ", fmt(min(pl[hi("STAY")], na.rm = TRUE)), " posti letto")),
                  c("Esagoni STAY alto", pc(sum(hi("STAY"))))),
      MOVE = list(c("Interfacce di viaggio", "54"),
                  c("Distanza mediana (intera griglia)", paste0(fmt(median(di, na.rm = TRUE) / 1000, 2), " km")),
                  c("Esagoni MOVE alto (P80)", pc(sum(hi("MOVE")))),
                  c("…a una distanza massima di", paste0(fmt(max(di[hi("MOVE")], na.rm = TRUE) / 1000, 2), " km"))),
      VISIT = list(c("Destinazioni", "150 in 6 famiglie"),
                   c("Esagoni con almeno una destinazione", pc(sum(fa > 0, na.rm = TRUE))),
                   c("…con due o più famiglie", fmt(sum(fa >= 2, na.rm = TRUE))),
                   c("Esagoni VISIT alto (presenza)", pc(sum(hi("VISIT"))))),
      ACCESS = list(c("Esagoni serviti (≥ 1 corsa)", pc(sum(co > 0, na.rm = TRUE))),
                    c("Mediana (intera griglia)", paste0(fmt(median(co, na.rm = TRUE)), " corse")),
                    c("Soglia ACCESS alto (P80)", paste0("≥ ", fmt(min(co[hi("ACCESS")], na.rm = TRUE)), " corse")),
                    c("Esagoni ACCESS alto", pc(sum(hi("ACCESS")))))
    )
  })

  DEM_SOGLIA <- local({
    hi <- function(k) md[[DIM[[k]]$high]] %in% TRUE
    list(STAY = paste0("≥ ", fmt(min(md$posti_letto_autonoma_500m[hi("STAY")], na.rm = TRUE)), " posti letto"),
         MOVE = paste0("20% più vicino, entro ", fmt(max(md$dist_travel_nearest_m[hi("MOVE")], na.rm = TRUE) / 1000, 2), " km"),
         VISIT = "almeno una destinazione",
         ACCESS = paste0("≥ ", fmt(min(md$corse_distinte_amat_500m[hi("ACCESS")], na.rm = TRUE)), " corse"))
  })

  output$dem_note <- renderUI({
    if (identical(input$dem_mode, "single")) {
      d <- DIM[[req(input$dem_dim)]]
      k <- input$dem_dim
      tagList(hr(), div(chip(d$titolo, d$col), tags$b(d$sotto)),
              div(id = "dem_formula", class = "dim-box dem-big",
                  div(class = "lab", "Indicatore"), div(class = "ind", DEM_IND[[k]]$nome),
                  div(class = "two",
                      div(div(class = "lab", "Soglia \u00abalto\u00bb"), div(class = "big", style = paste0("color:", d$col), DEM_SOGLIA[[k]])),
                      div(div(class = "lab", "Esagoni alti"), div(class = "big", style = paste0("color:", d$col), fmt(sum(md[[d$high]] %in% TRUE)))))))
    } else {
      dims <- input$dem_combo
      n <- if (length(dims)) sum(Reduce(`&`, lapply(dims, function(k) md[[DIM[[k]]$high]] %in% TRUE))) else 0
      tagList(hr(), div(class = "kpi eb", fmt(n)),
              div(class = "kpi-lab", paste0("esagoni (", fmt(100 * n / nrow(md), 1), "% della città) soddisfano insieme ",
                                            if (length(dims)) paste(dims, collapse = " + ") else "—")),
              div(class = "note", style = "margin-top:6px;", "Non è un nuovo punteggio: è l'intersezione delle condizioni scelte."))
    }
  })

  observeEvent(input$map_dem_shape_click, {
    id <- input$map_dem_shape_click$id; req(id %in% hex_ids)
    r <- md[match(id, md$hex_id), ]
    righe <- vapply(names(DIM), function(k) paste0("<span class='chip' style='background:", DIM[[k]]$col, "'>", k, "</span> ",
                                                   fmt(r[[DIM[[k]]$var]], 2), if (isTRUE(r[[DIM[[k]]$high]])) " · <b>alto</b>" else ""), "")
    hex_popup("map_dem", id, paste0("<div class='hex-pop'><b class='h'>", nome_di(id), "</b><br><span class='note'>", id, " · percentili sulla città</span><br>",
                                    paste(righe, collapse = "<br>"), "</div>"))
  })


  # ==========================================================
  # 3. SCREENING
  # ==========================================================
  output$map_scr <- renderLeaflet(base_map())
  outputOptions(output, "map_scr", suspendWhenHidden = FALSE)

  observe({
    p <- leafletProxy("map_scr") %>% removeControl("leg_scr")
    if (identical(input$scr_stage, "access")) {
      acc <- md[[DIM$ACCESS$high]] %in% TRUE
      hex_style("map_scr", ifelse(acc, DIM$ACCESS$col, "#FFFFFF"), ifelse(acc, 0.75, 0))
      p %>% addLegend("bottomright", colors = DIM$ACCESS$col, labels = paste0("ACCESS nel 20% più alto (", fmt(N_ACC), ")"),
                      opacity = 1, layerId = "leg_scr")
    } else if (isTRUE(input$scr_profiles)) {
      fill <- ifelse(md$is_cand, PROFILE_COL[md$profilo], "#FFFFFF")
      hex_style("map_scr", fill, ifelse(md$is_cand, 0.9, 0))
      p %>% addLegend("bottomright", colors = unname(PROFILE_COL), labels = names(PROFILE_COL),
                      title = "Profilo dei candidati", opacity = 1, layerId = "leg_scr")
    } else {
      hex_style("map_scr", ifelse(md$is_cand, COL_EB, "#FFFFFF"), ifelse(md$is_cand, 0.8, 0))
      p %>% addLegend("bottomright", colors = COL_EB, labels = "Candidato", opacity = 1, layerId = "leg_scr")
    }
  })

  scr_sel <- reactiveVal(cd$hex_id[which.min(cd$rank_balanced)])
  observeEvent(input$map_scr_shape_click, { id <- input$map_scr_shape_click$id; if (id %in% hex_ids) scr_sel(id) })
  observe({
    id <- scr_sel(); p <- leafletProxy("map_scr") %>% clearGroup("scr_sel")
    req(id)
    p %>% addPolygons(data = hex_ll[hex_ll$hex_id == id, ], group = "scr_sel", fill = FALSE, color = COL_INK, weight = 4,
                      label = unname(sub("^presso ", "", nome_di(id))),
                      labelOptions = labelOptions(noHide = TRUE, direction = "top", textsize = "13px", style = list("font-weight" = "700")),
                      options = pathOptions(interactive = FALSE))
  })

  output$scr_detail <- renderUI({
    id <- scr_sel(); r <- md[match(id, md$hex_id), ]
    dv <- sqrt((visit_xy[, 1] - hex_xy[id, 1])^2 + (visit_xy[, 2] - hex_xy[id, 2])^2)
    near <- order(dv)[dv[order(dv)] <= 500]
    dm <- sqrt((travel_xy[, 1] - hex_xy[id, 1])^2 + (travel_xy[, 2] - hex_xy[id, 2])^2)
    im <- which.min(dm)
    esito <- function(ok) if (isTRUE(ok)) span(style = "color:#1F3BFF;font-weight:700", "sì") else span(class = "note", "no")
    tagList(
      hr(),
      div(style = "display:flex; justify-content:space-between; align-items:baseline;",
          div(tags$b(nome_di(id)), div(class = "note", id)), if (r$is_cand) chip(r$profilo, PROFILE_COL[[r$profilo]]) else span(class = "note", "non candidata")),
      tags$table(class = "table table-sm", style = "margin-top:8px; font-size:13px;",
        tags$tbody(
          tags$tr(tags$td(chip("STAY", COL_STAY)), tags$td(paste(fmt(r$posti_letto_autonoma_500m), "posti letto entro 500 m")), tags$td(esito(r$stay_high))),
          tags$tr(tags$td(chip("MOVE", COL_MOVE_DARK)), tags$td(paste0(travel_poi$nome_interfaccia[im], " a ", fmt(dm[im]), " m")), tags$td(esito(r$move_high))),
          tags$tr(tags$td(chip("VISIT", COL_VISIT)), tags$td(paste(length(near), "destinazioni entro 500 m")), tags$td(esito(r$visit_high))),
          tags$tr(tags$td(chip("ACCESS", COL_ACCESS)), tags$td(paste(fmt(r$corse_distinte_amat_500m), "corse AMAT entro 500 m")), tags$td(esito(r$access_high)))
        )),
      if (length(near)) tags$details(tags$summary(class = "note", "Destinazioni VISIT entro 500 m"),
        tags$ul(class = "note", lapply(head(near, 12), function(i) tags$li(paste0(visit_poi$nome[i], " · ", fmt(dv[i]), " m"))))),
      div(class = "note", "Clicca un altro esagono per cambiarlo.")
    )
  })


  # ==========================================================
  # 4. DECISIONE
  # ==========================================================
  dec_pool <- reactive({
    sc <- SCENARI[[req(input$dec_scen)]]
    d <- cd
    if (!identical(input$dec_prof, "ALL")) d <- d[gsub("\\s+", "", d$profilo_smv) == input$dec_prof, ]
    if (identical(input$dec_lens, "no_h24")) d <- d[is.na(d$n_supply_h24_500m) | d$n_supply_h24_500m == 0, ]
    if (identical(input$dec_lens, "no_ver")) d <- d[is.na(d$dist_supply_verified_nearest_m) | d$dist_supply_verified_nearest_m > 500, ]
    d <- d[order(d[[sc$rank]]), ]
    head(d, min(input$dec_pool %||% BASE$pool, nrow(d)))
  })

  dec_net <- reactive({
    ids <- build_network(dec_pool()$hex_id, as.numeric(input$dec_dist), input$dec_n)
    cd[match(ids, cd$hex_id), ]
  })

  is_base <- reactive({
    identical(input$dec_scen, BASE$scenario) && input$dec_n == BASE$nodes && as.numeric(input$dec_dist) == BASE$spacing &&
      (input$dec_pool %||% BASE$pool) == BASE$pool && identical(input$dec_prof %||% "ALL", "ALL") && identical(input$dec_lens %||% "all", "all")
  })

  observeEvent(input$dec_reset, {
    updateSelectInput(session, "dec_scen", selected = BASE$scenario)
    updateSliderInput(session, "dec_n", value = BASE$nodes)
    updateRadioButtons(session, "dec_dist", selected = as.character(BASE$spacing))
    updateSliderInput(session, "dec_pool", value = BASE$pool)
    updateSelectInput(session, "dec_prof", selected = "ALL")
    updateSelectInput(session, "dec_lens", selected = "all")
  })

  output$dec_kpi <- renderUI({
    net <- dec_net(); sc <- SCENARI[[input$dec_scen]]
    cv <- coverage(net$hex_id)
    tagList(
      div(class = "scen-line",
          tags$b(sc$label), span(class = "note", paste0(" · pesi ", sc$pesi, " · pool ", nrow(dec_pool()), " · distanza ", input$dec_dist, " m")),
          if (is_base()) span(class = "chip", style = "background:#1F3BFF; margin-left:8px;", "Scenario della tesi")
          else span(class = "chip", style = "background:#5B6675; margin-left:8px;", "Simulazione")),
      div(class = "kpi-row five",
        div(class = "kpi-card", div(class = "kpi eb", nrow(net)), div(class = "kpi-lab", "nodi della rete")),
        div(class = "kpi-card", div(class = "kpi", paste0(cv$noh24, "/", cv$n)), div(class = "kpi-lab", "senza deposito H24 entro 500 m")),
        div(class = "kpi-card", div(class = "kpi", style = paste0("color:", PAL_STAY[5]), paste0(fmt(cv$pl), "%")), div(class = "kpi-lab", "dei posti letto autonomi della città entro 500 m da un nodo")),
        div(class = "kpi-card", div(class = "kpi", style = paste0("color:", PAL_VISIT[5]), paste0(cv$visit, "/150")), div(class = "kpi-lab", "destinazioni urbane della città entro 500 m da un nodo")),
        div(class = "kpi-card", div(class = "kpi", style = paste0("color:", COL_MOVE_DARK), paste0(cv$move, "/54")), div(class = "kpi-lab", "interfacce di viaggio della città entro 500 m da un nodo"))
      ))
  })

  output$map_dec <- renderLeaflet({
    cp <- competitor_poi
    base_map() %>%
      # livelli separati: raggio < offerta < nodi (i nodi restano sempre sopra)
      addMapPane("pane_raggio", zIndex = 405) %>%
      addMapPane("pane_offerta", zIndex = 415) %>%
      addMapPane("pane_nodi", zIndex = 430) %>%
      addCircleMarkers(data = cp, group = "supply", radius = unname(SUPPLY_R[cp$tipo_supply]), weight = 2, color = "#3B1A00",
                       fillColor = unname(SUPPLY_COL[cp$tipo_supply]), fillOpacity = 1, popup = sup_popup,
                       options = pathOptions(pane = "pane_offerta")) %>%
      addControl(NODE_LEGEND, position = "bottomright", layerId = "leg_nodi") %>%
      hideGroup("supply")
  })
  outputOptions(output, "map_dec", suspendWhenHidden = FALSE)

  # sfondo: candidati chiari, pool colorato per rank
  observe({
    pool <- dec_pool(); sc <- SCENARI[[input$dec_scen]]
    fill <- rep("#FFFFFF", nrow(md)); op <- rep(0, nrow(md))
    fill[md$is_cand] <- COL_EB_LIGHT; op[md$is_cand] <- 0.55
    if (nrow(pool)) {
      pal <- colorNumeric(PAL_RANK, domain = c(1, max(pool[[sc$rank]])))
      i <- match(pool$hex_id, md$hex_id)
      fill[i] <- pal(pool[[sc$rank]]); op[i] <- 0.65
    }
    hex_style("map_dec", fill, op)
  })

  # nodi della rete (cerchio blu pieno = nessun H24 entro 500 m; cerchio bianco = H24 vicino)
  observe({
    net <- dec_net()
    p <- leafletProxy("map_dec") %>% clearGroup("nodi") %>% clearGroup("raggio")
    if (!nrow(net)) return()
    xy <- hex_lonlat[net$hex_id, , drop = FALSE]
    h24 <- !is.na(net$n_supply_h24_500m) & net$n_supply_h24_500m > 0
    if (isTRUE(input$dec_radius))
      p <- p %>% addCircles(lng = xy[, 1], lat = xy[, 2], radius = 500, group = "raggio", stroke = TRUE,
                            color = "#FFFFFF", weight = 1.5, dashArray = "4 4", fillColor = COL_EB, fillOpacity = 0.12,
                            options = pathOptions(interactive = FALSE, pane = "pane_raggio"))
    p <- p %>%
      addCircleMarkers(lng = xy[, 1], lat = xy[, 2], layerId = paste0("nodo_", net$hex_id), group = "nodi",
                       options = pathOptions(pane = "pane_nodi"),
                       radius = 14, weight = ifelse(h24, 5, 2.5), color = ifelse(h24, "#FF6A00", "#FFFFFF"),
                       fillColor = COL_EB, fillOpacity = 1, opacity = 1,
                       label = paste0("Nodo ", seq_len(nrow(net)), " · ", nome_di(net$hex_id),
                                      ifelse(h24, " · H24 entro 500 m", " · nessun H24 entro 500 m")))
    for (k in c(FALSE, TRUE)) {
      j <- which(h24 == k); if (!length(j)) next
      p <- p %>% addLabelOnlyMarkers(lng = xy[j, 1], lat = xy[j, 2], group = "nodi", label = as.character(j),
        labelOptions = labelOptions(noHide = TRUE, direction = "center", textOnly = TRUE, className = "nodo-num",
                                    style = list("font-weight" = "800", "font-size" = "12px",
                                                 "color" = "#FFFFFF")))
    }
  })

  observe({
    p <- leafletProxy("map_dec") %>% removeControl("leg_supply")
    if (isTRUE(input$dec_supply)) {
      p %>% showGroup("supply") %>%
        addLegend("bottomleft", colors = unname(SUPPLY_COL), labels = unname(SUPPLY_LAB), title = "Offerta esistente",
                  opacity = 1, layerId = "leg_supply")
    } else hideGroup(p, "supply")
  })

  # luogo selezionato
  sel <- reactiveVal(NULL)
  observeEvent(dec_net(), { if (is.null(sel()) && nrow(dec_net())) sel(dec_net()$hex_id[1]) }, once = TRUE)

  select_hex <- function(id, fly = FALSE) {
    if (is.null(id) || !(id %in% hex_ids)) return()
    sel(id)
    if (fly) session$sendCustomMessage("flyTo", list(map = "map_dec", lat = hex_lonlat[id, 2], lng = hex_lonlat[id, 1], zoom = 15))
  }

  observe({
    id <- sel(); p <- leafletProxy("map_dec") %>% clearGroup("sel")
    req(id)
    p %>% addPolygons(data = hex_ll[hex_ll$hex_id == id, ], group = "sel", fill = FALSE, color = COL_INK, weight = 4,
                      options = pathOptions(interactive = FALSE))
  })

  observeEvent(input$map_dec_shape_click, select_hex(input$map_dec_shape_click$id))
  observeEvent(input$map_dec_marker_click, select_hex(sub("^nodo_", "", input$map_dec_marker_click$id), fly = TRUE))
  observeEvent(input$map_dec_click, {
    cl <- input$map_dec_click
    pt <- st_transform(st_sfc(st_point(c(cl$lng, cl$lat)), crs = 4326), st_crs(hex_master))
    hit <- st_intersects(pt, hex_master)[[1]]
    if (length(hit)) select_hex(hex_ids[hit[1]]) else showNotification("Il punto è fuori dall'area analizzata.", type = "message")
  })

  # ricerca indirizzo (Photon / OpenStreetMap)
  addr_res <- reactiveVal(list())
  observeEvent(input$addr_go, {
    q <- trimws(input$addr %||% "")
    if (!nzchar(q)) return(showNotification("Scrivi una via e, se vuoi, il civico.", type = "message"))
    if (!grepl("palermo", q, ignore.case = TRUE)) q <- paste(q, "Palermo")
    key <- tolower(q)
    res <- tryCatch({
      if (exists(key, envir = addr_cache, inherits = FALSE)) get(key, envir = addr_cache) else {
        url <- paste0("https://photon.komoot.io/api/?q=", URLencode(q, reserved = TRUE), "&limit=5&lat=38.12&lon=13.36")
        h <- curl::new_handle(timeout = 12, useragent = "PalermoLocationIntelligenceDSS/1.0")
        r <- curl::curl_fetch_memory(url, handle = h)
        if (r$status_code != 200) stop("Servizio di ricerca non disponibile.")
        f <- jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE)$features
        assign(key, f, envir = addr_cache); f
      }
    }, error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(res)) return()
    res <- Filter(function(f) {
      xy <- unlist(f$geometry$coordinates)[1:2]
      pt <- st_transform(st_sfc(st_point(xy), crs = 4326), st_crs(hex_master))
      length(st_intersects(pt, hex_master)[[1]]) > 0
    }, res)
    addr_res(res)
    if (!length(res)) showNotification("Nessun risultato nell'area analizzata.", type = "message")
    else if (length(res) == 1) locate(1)
  })
  output$addr_pick <- renderUI({
    r <- addr_res(); if (length(r) < 2) return(NULL)
    lab <- vapply(r, function(f) { a <- f$properties; paste(unique(unlist(a[c("name", "street", "housenumber")])), collapse = " ") }, "")
    selectInput("addr_choice", NULL, setNames(seq_along(r), lab), width = "260px")
  })
  locate <- function(i) {
    f <- addr_res()[[i]]; xy <- unlist(f$geometry$coordinates)[1:2]
    pt <- st_transform(st_sfc(st_point(xy), crs = 4326), st_crs(hex_master))
    hit <- st_intersects(pt, hex_master)[[1]]; req(length(hit))
    updateTextInput(session, "place_name", value = input$addr)
    select_hex(hex_ids[hit[1]], fly = TRUE)
  }
  observeEvent(input$addr_choice, locate(as.integer(input$addr_choice)), ignoreInit = TRUE)

  # scheda del luogo
  place_name <- reactiveVal(list())
  label_of <- function(id) { n <- place_name()[[id]]; if (!is.null(n) && nzchar(n)) n else unname(nome_di(id)) }

  output$place_card <- renderUI({
    id <- sel(); req(id)
    r <- md[match(id, md$hex_id), ]; sc <- SCENARI[[input$dec_scen]]
    net <- dec_net(); nodo <- match(id, net$hex_id)
    c_row <- cd[match(id, cd$hex_id), ]
    stato0 <- if (!is.na(nodo)) paste0("Nodo ", nodo, " della rete · posizione ", c_row[[sc$rank]], " nel ranking ", sc$label)
             else if (r$is_cand) paste0("Candidata · posizione ", c_row[[sc$rank]], " nel ranking ", sc$label)
             else "Fuori dallo screening: non entra nel ranking"
    stato <- paste0(id, " · ", stato0)
    tiles <- lapply(names(DIM), function(k) {
      v <- r[[DIM[[k]]$var]]
      div(class = "tile",
          chip(k, DIM[[k]]$col),
          div(class = "v", fmt(v, 2)),
          div(class = "bar", tags$span(style = paste0("width:", round(100 * v), "%; background:", DIM[[k]]$col, ";"))),
          div(class = "note", paste0("più alto del ", round(100 * v), "% delle microaree")))
    })
    tagList(
      div(style = "display:flex; justify-content:space-between; align-items:baseline;",
          tags$b(style = "font-size:17px;", label_of(id)),
          if (r$is_cand) chip(r$profilo, PROFILE_COL[[r$profilo]])),
      div(class = "note", stato),
      do.call(layout_columns, c(list(col_widths = c(3, 3, 3, 3)), tiles)),
      div(class = "note", "Percentile sulla città per ciascuna dimensione. Il ranking premia la combinazione delle quattro: un nodo può essere primo senza essere il massimo in ognuna."),
      tags$details(style = "margin-top:8px;", tags$summary("Dati di contesto"),
        tags$ul(class = "note",
          tags$li(paste("Posti letto autonomi entro 500 m:", fmt(r$posti_letto_autonoma_500m))),
          tags$li(paste("Destinazioni VISIT entro 500 m:", fmt(r$n_visit_poi_500m), "in", r$n_visit_family_500m, "famiglie")),
          tags$li(paste("Interfaccia di viaggio più vicina:", fmt(r$dist_travel_nearest_m), "m")),
          tags$li(paste("Corse AMAT entro 500 m:", fmt(r$corse_distinte_amat_500m))),
          tags$li(paste("Depositi automatici H24 entro 500 m:", fmt(r$n_supply_h24_500m))),
          tags$li(paste("Residenti nell'esagono:", fmt(r$popolazione_residente))),
          tags$li(paste("Canone OMI negozi:", fmt(r$canone_mq_centrale_commerciale, 2), "€/m² mese")))),
      div(class = "note", style = "margin-top:6px;", "Gli indicatori descrivono la microarea di 300 m, non il singolo immobile.")
    )
  })

  # confronto
  cmp <- reactiveValues(a = NULL, b = NULL)
  save_slot <- function(slot) {
    id <- sel(); req(id)
    nm <- trimws(input$place_name %||% "")
    if (nzchar(nm)) { l <- place_name(); l[[id]] <- nm; place_name(l) }
    cmp[[slot]] <- id
    showNotification(paste0(label_of(id), " salvato come ", toupper(slot)), type = "message")
  }
  observeEvent(input$save_a, save_slot("a"))
  observeEvent(input$save_b, save_slot("b"))

  output$compare <- renderUI({
    a <- cmp$a; b <- cmp$b
    if (is.null(a) || is.null(b)) return(div(class = "note", "Salva due luoghi per vedere il confronto."))
    ra <- md[match(a, md$hex_id), ]; rb <- md[match(b, md$hex_id), ]
    mc <- md[md$is_cand, ]
    riga <- function(lab, v, d = 2, chipcol = NULL) tags$tr(
      tags$td(if (!is.null(chipcol)) chip(lab, chipcol) else lab),
      tags$td(tags$b(fmt(ra[[v]], d))), tags$td(tags$b(fmt(rb[[v]], d))),
      tags$td(class = "note", fmt(mean(mc[[v]], na.rm = TRUE), d)), tags$td(class = "note", fmt(mean(md[[v]], na.rm = TRUE), d)))
    tags$table(class = "table table-sm", style = "font-size:13px;",
      tags$thead(tags$tr(tags$th(""), tags$th(paste("A ·", label_of(a))), tags$th(paste("B ·", label_of(b))),
                         tags$th(class = "note", "media candidati"), tags$th(class = "note", "media città"))),
      tags$tbody(
        riga("STAY", "pct_stay", 2, COL_STAY), riga("MOVE", "pct_move", 2, COL_MOVE_DARK),
        riga("VISIT", "pct_visit", 2, COL_VISIT), riga("ACCESS", "pct_access", 2, COL_ACCESS),
        riga("Posti letto entro 500 m", "posti_letto_autonoma_500m", 0),
        riga("Destinazioni entro 500 m", "n_visit_poi_500m", 0),
        riga("Corse AMAT entro 500 m", "corse_distinte_amat_500m", 0),
        riga("H24 entro 500 m", "n_supply_h24_500m", 0)))
  })

  # tabella
  dec_tab <- reactive({
    pool <- dec_pool(); sc <- SCENARI[[input$dec_scen]]; net <- dec_net()
    data.frame(
      Rank = pool[[sc$rank]],
      Nodo = ifelse(is.na(match(pool$hex_id, net$hex_id)), "", as.character(match(pool$hex_id, net$hex_id))),
      Luogo = unname(ifelse(is.na(hex_nome[pool$hex_id]), "—", hex_nome[pool$hex_id])),
      Microarea = pool$hex_id,
      Profilo = gsub("\\s+", "", pool$profilo_smv),
      STAY = pool$mcda_stay, MOVE = pool$mcda_move, VISIT = pool$mcda_visit, ACCESS = pool$mcda_access,
      Punteggio = pool[[sc$score]],
      `H24 entro 500 m` = pool$n_supply_h24_500m,
      `In Top 20 (scenari)` = paste0(pool$n_top20, "/4"),
      check.names = FALSE, stringsAsFactors = FALSE) -> tab
    if (isTRUE(input$tab_ctx)) tab <- cbind(tab, ctx_cols(pool$hex_id))
    if (identical(input$tab_mode, "net")) {
      tab <- tab[tab$Nodo != "", ]
      tab <- tab[order(as.integer(tab$Nodo)), ]
    }
    tab
  })

  # Dati di contesto della microarea (stessi valori della scheda del Territorio)
  ctx_cols <- function(ids, full = FALSE) {
    r <- md[match(ids, md$hex_id), ]
    out <- data.frame(
      `Posti letto entro 500 m` = r$posti_letto_autonoma_500m,
      `Interfaccia più vicina (m)` = round(r$dist_travel_nearest_m),
      `Destinazioni entro 500 m` = r$n_visit_poi_500m,
      `Corse AMAT entro 500 m` = r$corse_distinte_amat_500m,
      `Residenti` = round(r$popolazione_residente),
      `Densità (ab./km²)` = round(r$densita_residenti_km2),
      `Reddito medio CAP (€)` = round(r$reddito_medio_cap),
      `Canone OMI (€/m² mese)` = r$canone_mq_centrale_commerciale,
      check.names = FALSE, stringsAsFactors = FALSE)
    if (full) {
      im <- vapply(ids, function(id) which.min((travel_xy[, 1] - hex_xy[id, 1])^2 + (travel_xy[, 2] - hex_xy[id, 2])^2), 1L)
      out$`Interfaccia più vicina` <- travel_poi$nome_interfaccia[im]
      out$`Percentile STAY (città)` <- round(r$pct_stay, 3); out$`Percentile MOVE (città)` <- round(r$pct_move, 3)
      out$`Percentile VISIT (città)` <- round(r$pct_visit, 3); out$`Percentile ACCESS (città)` <- round(r$pct_access, 3)
      out$Latitudine <- round(hex_lonlat[ids, 2], 6); out$Longitudine <- round(hex_lonlat[ids, 1], 6)
    }
    out
  }

  output$dl_csv <- downloadHandler(
    filename = function() paste0("luoghi_", if (identical(input$tab_mode, "net")) "nodi" else "pool", "_", input$dec_scen, "_",
                                 input$dec_dist, "m_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) {
      tab <- dec_tab()
      base <- tab[, setdiff(names(tab), names(ctx_cols(character(0)))), drop = FALSE]
      out <- data.frame(Scenario = SCENARI[[input$dec_scen]]$label, `Distanza minima (m)` = input$dec_dist, base,
                        ctx_cols(tab$Microarea, full = TRUE), check.names = FALSE, stringsAsFactors = FALSE)
      for (k in c("STAY", "MOVE", "VISIT", "ACCESS", "Punteggio")) out[[k]] <- round(out[[k]], 3)
      con <- file(file, open = "w", encoding = "UTF-8"); on.exit(close(con))
      writeLines("\ufeff", con, sep = "")   # BOM: Excel riconosce gli accenti
      write.table(out, con, sep = ";", dec = ",", row.names = FALSE, na = "", qmethod = "double")
    })

  output$dec_table <- renderDT({
    input$main_tab   # ridisegna la tabella quando si torna sulla scheda
    datatable(dec_tab(), rownames = FALSE, selection = "single",
      options = list(pageLength = 10, dom = "tip", order = list(), scrollX = TRUE,
        language = list(info = "Righe _START_–_END_ di _TOTAL_", infoEmpty = "Nessuna riga",
                        paginate = list(previous = "Precedente", `next` = "Successiva"), zeroRecords = "Nessun risultato"))) %>%
      formatRound(c("STAY", "MOVE", "VISIT", "ACCESS"), digits = 2, dec.mark = ",", mark = ".") %>%
      formatRound("Punteggio", digits = 3, dec.mark = ",", mark = ".") %>%
      { if (isTRUE(input$tab_ctx)) formatRound(., "Canone OMI (€/m² mese)", digits = 2, dec.mark = ",", mark = ".") %>%
          formatRound(c("Posti letto entro 500 m", "Corse AMAT entro 500 m", "Residenti", "Densità (ab./km²)", "Reddito medio CAP (€)",
                        "Interfaccia più vicina (m)"), digits = 0, mark = ".") else . } %>%
      formatStyle("Nodo", target = "row", backgroundColor = styleEqual("", "transparent", default = "#EEF1FF")) %>%
      formatStyle("Nodo", fontWeight = "bold", color = COL_EB)
  }, server = FALSE)
  observeEvent(input$dec_table_rows_selected, {
    i <- input$dec_table_rows_selected
    if (length(i) == 1) select_hex(dec_tab()$Microarea[i], fly = TRUE)
  })
  for (o in c("dec_kpi", "dec_table", "place_card", "compare", "scr_detail", "dem_note", "ter_note"))
    outputOptions(output, o, suspendWhenHidden = FALSE)

  output$map_sint <- renderLeaflet({
    xy <- hex_lonlat[NET_BASE, , drop = FALSE]; cp <- competitor_poi
    h24 <- cd$n_supply_h24_500m[match(NET_BASE, cd$hex_id)] %in% c(0, NA)
    leaflet(options = leafletOptions(zoomControl = FALSE, attributionControl = TRUE, keyboard = FALSE)) %>%
      addProviderTiles(providers$OpenStreetMap.Mapnik) %>%
      fitBounds(min(xy[, 1]) - 0.01, min(xy[, 2]) - 0.008, max(xy[, 1]) + 0.01, max(xy[, 2]) + 0.008) %>%
      addCircles(lng = xy[, 1], lat = xy[, 2], radius = 500, color = "#FFFFFF", weight = 1.5, dashArray = "4 4",
                 fillColor = COL_EB, fillOpacity = 0.15) %>%
      addCircleMarkers(data = cp, radius = unname(SUPPLY_R[cp$tipo_supply]) * 0.8, weight = 1.5, color = "#3B1A00",
                       fillColor = unname(SUPPLY_COL[cp$tipo_supply]), fillOpacity = 1) %>%
      addCircleMarkers(lng = xy[, 1], lat = xy[, 2], radius = 12, weight = ifelse(h24, 2.5, 5), opacity = 1,
                       color = ifelse(h24, "#FFFFFF", "#FF6A00"), fillColor = COL_EB, fillOpacity = 1,
                       label = as.character(seq_along(NET_BASE)),
                       labelOptions = labelOptions(noHide = TRUE, direction = "center", textOnly = TRUE,
                                                   style = list("font-weight" = "800", "color" = "#FFFFFF"))) %>%
      addControl(NODE_LEGEND, position = "bottomright") %>%
      addLegend("bottomleft", colors = unname(SUPPLY_COL), labels = unname(SUPPLY_LAB), title = "Offerta esistente", opacity = 1)
  })
  outputOptions(output, "map_sint", suspendWhenHidden = FALSE)

  # ==========================================================
  # PERCORSO GUIDATO (per la discussione)
  # Ogni passo imposta scheda, controlli e inquadratura.
  # ==========================================================
  city <- list(map = NULL, s = bb[["ymin"]], w = bb[["xmin"]], n = bb[["ymax"]], e = bb[["xmax"]])
  fit <- function(map) session$sendCustomMessage("fitCity", modifyList(city, list(map = map)))
  dec_set <- function(scen = BASE$scenario, dist = BASE$spacing, n = BASE$nodes, supply = FALSE) {
    updateSelectInput(session, "dec_scen", selected = scen)
    updateRadioButtons(session, "dec_dist", selected = as.character(dist))
    updateSliderInput(session, "dec_n", value = n)
    updateSliderInput(session, "dec_pool", value = BASE$pool)
    updateSelectInput(session, "dec_prof", selected = "ALL")
    updateSelectInput(session, "dec_lens", selected = "all")
    updateCheckboxInput(session, "dec_supply", value = supply)
    updateCheckboxInput(session, "tab_ctx", value = FALSE)
  }
  ter_set <- function(v = "EMPTY", visit = FALSE, move = FALSE, supply = FALSE) {
    updateRadioButtons(session, "ter_var", selected = v)
    updateCheckboxInput(session, "ter_visit", value = visit)
    updateCheckboxInput(session, "ter_move", value = move)
    updateCheckboxInput(session, "ter_supply", value = supply)
  }
  dem_set <- function(k) { updateRadioButtons(session, "dem_mode", selected = "single"); updateRadioButtons(session, "dem_dim", selected = k) }

  to_top <- function() session$sendCustomMessage("scrollToEl", list(sel = NULL))
  to_cards <- function(delay = 300) session$sendCustomMessage("scrollToEl", list(sel = "#dec_cards", delay = delay))
  # inquadratura della rete (nodi della tesi + margine), non di tutta la città
  net_ll <- hex_lonlat[NET_BASE, , drop = FALSE]
  box_rete <- list(s = min(net_ll[, 2]) - 0.006, w = min(net_ll[, 1]) - 0.012,
                   n = max(net_ll[, 2]) + 0.006, e = max(net_ll[, 1]) + 0.012)
  fit_dec <- function() { to_top(); session$sendCustomMessage("fitCity", c(list(map = "map_dec"), box_rete)) }
  # Ogni passo: scheda (tab), elemento evidenziato dal pop-up (el, selettore CSS), titolo, testo, azione.
  SUPN <- table(factor(competitor_poi$tipo_supply, levels = names(SUPPLY_LAB)))
  SUPN_TXT <- paste0(SUPN[["AUTOMATICO_H24"]], " automatici H24, ", SUPN[["AUTOMATICO_NON_H24"]], " automatici non H24, ",
                     SUPN[["ASSISTITO"]], " assistiti e ", SUPN[["NON_VERIFICABILE"]], " non verificabili")
  PROF_N <- vapply(names(PROFILE_COL), function(k) sum(md$is_cand & md$profilo == k), 0)
  PROF_TXT <- paste0(PROF_N[1], " con tutti e tre i bisogni, ", sum(PROF_N[2:4]), " con due, ", sum(PROF_N[5:7]), " con uno solo")
  hi <- function(k) md[[DIM[[k]]$high]] %in% TRUE
  N_SM <- sum(hi("STAY") & hi("MOVE")); N_ALL <- sum(hi("STAY") & hi("MOVE") & hi("VISIT") & hi("ACCESS"))
  nodi_h24 <- nomi_elenco(unname(hex_nome[NET_BASE[!(H24_BASE %in% c(0, NA))]]))
  dem_anim <- function(k) {
    dem_set(k); updateRadioButtons(session, "dem_scale", selected = "ind")
    i0 <- isolate(tour_i())
    step <- function(v) function() if (isolate(tour_i()) == i0) updateRadioButtons(session, "dem_scale", selected = v)
    later::later(step("pct"), 2.2); later::later(step("high"), 4.4)
  }
  TF_IND <- list(STAY = "posti letto in ricettività autonoma entro 500 m",
                MOVE = "distanza dalle interfacce di viaggio, per tipologia",
                VISIT = "destinazioni entro 500 m: intensità e varietà delle sei famiglie",
                ACCESS = "corse del trasporto pubblico alle fermate entro 500 m")
  TOUR <- list(
    list(tab = "Panoramica", el = "#ov_problem", light = TRUE, t = "Il problema",
         x = "Un servizio nuovo non ha storico, clienti né ricerche di mercato. Eppure bisogna decidere dove aprire.",
         f = function() NULL),
    list(tab = "Panoramica", el = "#ov_case", light = TRUE, t = "Il caso studio",
         x = "Uno smart locker per oggetti personali a Palermo: nessun cliente, nessuno storico. Dove apriamo i primi nodi?",
         f = function() NULL),
    list(tab = "Panoramica", el = "#ov_data", light = TRUE, t = "I dati raccolti per il caso",
         x = paste0("Per rispondere abbiamo raccolto ", length(FONTI_TAB) - 1, " fonti pubbliche: residenti, redditi, affitti, ricettività, trasporti, destinazioni, offerta esistente. Ora le riuniamo in ogni esagono."),
         f = function() NULL),
    list(tab = "1 · Territorio", el = "#ter_btns", t = "Passo 1 · Mappiamo la città",
         x = "Palermo in 2.254 esagoni da 300 m: il prototipo di Digital Twin territoriale. Residenti, redditi, affitti, destinazioni, interfacce di viaggio, trasporto pubblico, ricettività, depositi: fonti prima frammentate, ora nello stesso esagono. Clicca un esagono per la sua scheda.",
         f = function() { ter_set("EMPTY"); fit("map_ter") }),
    list(tab = "1 · Territorio", el = "#ter_visit", t = "Dove si va, da dove si arriva",
         x = "150 destinazioni urbane in sei famiglie (cultura, spettacolo, parchi, mare, mercati, commercio) e 54 interfacce di viaggio: ferrovia, porto, navette per l'aeroporto, bus interurbani. Fonti: Comune di Palermo, OpenStreetMap, operatori di trasporto.",
         f = function() { leafletProxy("map_ter") %>% clearPopups(); ter_set("EMPTY", visit = TRUE, move = TRUE); fit("map_ter") }),
    list(tab = "2 · Domanda", full = list(k = "Dal territorio alla domanda", h = "Come si legge la domanda, se nessuno ha ancora usato il servizio?",
           b = paste0("<p class='tf-lead'>Non cerchiamo segmenti di clienti, ma <b>situazioni d'uso</b>: i momenti in cui qualcuno ha oggetti con sé e vorrebbe lasciarli. Ne abbiamo individuate tre, i <b>gap</b>, più una condizione.</p>", paste0("<div class='tf-dims'>", paste0(vapply(c("STAY", "MOVE", "VISIT"), function(k) paste0("<div class='tf-d' style='border-top:6px solid ", DIM[[k]]$col, "'><b style='color:", DIM[[k]]$col, "'>", k, "</b><span>", DIM[[k]]$sotto, "</span><p>", DIM[[k]]$testo, "</p><div class='tf-ind'><em>Indicatore</em>", TF_IND[[k]], "</div></div>"), ""), collapse = ""), "</div><div class='tf-acc' style='border-left:6px solid ", DIM$ACCESS$col, "'><b style='color:", DIM$ACCESS$col, "'>ACCESS</b> &middot; la condizione abilitante. ", DIM$ACCESS$testo, " <span class='tf-ind2'><em>Indicatore</em> ", TF_IND$ACCESS, "</span></div>"), "<p class='tf-foot'>Ogni indicatore diventa un punteggio percentile sulla città (0&ndash;1); &laquo;alto&raquo; = nel 20% più alto.</p>")),
         t = "Passo 2 · Dal territorio alla domanda", x = "Tre situazioni d'uso e una condizione: STAY, MOVE, VISIT e ACCESS.", f = function() dem_set("STAY")),
    list(tab = "2 · Domanda", el = "#dem_formula", t = "STAY · dove si dorme",
         x = paste0("Posti letto autonomi entro 500 m \u2192 percentile \u2192 esagoni alti: da ", sub("≥ ", "", DEM_SOGLIA$STAY), ", ", fmt(sum(md$stay_high %in% TRUE)), " esagoni."),
         f = function() dem_anim("STAY")),
    list(tab = "2 · Domanda", el = "#dem_formula", t = "MOVE · dove si arriva e si parte",
         x = paste0("Distanza dalle interfacce di viaggio \u2192 percentile \u2192 esagoni alti: il 20% più vicino, entro ", sub("20% più vicino, entro ", "", DEM_SOGLIA$MOVE), ", ", fmt(sum(md$move_high %in% TRUE)), " esagoni."),
         f = function() dem_anim("MOVE")),
    list(tab = "2 · Domanda", el = "#dem_formula", t = "VISIT · dove si vive la città",
         x = paste0("Destinazioni entro 500 m \u2192 percentile \u2192 esagoni alti: basta una destinazione, ", fmt(sum(md$visit_high %in% TRUE)), " esagoni."),
         f = function() dem_anim("VISIT")),
    list(tab = "2 · Domanda", el = "#dem_formula", t = "ACCESS · la condizione abilitante",
         x = paste0("Corse del trasporto pubblico entro 500 m \u2192 percentile \u2192 esagoni alti: da ", sub("≥ ", "", DEM_SOGLIA$ACCESS), ", ", fmt(N_ACC), " esagoni."),
         f = function() dem_anim("ACCESS")),
    list(tab = "3 · Screening", full = list(k = "Dalla domanda alle zone", h = "Quali microaree meritano un nodo?",
           b = paste0("<p class='tf-lead'>Una regola in due passi, uguale per tutte le microaree: prima la condizione, poi i bisogni.</p>",
                      "<div class='tf-rule'><span class='c' style='background:", DIM$ACCESS$col, "'>ACCESS alto</span><span class='op'>E</span><span class='par'>(</span>",
                      "<span class='c' style='background:", DIM$STAY$col, "'>STAY alto</span><span class='op'>O</span>",
                      "<span class='c' style='background:", DIM$MOVE$col, ";color:#1F2A05'>MOVE alto</span><span class='op'>O</span>",
                      "<span class='c' style='background:", DIM$VISIT$col, "'>VISIT presente</span><span class='par'>)</span></div>",
                      "<p class='tf-foot'><b>Alto</b> = punteggio percentile nel 20% più alto della città (P80). <b>VISIT presente</b> = almeno una destinazione entro 500 m.<br>",
                      "La microarea che soddisfa la regola diventa <b>candidata</b>: le vediamo sulla mappa.</p>")),
         t = "Dalla domanda alle zone", x = "La regola di selezione: ACCESS alto e almeno un bisogno forte.", f = function() updateRadioButtons(session, "scr_stage", selected = "access")),
    list(tab = "3 · Screening", el = "#map_scr", t = "Passo 3 · Prima condizione: raggiungibile",
         x = paste0("Lo screening parte dall'accessibilità: teniamo le microaree con ACCESS nel 20% più alto della città. Ne restano ", fmt(N_ACC), " su 2.254."),
         f = function() { updateRadioButtons(session, "scr_stage", selected = "access"); fit("map_scr") }),
    list(tab = "3 · Screening", el = "#map_scr", t = "Poi, almeno un bisogno forte",
         x = paste0("Tra queste, quelle con STAY o MOVE nel 20% più alto, o con almeno una destinazione VISIT: ", fmt(N_CAND), " candidate (",
                    fmt(PCT_CAND, 1), "%). Il colore dice quali bisogni si sommano."),
         f = function() { updateRadioButtons(session, "scr_stage", selected = "cand"); updateCheckboxInput(session, "scr_profiles", value = TRUE); fit("map_scr") }),
    list(tab = "4 · Decisione", full = list(k = "Dalle zone alla rete", h = "Non il punto migliore: la combinazione migliore.",
           b = paste0("<div class='tf-two'><div><div class='tf-n'>1 &middot; Ranking multicriterio</div>",
                      "<div class='tf-eq'>Punteggio = <i>w<sub>S</sub></i>&middot;STAY + <i>w<sub>M</sub></i>&middot;MOVE + <i>w<sub>V</sub></i>&middot;VISIT + <i>w<sub>A</sub></i>&middot;ACCESS</div>",
                      "<p>Somma pesata delle quattro dimensioni normalizzate; i pesi sommano a 1 e li sceglie il decisore. Quattro scenari: Bilanciato, Accommodation, Transit, Destinazioni urbane.</p></div>",
                      "<div><div class='tf-n'>2 &middot; Composizione della rete</div>",
                      "<div class='tf-eq'>scorri la graduatoria &rarr; accetta se dista &ge; <i>d</i> dai nodi già scelti</div>",
                      "<p>Si parte dalla prima microarea e si aggiungono nodi finché la rete è completa: la distanza minima evita nodi che si sovrappongono.</p></div></div>",
                      "<p class='tf-foot'>Pesi, distanza e numero di nodi si cambiano in dashboard: i risultati li vediamo lì.</p>")),
         t = "Dalle zone alla rete", x = "Il metodo: ranking multicriterio, poi composizione della rete con una distanza minima.", f = function() NULL),
    list(tab = "4 · Decisione", el = "#map_dec", t = "Passo 4 · Decidiamo secondo le priorità",
         x = "La classifica segue le priorità del decisore; la rete la scorre e tiene i migliori candidati a una distanza minima di 800 m: 10 nodi. I cerchi indicano 500 m a piedi.",
         f = function() { dec_set(); fit_dec() }),
    list(tab = "4 · Decisione", el = "#dec_kpi .kpi-row", t = "Cosa raggiunge la rete",
         x = paste0("Entro 500 m da almeno un nodo: il ", fmt(COV$base$pl), "% dei posti letto autonomi della città, ", COV$base$visit,
                    " delle 150 destinazioni e ", COV$base$move, " delle 54 interfacce di viaggio. ", COV$base$noh24, " nodi su 10 non hanno un deposito H24 vicino."),
         f = function() { dec_set(supply = TRUE); fit_dec() }),
    list(tab = "4 · Decisione", el = "#dec_scen", t = "Le priorità le sceglie il decisore",
         x = paste0("Più peso alle destinazioni urbane: ", SHARED$visitor, " nodi su 10 restano gli stessi. Il nucleo della rete è robusto."),
         f = function() { dec_set("visitor", supply = TRUE); fit_dec() }),
    list(tab = "4 · Decisione", el = "#compare", t = "Due luoghi a confronto",
         x = paste0("Nodo 1 e nodo ", CMP_B, ": domanda simile, ma il nodo 1 ha già ", H24_BASE[1],
                    " depositi H24 entro 500 m, il nodo ", CMP_B, " nessuno."),
         f = function() {
           dec_set(supply = TRUE)
           cmp$a <- NET_BASE[1]; cmp$b <- NET_BASE[CMP_B]
           l <- place_name(); l[[NET_BASE[1]]] <- paste0("Nodo 1 · ", hex_nome[NET_BASE[1]])
           l[[NET_BASE[CMP_B]]] <- paste0("Nodo ", CMP_B, " · ", hex_nome[NET_BASE[CMP_B]]); place_name(l)
           select_hex(NET_BASE[CMP_B]); to_cards()
         }),
    list(tab = "5 · Sintesi", el = ".sint-tab", t = "Rete e depositi esistenti, insieme",
         x = paste0("Posti letto raggiunti dal ", fmt(SUP$h24$pl), "% al ", fmt(SUP$insieme$pl), "%, interfacce di viaggio da ",
                    SUP$h24$move, " a ", SUP$insieme$move, ". La rete completa l'offerta automatica di oggi."),
         f = function() { dec_set(); to_top() }),
    list(tab = "5 · Sintesi", el = "#sint_proof", t = "La prova",
         x = paste0("Senza usare i dati dei concorrenti, il modello indica zone in cui si trovano già ", SUP$in_cand, " dei ", SUP$n,
                    " depositi: un segnale di coerenza con il mercato, non di successo commerciale."),
         f = function() NULL),
    list(tab = "5 · Sintesi", el = "#ov_forwho", t = "Per chi, e perché Luoghi",
         x = "Dati aperti, metodo replicabile, decisione trasparente: per imprese e pubbliche amministrazioni. La piattaforma non decide al posto tuo: rende la scelta argomentata.",
         f = function() NULL)
  )

  tour_i <- reactiveVal(0)
  tour_go <- function(i) {
    i <- max(1, min(length(TOUR), i)); tour_i(i)
    st <- TOUR[[i]]
    st$f()
    nav_select("main_tab", st$tab)
    session$sendCustomMessage("tourOn", TRUE)
    session$sendCustomMessage("tourFull", if (is.null(st$full)) list(on = FALSE) else list(on = TRUE, k = st$full$k, h = st$full$h, b = st$full$b))
    session$sendCustomMessage("tourTarget", list(sel = st$el %||% "", light = isTRUE(st$light)))
  }
  tour_stop <- function() { tour_i(0); session$sendCustomMessage("tourFull", list(on = FALSE)); session$sendCustomMessage("tourOn", FALSE) }
  observeEvent(input$tour_start, tour_go(1))
  observeEvent(input$go_tour, tour_go(1))
  observeEvent(input$go_tour2, tour_go(1))
  observeEvent(input$tour_next, if (tour_i() < length(TOUR)) tour_go(tour_i() + 1) else tour_stop())
  observeEvent(input$tour_prev, tour_go(tour_i() - 1))
  observeEvent(input$tour_stop, tour_stop())
  observeEvent(input$tour_key, {
    if (tour_i() == 0) return()
    switch(input$tour_key,
           "next" = if (tour_i() < length(TOUR)) tour_go(tour_i() + 1) else tour_stop(),
           "prev" = tour_go(tour_i() - 1),
           "stop" = tour_stop())
  })
  output$tour_text <- renderUI({
    i <- tour_i(); req(i > 0); st <- TOUR[[i]]
    tagList(div(class = "tb-step", paste0("Demo · ", i, " / ", length(TOUR))),
            div(class = "tb-title", st$t), div(class = "tb-text", st$x),
            div(class = "tour-dots", lapply(seq_along(TOUR), function(k) tags$span(class = if (k <= i) "on" else NULL))))
  })
  outputOptions(output, "tour_text", suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
