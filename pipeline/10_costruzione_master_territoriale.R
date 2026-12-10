# ============================================================
# 10_costruzione_master_territoriale.R
#
# LOCATION INTELLIGENCE PALERMO
# Costruzione del master territoriale integrato
#
# PRINCIPIO
# - una riga = un esagono;
# - chiave univoca = hex_id;
# - 2.254 esagoni attesi;
# - nessuna nuova trasformazione sostanziale;
# - nessuna normalizzazione;
# - nessun peso;
# - nessuno score sintetico;
# - nessuna imputazione dei valori mancanti.
#
# OUTPUT
# - data/processed/hex_master_300m_palermo.rds
# - data/processed/hex_master_300m_palermo.geojson
# - outputs/tables/hex_master_300m_palermo.xlsx
# - outputs/tables/tab_6_master_copertura.csv
#
# Il file Excel contiene:
# - hex_master
# - dizionario_variabili
# - qc_layer
# - qc_missing
# ============================================================


# ============================================================
# 0 — PACCHETTI E CARTELLE
# ============================================================

library(dplyr)
library(sf)
library(openxlsx)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# 1 — GRIGLIA BASE
# ============================================================

hex_grid <- readRDS(
  "data/processed/hex_grid_300m_palermo.rds"
)

stopifnot(
  inherits(hex_grid, "sf"),
  "hex_id" %in% names(hex_grid),
  nrow(hex_grid) == 2254,
  n_distinct(hex_grid$hex_id) == 2254,
  st_crs(hex_grid)$epsg == 32633
)

cat("\n============================================\n")
cat("10 — COSTRUZIONE MASTER TERRITORIALE\n")
cat("============================================\n")

cat(
  "\nEsagoni base:", nrow(hex_grid),
  "\nhex_id univoci:", n_distinct(hex_grid$hex_id),
  "\nCRS:", st_crs(hex_grid)$epsg,
  "\n"
)


# ============================================================
# 2 — CARICAMENTO DEI LAYER DEFINITIVI
# ============================================================

# POPOLAZIONE
hex_demografia <- readRDS(
  "data/processed/hex_demografia_300m_palermo.rds"
)

# CONTESTO SOCIOECONOMICO
hex_socioeconomico <- readRDS(
  "data/processed/hex_socioeconomico_300m_palermo.rds"
)

# MOVE
hex_travel <- readRDS(
  "data/processed/hex_travel_transit_300m_palermo.rds"
)

# STAY
hex_accommodation <- readRDS(
  "data/processed/hex_accommodation_300m_palermo.rds"
)

# ACCESS
hex_accessibilita <- readRDS(
  "data/processed/hex_accessibilita_amat_300m_palermo.rds"
)

# VISIT — VERSIONE DEFINITIVA
hex_visit <- readRDS(
  "data/processed/hex_visit_final_300m_palermo.rds"
)

# COMPETITOR — VERSIONE DEFINITIVA
hex_competition <- readRDS(
  "data/processed/hex_competition_300m_palermo.rds"
)

# OMI
hex_omi <- readRDS(
  "data/processed/hex_omi_context_300m_palermo.rds"
)


# ============================================================
# 3 — INVENTARIO DEI LAYER
# ============================================================

layers <- list(
  popolazione = hex_demografia,
  socioeconomico = hex_socioeconomico,
  move = hex_travel,
  stay = hex_accommodation,
  access = hex_accessibilita,
  visit = hex_visit,
  competitor = hex_competition,
  omi = hex_omi
)

qc_layers <- bind_rows(
  lapply(
    names(layers),
    function(nome_layer) {
      
      obj <- layers[[nome_layer]]
      
      tibble(
        layer = nome_layer,
        n_righe = nrow(obj),
        n_hex_id = n_distinct(obj$hex_id),
        duplicati_hex_id =
          nrow(obj) - n_distinct(obj$hex_id),
        n_colonne = ncol(obj),
        epsg =
          if (inherits(obj, "sf")) {
            st_crs(obj)$epsg
          } else {
            NA_integer_
          }
      )
    }
  )
)

cat("\n--- QC STRUTTURA LAYER ---\n")
print(qc_layers)


# ============================================================
# 4 — QC BLOCCANTE: 2.254 ESAGONI
# ============================================================

# Ogni layer territoriale deve conservare l'intera griglia.
# Eventuali informazioni non disponibili devono comparire
# come NA nelle variabili, non come perdita dell'esagono.

stopifnot(
  all(qc_layers$n_righe == 2254),
  all(qc_layers$n_hex_id == 2254),
  all(qc_layers$duplicati_hex_id == 0)
)


# ============================================================
# 5 — QC COPERTURA HEX_ID
# ============================================================

grid_ids <- hex_grid$hex_id

qc_copertura <- bind_rows(
  lapply(
    names(layers),
    function(nome_layer) {
      
      ids <- layers[[nome_layer]]$hex_id
      
      tibble(
        layer = nome_layer,
        
        hex_presenti =
          sum(grid_ids %in% ids),
        
        hex_mancanti =
          sum(!grid_ids %in% ids),
        
        hex_extra =
          sum(!ids %in% grid_ids)
      )
    }
  )
)

cat("\n--- QC COPERTURA HEX_ID ---\n")
print(qc_copertura)

stopifnot(
  all(qc_copertura$hex_presenti == 2254),
  all(qc_copertura$hex_mancanti == 0),
  all(qc_copertura$hex_extra == 0)
)

write.csv(
  qc_copertura,
  "outputs/tables/tab_6_master_copertura.csv",
  row.names = FALSE
)


# ============================================================
# 6 — FUNZIONI DI SUPPORTO
# ============================================================

# La geometria viene mantenuta esclusivamente dalla griglia base.

drop_geom <- function(x) {
  
  if (inherits(x, "sf")) {
    x <- st_drop_geometry(x)
  }
  
  x
}


# Aggiunge esclusivamente le colonne non ancora presenti.
# hex_id rimane la chiave di join.
#
# In questo modo si evitano colonne duplicate .x / .y.

add_new_columns <- function(master, layer) {
  
  layer <- drop_geom(layer)
  
  nuove_colonne <- setdiff(
    names(layer),
    names(master)
  )
  
  if (length(nuove_colonne) == 0) {
    return(master)
  }
  
  layer_join <- layer %>%
    select(
      hex_id,
      all_of(nuove_colonne)
    )
  
  left_join(
    master,
    layer_join,
    by = "hex_id"
  )
}


# ============================================================
# 7 — QC NOMI DI VARIABILE DUPLICATI
# ============================================================

column_sources <- bind_rows(
  lapply(
    names(layers),
    function(nome_layer) {
      
      tibble(
        layer = nome_layer,
        variabile =
          names(
            drop_geom(
              layers[[nome_layer]]
            )
          )
      )
    }
  )
)

duplicate_columns <- column_sources %>%
  filter(
    variabile != "hex_id"
  ) %>%
  count(
    variabile,
    sort = TRUE
  ) %>%
  filter(
    n > 1
  )

cat("\n--- VARIABILI PRESENTI IN PIÙ LAYER ---\n")
print(duplicate_columns)


# ============================================================
# 8 — COSTRUZIONE DEL MASTER
# ============================================================

hex_master <- hex_grid

# POPOLAZIONE
hex_master <- add_new_columns(
  hex_master,
  hex_demografia
)

# CONTESTO SOCIOECONOMICO
hex_master <- add_new_columns(
  hex_master,
  hex_socioeconomico
)

# MOVE
hex_master <- add_new_columns(
  hex_master,
  hex_travel
)

# STAY
hex_master <- add_new_columns(
  hex_master,
  hex_accommodation
)

# ACCESS
hex_master <- add_new_columns(
  hex_master,
  hex_accessibilita
)

# VISIT
hex_master <- add_new_columns(
  hex_master,
  hex_visit
)

# COMPETITOR
hex_master <- add_new_columns(
  hex_master,
  hex_competition
)

# OMI
hex_master <- add_new_columns(
  hex_master,
  hex_omi
)


# ============================================================
# 9 — QC STRUTTURA DEL MASTER
# ============================================================

cat("\n--- MASTER TERRITORIALE ---\n")

cat(
  "Righe:", nrow(hex_master),
  "\nEsagoni univoci:",
  n_distinct(hex_master$hex_id),
  "\nColonne:", ncol(hex_master),
  "\nCRS:", st_crs(hex_master)$epsg,
  "\n"
)

stopifnot(
  inherits(hex_master, "sf"),
  nrow(hex_master) == 2254,
  n_distinct(hex_master$hex_id) == 2254,
  !anyDuplicated(hex_master$hex_id),
  st_crs(hex_master)$epsg == 32633
)


# ============================================================
# 10 — QC VARIABILI CHIAVE
# ============================================================

variabili_chiave <- c(
  
  # POPOLAZIONE
  "popolazione_residente",
  
  # CONTESTO SOCIOECONOMICO
  "reddito_medio_cap",
  
  # MOVE
  "dist_rail_m",
  "dist_port_m",
  "dist_airport_bus_m",
  "dist_bus_interurbano_m",
  
  # STAY
  "posti_letto_autonoma_500m",
  
  # ACCESS
  "dist_amat_nearest_m",
  "corse_distinte_amat_500m",
  
  # VISIT
  "dist_cultura_heritage_m",
  "dist_spettacolo_m",
  "dist_urban_leisure_m",
  "dist_mare_costa_m",
  "dist_mercati_storici_m",
  "dist_retail_destination_m",
  "visit_500m",
  
  # COMPETITOR
  "n_supply_h24_500m",
  "n_supply_auto_non_h24_500m",
  "n_supply_assistito_500m",
  "n_supply_non_verificabile_500m",
  "dist_supply_h24_nearest_m",
  "dist_supply_verified_nearest_m",
  "supply_incerto_500m",
  
  # OMI
  "canone_mq_centrale_commerciale"
)

qc_variabili_chiave <- tibble(
  variabile = variabili_chiave,
  presente =
    variabili_chiave %in%
    names(hex_master)
)

cat("\n--- VARIABILI CHIAVE ---\n")
print(qc_variabili_chiave)

if (any(!qc_variabili_chiave$presente)) {
  
  cat("\nERRORE — variabili chiave mancanti:\n")
  
  print(
    qc_variabili_chiave %>%
      filter(!presente)
  )
  
  stop(
    "Il master non contiene tutte le variabili chiave attese."
  )
}


# ============================================================
# 11 — PROFILO DEI MISSING
# ============================================================

qc_missing <- bind_rows(
  lapply(
    variabili_chiave,
    function(v) {
      
      tibble(
        variabile = v,
        
        n_validi =
          sum(
            !is.na(
              hex_master[[v]]
            )
          ),
        
        n_na =
          sum(
            is.na(
              hex_master[[v]]
            )
          ),
        
        pct_na =
          round(
            mean(
              is.na(
                hex_master[[v]]
              )
            ) * 100,
            2
          )
      )
    }
  )
)

cat("\n--- MISSING VARIABILI CHIAVE ---\n")
print(qc_missing, n = Inf)


# ============================================================
# 12 — CONTROLLO VALORI INFINITI
# ============================================================

master_df <- st_drop_geometry(
  hex_master
)

numeric_vars <- names(master_df)[
  vapply(
    master_df,
    is.numeric,
    logical(1)
  )
]

qc_infiniti <- tibble(
  variabile = numeric_vars,
  
  n_infiniti = vapply(
    numeric_vars,
    function(v) {
      
      sum(
        is.infinite(
          master_df[[v]]
        ),
        na.rm = TRUE
      )
    },
    numeric(1)
  )
) %>%
  filter(
    n_infiniti > 0
  )

cat("\n--- VALORI INFINITI ---\n")

if (nrow(qc_infiniti) == 0) {
  
  cat("Nessun valore infinito rilevato.\n")
  
} else {
  
  print(qc_infiniti)
  
  stop(
    "Sono presenti valori infiniti nel master."
  )
}


# ============================================================
# 13 — INVENTARIO DELLE VARIABILI
# ============================================================

inventario_variabili <- tibble(
  ordine =
    seq_along(
      names(master_df)
    ),
  
  variabile =
    names(master_df)
)

cat("\n--- INVENTARIO MASTER ---\n")
print(inventario_variabili, n = Inf)


# ============================================================
# 14 — METADATI DEL DIZIONARIO
# ============================================================

# Il dizionario documenta il significato delle variabili
# del Digital Twin.
#
# Le descrizioni vengono attribuite:
# 1. manualmente alle variabili analitiche principali;
# 2. automaticamente, tramite regole semantiche, alle variabili
#    tecniche e di supporto.
#
# Nessuna modifica viene apportata ai dati del master.


# ------------------------------------------------------------
# 14.1 — Modulo di provenienza
# ------------------------------------------------------------

get_modulo_variabile <- function(v) {
  
  if (v %in% names(drop_geom(hex_grid))) {
    return("BASE SPAZIALE")
  }
  
  for (nome_layer in names(layers)) {
    
    if (
      v %in%
      names(
        drop_geom(
          layers[[nome_layer]]
        )
      )
    ) {
      
      return(
        toupper(nome_layer)
      )
    }
  }
  
  return("ALTRO")
}


# ------------------------------------------------------------
# 14.2 — Unità di misura
# ------------------------------------------------------------

get_unita_misura <- function(v) {
  
  # Identificativi e classificazioni
  if (
    grepl(
      "(^hex_id$|_id$|^cap_|^zona_|profilo|classe|qc_|categoria|tipo)",
      v,
      ignore.case = TRUE
    )
  ) {
    return("categoria / codice")
  }
  
  # Variabili logiche
  if (
    is.logical(master_df[[v]]) ||
    grepl(
      "(^is_|^has_|_flag$|_presente$|_incerto_|^visit_)",
      v,
      ignore.case = TRUE
    )
  ) {
    return("booleano (TRUE/FALSE)")
  }
  
  # Distanze
  if (
    grepl(
      "(^dist_|_distance_|_m$)",
      v,
      ignore.case = TRUE
    )
  ) {
    return("metri")
  }
  
  # Quote / percentuali
  if (
    grepl(
      "(^quota_|_quota_|^share_|_share$)",
      v,
      ignore.case = TRUE
    )
  ) {
    return("quota 0–1")
  }
  
  if (
    grepl(
      "(^pct_|_pct_|percent)",
      v,
      ignore.case = TRUE
    )
  ) {
    return("percentuale (%)")
  }
  
  # Popolazione
  if (
    grepl(
      "(popolazione|residenti)",
      v,
      ignore.case = TRUE
    )
  ) {
    return("persone")
  }
  
  # Posti letto
  if (
    grepl(
      "posti_letto",
      v,
      ignore.case = TRUE
    )
  ) {
    return("posti letto")
  }
  
  # Conteggi
  if (
    grepl(
      "(^n_|_count$|conteggio|fermate|corse_distinte|linee_distinte)",
      v,
      ignore.case = TRUE
    )
  ) {
    return("numero")
  }
  
  # Reddito
  if (
    grepl(
      "reddito",
      v,
      ignore.case = TRUE
    )
  ) {
    return("euro")
  }
  
  # OMI
  if (
    grepl(
      "(canone|locazione)",
      v,
      ignore.case = TRUE
    )
  ) {
    return("euro/m²/mese")
  }
  
  # Area
  if (
    grepl(
      "(^area_|_area_|area_m2)",
      v,
      ignore.case = TRUE
    )
  ) {
    return("m²")
  }
  
  # Coordinate
  if (
    grepl(
      "(^lat$|latitude)",
      v,
      ignore.case = TRUE
    )
  ) {
    return("gradi decimali")
  }
  
  if (
    grepl(
      "(^lon$|longitude)",
      v,
      ignore.case = TRUE
    )
  ) {
    return("gradi decimali")
  }
  
  # Default
  return("adimensionale / categoria")
}


# ------------------------------------------------------------
# 14.3 — Tipo di variabile
# ------------------------------------------------------------

get_tipo_variabile <- function(v) {
  
  x <- master_df[[v]]
  
  if (is.logical(x)) {
    return("logica")
  }
  
  if (is.numeric(x)) {
    
    if (
      grepl(
        "(^n_|popolazione|posti_letto|fermate|corse|linee)",
        v,
        ignore.case = TRUE
      )
    ) {
      return("conteggio")
    }
    
    return("numerica continua")
  }
  
  if (is.character(x) || is.factor(x)) {
    return("categorica / testuale")
  }
  
  return(
    paste(
      class(x),
      collapse = " / "
    )
  )
}


# ------------------------------------------------------------
# 14.4 — Descrizioni manuali delle variabili principali
# ------------------------------------------------------------

descrizioni_manual <- c(
  
  # BASE SPAZIALE
  hex_id =
    "Identificativo univoco dell'esagono della griglia territoriale",
  
  quota_area_cella =
    paste(
      "Quota dell'esagono teorico ricadente nel territorio",
      "comunale dopo il clipping sul perimetro di analisi"
    ),
  
  cella_bordo =
    paste(
      "Indicatore dell'esagono parzialmente ritagliato",
      "dal confine del territorio comunale"
    ),
  
  # POPOLAZIONE
  popolazione_residente =
    paste(
      "Popolazione residente attribuita all'esagono",
      "mediante allocazione areale dalle sezioni censuarie"
    ),
  
  # SOCIOECONOMICO
  cap_prevalente =
    paste(
      "CAP prevalente attribuito all'esagono",
      "sulla base dei civici georiferiti"
    ),
  
  qc_cap_hex =
    "Esito del controllo di qualità nell'attribuzione del CAP all'esagono",
  
  reddito_medio_cap =
    paste(
      "Reddito complessivo medio associato",
      "al CAP prevalente dell'esagono"
    ),
  
  # MOVE
  dist_rail_m =
    "Distanza dalla più vicina interfaccia ferroviaria",
  
  dist_port_m =
    "Distanza dalla più vicina interfaccia portuale",
  
  dist_airport_bus_m =
    paste(
      "Distanza dalla più vicina fermata",
      "del collegamento bus aeroportuale"
    ),
  
  dist_bus_interurbano_m =
    "Distanza dal più vicino terminal bus interurbano",
  
  # STAY
  posti_letto_autonoma_300m =
    "Posti letto in ricettività autonoma entro 300 m",
  
  posti_letto_autonoma_500m =
    "Posti letto in ricettività autonoma entro 500 m",
  
  posti_letto_autonoma_800m =
    "Posti letto in ricettività autonoma entro 800 m",
  
  # ACCESS
  dist_amat_nearest_m =
    "Distanza dalla più vicina fermata AMAT",
  
  n_fermate_amat_500m =
    "Numero di fermate AMAT entro 500 m",
  
  corse_distinte_amat_300m =
    "Numero di corse GTFS AMAT distinte accessibili entro 300 m",
  
  corse_distinte_amat_500m =
    "Numero di corse GTFS AMAT distinte accessibili entro 500 m",
  
  corse_distinte_amat_800m =
    "Numero di corse GTFS AMAT distinte accessibili entro 800 m",
  
  linee_distinte_amat_500m =
    "Numero di linee AMAT distinte accessibili entro 500 m",
  
  # VISIT
  dist_cultura_heritage_m =
    "Distanza dalla più vicina destinazione Cultura e patrimonio",
  
  dist_spettacolo_m =
    "Distanza dalla più vicina destinazione Spettacolo",
  
  dist_urban_leisure_m =
    paste(
      "Distanza dalla più vicina destinazione",
      "Parchi e spazi verdi urbani"
    ),
  
  dist_mare_costa_m =
    "Distanza dalla più vicina destinazione Mare e costa",
  
  dist_mercati_storici_m =
    "Distanza dal più vicino Mercato storico",
  
  dist_retail_destination_m =
    "Distanza dalla più vicina Destinazione commerciale",
  
  visit_500m =
    paste(
      "Indicatore della presenza di almeno una",
      "famiglia VISIT entro 500 m"
    ),
  
  # COMPETITOR
  n_supply_h24_500m =
    "Numero di location automatiche H24 entro 500 m",
  
  n_supply_auto_non_h24_500m =
    "Numero di location automatiche non H24 entro 500 m",
  
  n_supply_assistito_500m =
    "Numero di location assistite entro 500 m",
  
  n_supply_non_verificabile_500m =
    paste(
      "Numero di location con formato",
      "non verificabile entro 500 m"
    ),
  
  dist_supply_h24_nearest_m =
    "Distanza dalla più vicina location automatica H24",
  
  dist_supply_verified_nearest_m =
    paste(
      "Distanza dalla più vicina location",
      "con formato di offerta verificato"
    ),
  
  profilo_supply =
    paste(
      "Profilo sintetico dell'offerta competitor",
      "presente entro 500 m"
    ),
  
  supply_incerto_500m =
    paste(
      "Indicatore della presenza entro 500 m",
      "di almeno una location con formato non verificabile"
    ),
  
  # OMI
  zona_omi_id =
    "Codice della zona OMI prevalente nell'esagono",
  
  zona_omi_nome =
    "Denominazione della zona OMI prevalente nell'esagono",
  
  canone_mq_min_commerciale =
    "Valore minimo dell'intervallo OMI dei canoni commerciali",
  
  canone_mq_max_commerciale =
    "Valore massimo dell'intervallo OMI dei canoni commerciali",
  
  canone_mq_centrale_commerciale =
    paste(
      "Punto centrale dell'intervallo OMI",
      "dei canoni di locazione commerciali"
    ),
  
  ampiezza_intervallo_canone =
    paste(
      "Ampiezza dell'intervallo tra valore minimo",
      "e massimo del canone commerciale OMI"
    ),
  
  quota_zona_omi_prevalente =
    paste(
      "Quota della superficie dell'esagono",
      "ricadente nella zona OMI prevalente"
    )
)


# ------------------------------------------------------------
# 14.5 — Descrizioni automatiche di supporto
# ------------------------------------------------------------

get_descrizione_automatica <- function(v) {
  
  # Prima usa la descrizione manuale
  if (v %in% names(descrizioni_manual)) {
    return(
      unname(
        descrizioni_manual[v]
      )
    )
  }
  
  # Distanze
  if (grepl("^dist_", v)) {
    return(
      paste(
        "Distanza territoriale:",
        gsub("_", " ", v)
      )
    )
  }
  
  # Conteggi
  if (grepl("^n_", v)) {
    return(
      paste(
        "Conteggio territoriale:",
        gsub("_", " ", v)
      )
    )
  }
  
  # Quote
  if (grepl("^quota_", v)) {
    return(
      paste(
        "Quota territoriale:",
        gsub("_", " ", v)
      )
    )
  }
  
  # Posti letto
  if (grepl("posti_letto", v)) {
    return(
      paste(
        "Indicatore di ricettività:",
        gsub("_", " ", v)
      )
    )
  }
  
  # Corse
  if (grepl("corse_distinte", v)) {
    return(
      paste(
        "Indicatore di accessibilità AMAT:",
        gsub("_", " ", v)
      )
    )
  }
  
  # Linee
  if (grepl("linee_distinte", v)) {
    return(
      paste(
        "Indicatore di accessibilità AMAT:",
        gsub("_", " ", v)
      )
    )
  }
  
  # OMI
  if (grepl("omi", v, ignore.case = TRUE)) {
    return(
      paste(
        "Variabile di contesto OMI:",
        gsub("_", " ", v)
      )
    )
  }
  
  # CAP
  if (grepl("cap", v, ignore.case = TRUE)) {
    return(
      paste(
        "Variabile di attribuzione CAP:",
        gsub("_", " ", v)
      )
    )
  }
  
  # Variabile generica
  return(
    paste(
      "Variabile territoriale:",
      gsub("_", " ", v)
    )
  )
}


# ============================================================
# 15 — COSTRUZIONE DEL DIZIONARIO
# ============================================================

dizionario_variabili <- tibble(
  
  ordine =
    seq_along(
      names(master_df)
    ),
  
  variabile =
    names(master_df),
  
  modulo =
    vapply(
      names(master_df),
      get_modulo_variabile,
      character(1)
    ),
  
  descrizione =
    vapply(
      names(master_df),
      get_descrizione_automatica,
      character(1)
    ),
  
  unita_misura =
    vapply(
      names(master_df),
      get_unita_misura,
      character(1)
    ),
  
  tipo_variabile =
    vapply(
      names(master_df),
      get_tipo_variabile,
      character(1)
    ),
  
  classe_R =
    vapply(
      master_df,
      function(x) {
        paste(
          class(x),
          collapse = " / "
        )
      },
      character(1)
    )
)


# QC: nessuna variabile deve restare priva di metadati

stopifnot(
  nrow(dizionario_variabili) == ncol(master_df),
  !any(is.na(dizionario_variabili$descrizione)),
  !any(dizionario_variabili$descrizione == ""),
  !any(is.na(dizionario_variabili$unita_misura)),
  !any(dizionario_variabili$unita_misura == "")
)


cat("\n--- DIZIONARIO VARIABILI ---\n")

cat(
  "Variabili documentate:",
  nrow(dizionario_variabili),
  "su",
  ncol(master_df),
  "\n"
)


# ============================================================
# 16 — SALVATAGGIO RDS E GEOJSON
# ============================================================

saveRDS(
  hex_master,
  "data/processed/hex_master_300m_palermo.rds"
)

st_write(
  hex_master,
  "data/processed/hex_master_300m_palermo.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)


# ============================================================
# 17 — ESPORTAZIONE EXCEL
# ============================================================

# L'Excel rappresenta la versione tabellare e documentata
# del Digital Twin.
#
# La geometria non viene esportata nel foglio tabellare:
# il collegamento con il layer spaziale è mantenuto da hex_id.

wb <- createWorkbook()


# ------------------------------------------------------------
# Foglio 1 — MASTER
# ------------------------------------------------------------

addWorksheet(
  wb,
  "hex_master"
)

writeData(
  wb,
  "hex_master",
  master_df,
  withFilter = TRUE
)

freezePane(
  wb,
  "hex_master",
  firstRow = TRUE,
  firstCol = TRUE
)

setColWidths(
  wb,
  "hex_master",
  cols = 1:ncol(master_df),
  widths = "auto"
)


# ------------------------------------------------------------
# Foglio 2 — DIZIONARIO
# ------------------------------------------------------------

addWorksheet(
  wb,
  "dizionario_variabili"
)

writeData(
  wb,
  "dizionario_variabili",
  dizionario_variabili,
  withFilter = TRUE
)

freezePane(
  wb,
  "dizionario_variabili",
  firstRow = TRUE
)

setColWidths(
  wb,
  "dizionario_variabili",
  cols = 1:ncol(dizionario_variabili),
  widths = "auto"
)


# ------------------------------------------------------------
# Foglio 3 — QC LAYER
# ------------------------------------------------------------

addWorksheet(
  wb,
  "qc_layer"
)

writeData(
  wb,
  "qc_layer",
  qc_layers
)

writeData(
  wb,
  "qc_layer",
  qc_copertura,
  startRow =
    nrow(qc_layers) + 4
)


# ------------------------------------------------------------
# Foglio 4 — QC MISSING
# ------------------------------------------------------------

addWorksheet(
  wb,
  "qc_missing"
)

writeData(
  wb,
  "qc_missing",
  qc_missing,
  withFilter = TRUE
)


saveWorkbook(
  wb,
  "outputs/tables/hex_master_300m_palermo.xlsx",
  overwrite = TRUE
)


# ============================================================
# 18 — QC OUTPUT
# ============================================================

file_output <- c(
  "data/processed/hex_master_300m_palermo.rds",
  "data/processed/hex_master_300m_palermo.geojson",
  "outputs/tables/hex_master_300m_palermo.xlsx",
  "outputs/tables/tab_6_master_copertura.csv"
)

qc_output <- tibble(
  file = file_output,
  esiste = file.exists(file_output)
)

cat("\n--- OUTPUT ---\n")
print(qc_output)

stopifnot(
  all(qc_output$esiste)
)


# ============================================================
# 19 — RIEPILOGO FINALE
# ============================================================

cat("\n============================================\n")
cat("10 COMPLETATO\n")
cat("============================================\n")

cat(
  "Esagoni:", nrow(hex_master),
  "\nhex_id univoci:",
  n_distinct(hex_master$hex_id),
  "\nVariabili tabellari:",
  ncol(master_df),
  "\nVariabili documentate:",
  nrow(dizionario_variabili),
  "\nCRS:", st_crs(hex_master)$epsg,
  "\n"
)

cat(
  "\nOutput principale R:",
  "data/processed/hex_master_300m_palermo.rds"
)

cat(
  "\nOutput GIS:",
  "data/processed/hex_master_300m_palermo.geojson"
)

cat(
  "\nOutput Excel:",
  "outputs/tables/hex_master_300m_palermo.xlsx\n"
)

cat(
  "\nIl master integra i layer territoriali validati",
  "senza introdurre score, pesi, normalizzazioni",
  "o imputazioni dei valori mancanti.\n"
)

cat(
  "Il dizionario documenta tutte le variabili",
  "con modulo, descrizione, unità di misura e tipo.\n"
)

cat("\nScript completato correttamente.\n")

