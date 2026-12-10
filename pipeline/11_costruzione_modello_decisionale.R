# ============================================================
# 11_costruzione_modello_decisionale.R
#
# LOCATION INTELLIGENCE PALERMO
# Dal Digital Twin territoriale al modello decisionale
#
# INPUT
# - data/processed/hex_master_300m_palermo.rds
#
# OUTPUT PRINCIPALI PER DASHBOARD
# - data/processed/hex_location_intelligence_FINAL_palermo.rds
# - data/processed/hex_decision_candidates_FINAL_palermo.rds
#
# LOGICA
#
# STAY
#   posti_letto_autonoma_500m
#   -> percentile territoriale
#   -> HIGH = P80
#
# MOVE
#   prossimità relativa a:
#   rail / port / airport bus / bus interurbano
#   -> migliore prossimità relativa
#   -> HIGH = P80
#
# VISIT
#   intensità = concentrazione relativa intra-famiglia entro 500 m
#   diversità = numero di famiglie presenti / 6
#   pct_visit = media semplice 50/50 tra intensità e diversità
#   visit_present = presenza di almeno una destinazione entro 500 m
#   -> screening basato sulla presenza, non su P80
#
# ACCESS
#   corse_distinte_amat_500m
#   -> percentile territoriale
#   -> HIGH = P80
#
# SCREENING
#   ACCESS alto
#   AND
#   almeno uno tra STAY / MOVE / VISIT alto
#
# MCDA
#   ranking applicato esclusivamente ai candidati
#   mediante quattro scenari di peso.
#
# SUPPLY
#   non entra nello screening né nello score;
#   resta una lente decisionale successiva.
# ============================================================


# ============================================================
# 0 — PACCHETTI E CARTELLE
# ============================================================

library(dplyr)
library(sf)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# 1 — CARICAMENTO DIGITAL TWIN
# ============================================================

hex_master <- readRDS(
  "data/processed/hex_master_300m_palermo.rds"
)

stopifnot(
  inherits(hex_master, "sf"),
  "hex_id" %in% names(hex_master),
  nrow(hex_master) == 2254,
  n_distinct(hex_master$hex_id) == 2254,
  !anyDuplicated(hex_master$hex_id),
  st_crs(hex_master)$epsg == 32633
)

cat("\n============================================\n")
cat("11 — COSTRUZIONE MODELLO DECISIONALE\n")
cat("============================================\n")

cat(
  "\nEsagoni:", nrow(hex_master),
  "\nhex_id univoci:", n_distinct(hex_master$hex_id),
  "\nCRS:", st_crs(hex_master)$epsg,
  "\n"
)


# ============================================================
# 2 — VARIABILI NECESSARIE
# ============================================================

required_vars <- c(
  
  # STAY
  "posti_letto_autonoma_500m",
  
  # MOVE
  "dist_rail_m",
  "dist_port_m",
  "dist_airport_bus_m",
  "dist_bus_interurbano_m",
  
  # VISIT
  "n_visit_family_500m",
  "n_visit_cultura_heritage_500m",
  "n_visit_spettacolo_500m",
  "n_visit_urban_leisure_500m",
  "n_visit_mare_costa_500m",
  "n_visit_mercati_storici_500m",
  "n_visit_retail_destination_500m",
  "n_visit_poi_500m",
  "visit_present_500m",
  
  # ACCESS
  "corse_distinte_amat_500m",
  
  # SUPPLY
  "n_supply_h24_500m",
  "n_supply_auto_non_h24_500m",
  "n_supply_assistito_500m",
  "n_supply_non_verificabile_500m",
  "dist_supply_h24_nearest_m",
  "dist_supply_verified_nearest_m",
  "supply_incerto_500m"
)

missing_vars <- setdiff(
  required_vars,
  names(hex_master)
)

if (length(missing_vars) > 0) {
  
  cat("\nERRORE — variabili mancanti:\n")
  print(missing_vars)
  
  stop(
    "Il Digital Twin non contiene tutte le variabili necessarie."
  )
}


# ============================================================
# 3 — FUNZIONI
# ============================================================

# ------------------------------------------------------------
# Percentile rank crescente
#
# Valori più elevati -> percentile più elevato.
# Output compreso tra 0 e 1.
# ------------------------------------------------------------

pct_rank_up <- function(x) {
  
  out <- rep(
    NA_real_,
    length(x)
  )
  
  ok <- !is.na(x)
  
  if (!any(ok)) {
    return(out)
  }
  
  if (sum(ok) == 1) {
    out[ok] <- 1
    return(out)
  }
  
  r <- rank(
    x[ok],
    ties.method = "average"
  )
  
  out[ok] <-
    (r - 1) /
    (sum(ok) - 1)
  
  out
}


# ------------------------------------------------------------
# Percentile rank di prossimità
#
# Distanza minore -> percentile più elevato.
# ------------------------------------------------------------

pct_rank_near <- function(x) {
  
  out <- rep(
    NA_real_,
    length(x)
  )
  
  ok <- !is.na(x)
  
  if (!any(ok)) {
    return(out)
  }
  
  if (sum(ok) == 1) {
    out[ok] <- 1
    return(out)
  }
  
  r <- rank(
    x[ok],
    ties.method = "average"
  )
  
  out[ok] <-
    1 -
    (r - 1) /
    (sum(ok) - 1)
  
  out
}


# ------------------------------------------------------------
# Rank relativo sui soli valori positivi
#
# Gli zero restano zero.
# I valori positivi vengono ordinati all'interno della
# distribuzione positiva della singola famiglia VISIT.
#
# ties.method = "max" assegna lo stesso rango massimo
# compatibile ai valori uguali.
# ------------------------------------------------------------

pct_rank_positive <- function(x) {

  out <- rep(
    0,
    length(x)
  )

  out[is.na(x)] <- NA_real_

  idx <- which(
    !is.na(x) &
      x > 0
  )

  if (length(idx) == 0) {
    return(out)
  }

  out[idx] <-
    rank(
      x[idx],
      ties.method = "max"
    ) /
    length(idx)

  out
}


# ------------------------------------------------------------
# P80
# ------------------------------------------------------------

p80 <- function(x) {
  
  as.numeric(
    quantile(
      x,
      probs = .80,
      na.rm = TRUE,
      names = FALSE,
      type = 7
    )
  )
}


# ============================================================
# 4 — STAY
# ============================================================

# STAY rappresenta la concentrazione territoriale della
# ricettività autonoma entro 500 m.
#
# Il percentile mantiene l'informazione continua.
# stay_high identifica il quintile superiore.

hex_model <- hex_master %>%
  
  mutate(
    
    pct_stay =
      pct_rank_up(
        posti_letto_autonoma_500m
      )
    
  )


threshold_stay <- p80(
  hex_model$posti_letto_autonoma_500m
)


hex_model <- hex_model %>%
  
  mutate(
    
    stay_high =
      !is.na(posti_letto_autonoma_500m) &
      posti_letto_autonoma_500m >= threshold_stay
    
  )


# ============================================================
# 5 — MOVE
# ============================================================

# Le quattro famiglie MOVE rappresentano interfacce
# alternative di viaggio.
#
# Per ogni famiglia la distanza viene trasformata
# in percentile di prossimità:
#
# distanza minore = percentile maggiore.
#
# MOVE assume quindi il valore della migliore
# prossimità relativa tra le quattro famiglie.

hex_model <- hex_model %>%
  
  mutate(
    
    pct_move_rail =
      pct_rank_near(
        dist_rail_m
      ),
    
    pct_move_port =
      pct_rank_near(
        dist_port_m
      ),
    
    pct_move_airport_bus =
      pct_rank_near(
        dist_airport_bus_m
      ),
    
    pct_move_bus_interurbano =
      pct_rank_near(
        dist_bus_interurbano_m
      )
    
  )


move_matrix <- cbind(
  
  hex_model$pct_move_rail,
  hex_model$pct_move_port,
  hex_model$pct_move_airport_bus,
  hex_model$pct_move_bus_interurbano
  
)


hex_model$pct_move <- apply(
  
  move_matrix,
  1,
  
  function(x) {
    
    if (all(is.na(x))) {
      return(NA_real_)
    }
    
    max(
      x,
      na.rm = TRUE
    )
  }
)


# La soglia P80 viene applicata alla misura MOVE finale.

threshold_move <- p80(
  hex_model$pct_move
)


hex_model <- hex_model %>%
  
  mutate(
    
    move_high =
      !is.na(pct_move) &
      pct_move >= threshold_move
    
  )


# ============================================================
# 6 — VISIT DEFINITIVO
# ============================================================

# VISIT deriva dal master istituzionale validato.
#
# Sono considerate sei famiglie:
#
# - Cultura e patrimonio
# - Spettacolo
# - Parchi e spazi verdi urbani
# - Mare e costa
# - Mercati storici
# - Destinazioni commerciali
#
# Lo screening e il ranking svolgono due funzioni distinte.
#
# SCREENING
# ---------
# visit_present = TRUE quando almeno una destinazione VISIT
# è presente entro 500 m.
#
# RANKING
# -------
# pct_visit combina due componenti complementari:
#
# 1. intensità intra-famiglia:
#    per ciascuna famiglia i conteggi positivi vengono
#    trasformati in rank relativo; l'intensità VISIT assume
#    il massimo tra le sei famiglie;
#
# 2. diversità:
#    numero di famiglie presenti entro 500 m / 6.
#
# pct_visit = 0.5 * intensità + 0.5 * diversità.
#
# Non viene applicato alcun P80 a VISIT.
# Non vengono introdotti pesi differenziati tra destinazioni.

hex_model <- hex_model %>%

  mutate(

    pct_visit_cultura =
      pct_rank_positive(
        n_visit_cultura_heritage_500m
      ),

    pct_visit_spettacolo =
      pct_rank_positive(
        n_visit_spettacolo_500m
      ),

    pct_visit_urban_leisure =
      pct_rank_positive(
        n_visit_urban_leisure_500m
      ),

    pct_visit_mare_costa =
      pct_rank_positive(
        n_visit_mare_costa_500m
      ),

    pct_visit_mercati_storici =
      pct_rank_positive(
        n_visit_mercati_storici_500m
      ),

    pct_visit_retail_destination =
      pct_rank_positive(
        n_visit_retail_destination_500m
      )

  )


visit_matrix <- cbind(

  hex_model$pct_visit_cultura,
  hex_model$pct_visit_spettacolo,
  hex_model$pct_visit_urban_leisure,
  hex_model$pct_visit_mare_costa,
  hex_model$pct_visit_mercati_storici,
  hex_model$pct_visit_retail_destination

)


hex_model$pct_visit_intensita <- apply(

  visit_matrix,
  1,

  function(x) {

    if (all(is.na(x))) {
      return(NA_real_)
    }

    max(
      x,
      na.rm = TRUE
    )
  }
)


hex_model <- hex_model %>%

  mutate(

    pct_visit_diversita =
      pmin(
        pmax(
          n_visit_family_500m / 6,
          0
        ),
        1
      ),

    pct_visit =
      (
        pct_visit_intensita +
          pct_visit_diversita
      ) / 2,

    visit_present =
      coalesce(
        as.logical(visit_present_500m),
        FALSE
      ),

    # Alias temporaneo mantenuto per compatibilità con dashboard
    # e profili esistenti. Semanticamente indica PRESENZA VISIT,
    # non una condizione "high" basata su soglia.
    visit_high =
      visit_present

  )


# QC specifico VISIT

stopifnot(

  all(
    hex_model$pct_visit_intensita[
      !is.na(hex_model$pct_visit_intensita)
    ] >= 0 &
      hex_model$pct_visit_intensita[
        !is.na(hex_model$pct_visit_intensita)
      ] <= 1
  ),

  all(
    hex_model$pct_visit_diversita[
      !is.na(hex_model$pct_visit_diversita)
    ] >= 0 &
      hex_model$pct_visit_diversita[
        !is.na(hex_model$pct_visit_diversita)
      ] <= 1
  ),

  all(
    hex_model$pct_visit[
      !is.na(hex_model$pct_visit)
    ] >= 0 &
      hex_model$pct_visit[
        !is.na(hex_model$pct_visit)
      ] <= 1
  ),

  all(
    hex_model$visit_present ==
      (hex_model$n_visit_poi_500m >= 1)
  ),

  identical(
    hex_model$visit_high,
    hex_model$visit_present
  )
)


# ============================================================
# 7 — ACCESS
# ============================================================

# ACCESS misura l'intensità del servizio AMAT
# accessibile entro 500 m.
#
# È una condizione abilitante e non una quarta
# sorgente autonoma di domanda.

hex_model <- hex_model %>%
  
  mutate(
    
    pct_access =
      pct_rank_up(
        corse_distinte_amat_500m
      )
    
  )


threshold_access <- p80(
  hex_model$corse_distinte_amat_500m
)


hex_model <- hex_model %>%
  
  mutate(
    
    access_high =
      !is.na(corse_distinte_amat_500m) &
      corse_distinte_amat_500m >= threshold_access
    
  )


# ============================================================
# 8 — QC DIMENSIONI
# ============================================================

stopifnot(
  
  all(
    hex_model$pct_stay[
      !is.na(hex_model$pct_stay)
    ] >= 0 &
      hex_model$pct_stay[
        !is.na(hex_model$pct_stay)
      ] <= 1
  ),
  
  all(
    hex_model$pct_move[
      !is.na(hex_model$pct_move)
    ] >= 0 &
      hex_model$pct_move[
        !is.na(hex_model$pct_move)
      ] <= 1
  ),
  
  all(
    hex_model$pct_visit[
      !is.na(hex_model$pct_visit)
    ] >= 0 &
      hex_model$pct_visit[
        !is.na(hex_model$pct_visit)
      ] <= 1
  ),
  
  all(
    hex_model$pct_access[
      !is.na(hex_model$pct_access)
    ] >= 0 &
      hex_model$pct_access[
        !is.na(hex_model$pct_access)
      ] <= 1
  )
  
)


# ============================================================
# 9 — SCREENING
# ============================================================

# Regola:
#
# C_i = A_i ∩ (S_i ∪ M_i ∪ V_i)
#
# quindi:
#
# ACCESS alto
# AND
# almeno uno tra STAY, MOVE e VISIT alto.
#
# SUPPLY NON entra nello screening.

hex_model <- hex_model %>%
  
  mutate(
    
    candidato_smv =
      access_high &
      (
        stay_high |
          move_high |
          visit_present
      )
    
  )


# ============================================================
# 10 — PROFILO STAY–MOVE–VISIT
# ============================================================

# Il profilo descrive quali condizioni di domanda
# sono contemporaneamente presenti.
#
# Per gli esagoni che non superano lo screening
# viene assegnato "Non candidato".

hex_model <- hex_model %>%
  
  mutate(
    
    profilo_smv = case_when(
      
      !candidato_smv ~
        "Non candidato",
      
      stay_high &
        !move_high &
        !visit_present ~
        "STAY",
      
      !stay_high &
        move_high &
        !visit_present ~
        "MOVE",
      
      !stay_high &
        !move_high &
        visit_present ~
        "VISIT",
      
      stay_high &
        move_high &
        !visit_present ~
        "STAY+MOVE",
      
      stay_high &
        !move_high &
        visit_present ~
        "STAY+VISIT",
      
      !stay_high &
        move_high &
        visit_present ~
        "MOVE+VISIT",
      
      stay_high &
        move_high &
        visit_present ~
        "STAY+MOVE+VISIT",
      
      TRUE ~
        "Non candidato"
    )
    
  )


# ============================================================
# 11 — RIEPILOGO SCREENING
# ============================================================

n_candidates <- sum(
  hex_model$candidato_smv,
  na.rm = TRUE
)


cat("\n--- SOGLIE ---\n")

cat(
  "STAY P80:",
  threshold_stay,
  "\n"
)

cat(
  "MOVE P80:",
  threshold_move,
  "\n"
)

cat(
  "ACCESS P80:",
  threshold_access,
  "\n"
)

cat(
  "VISIT:",
  "almeno una destinazione entro 500 m",
  "\n"
)


cat("\n--- DIMENSIONI HIGH ---\n")

cat(
  "STAY high:",
  sum(hex_model$stay_high, na.rm = TRUE),
  "\n"
)

cat(
  "MOVE high:",
  sum(hex_model$move_high, na.rm = TRUE),
  "\n"
)

cat(
  "VISIT presence:",
  sum(hex_model$visit_high, na.rm = TRUE),
  "\n"
)

cat(
  "ACCESS high:",
  sum(hex_model$access_high, na.rm = TRUE),
  "\n"
)


cat("\n--- SCREENING ---\n")

cat(
  "Candidati:",
  n_candidates,
  "su",
  nrow(hex_model),
  "\n"
)

cat(
  "Quota candidati:",
  round(
    100 *
      n_candidates /
      nrow(hex_model),
    1
  ),
  "%\n"
)


# ============================================================
# 12 — TABELLA PROFILI
# ============================================================

tab_profili <- hex_model %>%
  
  st_drop_geometry() %>%
  
  filter(
    candidato_smv
  ) %>%
  
  count(
    profilo_smv,
    name = "n_esagoni"
  ) %>%
  
  mutate(
    
    pct_candidati =
      round(
        100 *
          n_esagoni /
          sum(n_esagoni),
        1
      )
    
  ) %>%
  
  arrange(
    desc(n_esagoni)
  )


cat("\n--- PROFILI CANDIDATI ---\n")
print(tab_profili)


# ============================================================
# 13 — COMPONENTI MCDA
# ============================================================

# Le componenti MCDA sono espresse sulla stessa scala 0–1.
#
# STAY   = percentile ricettività autonoma
# MOVE   = migliore prossimità relativa ai gateway
# VISIT  = media 50/50 tra intensità intra-famiglia e diversità
# ACCESS = percentile intensità AMAT
#
# Il ranking viene calcolato SOLO sui candidati.

hex_model <- hex_model %>%
  
  mutate(
    
    mcda_stay =
      pct_stay,
    
    mcda_move =
      pct_move,
    
    mcda_visit =
      pct_visit,
    
    mcda_access =
      pct_access
    
  )


# ============================================================
# 14 — DATASET CANDIDATI
# ============================================================

hex_candidates <- hex_model %>%
  
  filter(
    candidato_smv
  )


stopifnot(
  nrow(hex_candidates) == n_candidates,
  n_distinct(hex_candidates$hex_id) == n_candidates,
  !anyDuplicated(hex_candidates$hex_id)
)


# ============================================================
# 15 — QC MCDA
# ============================================================

mcda_vars <- c(
  "mcda_stay",
  "mcda_move",
  "mcda_visit",
  "mcda_access"
)

qc_mcda_missing <- tibble(
  
  variabile = mcda_vars,
  
  n_na = vapply(
    mcda_vars,
    function(v) {
      sum(
        is.na(
          hex_candidates[[v]]
        )
      )
    },
    numeric(1)
  )
  
)

cat("\n--- QC MCDA ---\n")
print(qc_mcda_missing)


# Il ranking richiede quattro componenti disponibili.

if (any(qc_mcda_missing$n_na > 0)) {
  
  stop(
    paste(
      "Sono presenti NA nelle componenti MCDA dei candidati.",
      "Verificare prima di calcolare il ranking."
    )
  )
}


# ============================================================
# 16 — SCENARI MCDA
# ============================================================

# ------------------------------------------------------------
# Balanced
# 25 / 25 / 25 / 25
# ------------------------------------------------------------

hex_candidates <- hex_candidates %>%
  
  mutate(
    
    score_balanced =
      .25 * mcda_stay +
      .25 * mcda_move +
      .25 * mcda_visit +
      .25 * mcda_access
    
  )


# ------------------------------------------------------------
# Accommodation
# 40 / 20 / 20 / 20
# ------------------------------------------------------------

hex_candidates <- hex_candidates %>%
  
  mutate(
    
    score_accommodation =
      .40 * mcda_stay +
      .20 * mcda_move +
      .20 * mcda_visit +
      .20 * mcda_access
    
  )


# ------------------------------------------------------------
# Transit
# 20 / 40 / 20 / 20
# ------------------------------------------------------------

hex_candidates <- hex_candidates %>%
  
  mutate(
    
    score_transit =
      .20 * mcda_stay +
      .40 * mcda_move +
      .20 * mcda_visit +
      .20 * mcda_access
    
  )


# ------------------------------------------------------------
# Visitor
# 20 / 20 / 40 / 20
# ------------------------------------------------------------

hex_candidates <- hex_candidates %>%
  
  mutate(
    
    score_visitor =
      .20 * mcda_stay +
      .20 * mcda_move +
      .40 * mcda_visit +
      .20 * mcda_access
    
  )


# ============================================================
# 17 — RANKING
# ============================================================

# rank 1 = candidato migliore nello scenario.
#
# ties.method = "min":
# candidati con lo stesso score ricevono lo stesso
# miglior rango compatibile.

hex_candidates <- hex_candidates %>%
  
  mutate(
    
    rank_balanced =
      rank(
        -score_balanced,
        ties.method = "min"
      ),
    
    rank_accommodation =
      rank(
        -score_accommodation,
        ties.method = "min"
      ),
    
    rank_transit =
      rank(
        -score_transit,
        ties.method = "min"
      ),
    
    rank_visitor =
      rank(
        -score_visitor,
        ties.method = "min"
      )
    
  )


# ============================================================
# 18 — ROBUSTEZZA TRA SCENARI
# ============================================================

# Indicatori utilizzati anche dalla dashboard:
#
# rank_medio
# rank_peggiore
# n_top20
#
# n_top20 = numero di scenari nei quali
# il candidato rientra nei primi 20.

hex_candidates <- hex_candidates %>%
  
  mutate(
    
    rank_medio =
      rowMeans(
        cbind(
          rank_balanced,
          rank_accommodation,
          rank_transit,
          rank_visitor
        )
      ),
    
    rank_peggiore =
      apply(
        cbind(
          rank_balanced,
          rank_accommodation,
          rank_transit,
          rank_visitor
        ),
        1,
        max
      ),
    
    n_top20 =
      (rank_balanced <= 20) +
      (rank_accommodation <= 20) +
      (rank_transit <= 20) +
      (rank_visitor <= 20)
    
  )


# ============================================================
# 19 — QC RANKING
# ============================================================

stopifnot(
  
  all(
    hex_candidates$score_balanced >= 0 &
      hex_candidates$score_balanced <= 1
  ),
  
  all(
    hex_candidates$score_accommodation >= 0 &
      hex_candidates$score_accommodation <= 1
  ),
  
  all(
    hex_candidates$score_transit >= 0 &
      hex_candidates$score_transit <= 1
  ),
  
  all(
    hex_candidates$score_visitor >= 0 &
      hex_candidates$score_visitor <= 1
  ),
  
  all(
    hex_candidates$n_top20 >= 0 &
      hex_candidates$n_top20 <= 4
  )
  
)


# ============================================================
# 20 — RIEPILOGO TOP SCENARI
# ============================================================

top_scenari <- bind_rows(
  
  hex_candidates %>%
    st_drop_geometry() %>%
    arrange(rank_balanced) %>%
    slice_head(n = 20) %>%
    transmute(
      scenario = "Balanced",
      rank = rank_balanced,
      hex_id,
      profilo_smv,
      score = score_balanced
    ),
  
  hex_candidates %>%
    st_drop_geometry() %>%
    arrange(rank_accommodation) %>%
    slice_head(n = 20) %>%
    transmute(
      scenario = "Accommodation",
      rank = rank_accommodation,
      hex_id,
      profilo_smv,
      score = score_accommodation
    ),
  
  hex_candidates %>%
    st_drop_geometry() %>%
    arrange(rank_transit) %>%
    slice_head(n = 20) %>%
    transmute(
      scenario = "Transit",
      rank = rank_transit,
      hex_id,
      profilo_smv,
      score = score_transit
    ),
  
  hex_candidates %>%
    st_drop_geometry() %>%
    arrange(rank_visitor) %>%
    slice_head(n = 20) %>%
    transmute(
      scenario = "Visitor",
      rank = rank_visitor,
      hex_id,
      profilo_smv,
      score = score_visitor
    )
)


# ============================================================
# 21 — TABELLA SCREENING
# ============================================================

tab_screening <- tibble(
  
  indicatore = c(
    "Esagoni totali",
    "STAY high",
    "MOVE high",
    "VISIT presence",
    "ACCESS high",
    "Candidati"
  ),
  
  n_esagoni = c(
    
    nrow(hex_model),
    
    sum(
      hex_model$stay_high,
      na.rm = TRUE
    ),
    
    sum(
      hex_model$move_high,
      na.rm = TRUE
    ),
    
    sum(
      hex_model$visit_high,
      na.rm = TRUE
    ),
    
    sum(
      hex_model$access_high,
      na.rm = TRUE
    ),
    
    n_candidates
  )
  
) %>%
  
  mutate(
    
    pct_esagoni =
      round(
        100 *
          n_esagoni /
          nrow(hex_model),
        1
      )
    
  )


# ============================================================
# 22 — TABELLA SOGLIE
# ============================================================

tab_soglie <- tibble(
  
  dimensione = c(
    "STAY",
    "MOVE",
    "VISIT",
    "ACCESS"
  ),
  
  criterio = c(
    "P80 posti letto autonomi entro 500 m",
    "P80 migliore prossimità relativa ai gateway",
    "Almeno una destinazione VISIT entro 500 m",
    "P80 corse AMAT distinte entro 500 m"
  ),
  
  soglia = c(
    threshold_stay,
    threshold_move,
    NA_real_,
    threshold_access
  )
  
)


# ============================================================
# 23 — SALVATAGGIO OUTPUT PRINCIPALI
# ============================================================

# ------------------------------------------------------------
# MASTER LOCATION INTELLIGENCE FINAL
#
# Contiene tutti i 2.254 esagoni:
# Digital Twin + variabili decisionali.
# ------------------------------------------------------------

saveRDS(
  
  hex_model,
  
  "data/processed/hex_location_intelligence_FINAL_palermo.rds"
  
)


# ------------------------------------------------------------
# CANDIDATI FINAL
#
# Contiene esclusivamente gli esagoni che superano
# lo screening, con componenti MCDA, score e ranking.
# ------------------------------------------------------------

saveRDS(
  
  hex_candidates,
  
  "data/processed/hex_decision_candidates_FINAL_palermo.rds"
  
)


# ============================================================
# 24 — GEOJSON DI SUPPORTO
# ============================================================

st_write(
  
  hex_model,
  
  "data/processed/hex_location_intelligence_FINAL_palermo.geojson",
  
  delete_dsn = TRUE,
  quiet = TRUE
  
)


st_write(
  
  hex_candidates,
  
  "data/processed/hex_decision_candidates_FINAL_palermo.geojson",
  
  delete_dsn = TRUE,
  quiet = TRUE
  
)


# ============================================================
# 25 — TABELLE TESI / QC
# ============================================================

write.csv(
  
  tab_screening,
  
  "outputs/tables/tab_6_screening.csv",
  
  row.names = FALSE
  
)


write.csv(
  
  tab_soglie,
  
  "outputs/tables/tab_6_soglie_screening.csv",
  
  row.names = FALSE
  
)


write.csv(
  
  tab_profili,
  
  "outputs/tables/tab_6_profili_candidati.csv",
  
  row.names = FALSE
  
)


write.csv(
  
  top_scenari,
  
  "outputs/tables/tab_6_top20_scenari.csv",
  
  row.names = FALSE
  
)


# ============================================================
# 26 — QC COMPATIBILITÀ DASHBOARD
# ============================================================

dashboard_master_vars <- c(
  
  # domanda
  "pct_stay",
  "pct_move",
  "n_visit_family_500m",
  "n_visit_poi_500m",
  "pct_visit_intensita",
  "pct_visit_diversita",
  "pct_visit",
  "pct_access",
  
  # screening
  "stay_high",
  "move_high",
  "visit_present",
  "visit_high",
  "access_high",
  "candidato_smv",
  "profilo_smv",
  
  # territorio
  "popolazione_residente",
  "densita_residenti_km2",
  "reddito_medio_cap",
  "n_strutture_ricettive",
  "posti_letto",
  "posti_letto_alberghiera",
  "posti_letto_autonoma",
  "posti_letto_autonoma_500m",
  "corse_distinte_amat_500m",
  "canone_mq_centrale_commerciale"
)


dashboard_candidate_vars <- c(
  
  "hex_id",
  "profilo_smv",
  
  "mcda_stay",
  "mcda_move",
  "mcda_visit",
  "mcda_access",
  
  "score_balanced",
  "score_accommodation",
  "score_transit",
  "score_visitor",
  
  "rank_balanced",
  "rank_accommodation",
  "rank_transit",
  "rank_visitor",
  
  "rank_medio",
  "rank_peggiore",
  "n_top20",
  
  "n_supply_h24_500m",
  "dist_supply_verified_nearest_m"
)


missing_dashboard_master <- setdiff(
  dashboard_master_vars,
  names(hex_model)
)

missing_dashboard_candidates <- setdiff(
  dashboard_candidate_vars,
  names(hex_candidates)
)


if (length(missing_dashboard_master) > 0) {
  
  cat(
    "\nVariabili mancanti per hex_master dashboard:\n"
  )
  
  print(
    missing_dashboard_master
  )
  
  stop(
    "hex_location_intelligence_FINAL non compatibile con dashboard."
  )
}


if (length(missing_dashboard_candidates) > 0) {
  
  cat(
    "\nVariabili mancanti per candidates dashboard:\n"
  )
  
  print(
    missing_dashboard_candidates
  )
  
  stop(
    "hex_decision_candidates_FINAL non compatibile con dashboard."
  )
}


# ============================================================
# 27 — QC OUTPUT
# ============================================================

output_files <- c(
  
  "data/processed/hex_location_intelligence_FINAL_palermo.rds",
  
  "data/processed/hex_decision_candidates_FINAL_palermo.rds",
  
  "data/processed/hex_location_intelligence_FINAL_palermo.geojson",
  
  "data/processed/hex_decision_candidates_FINAL_palermo.geojson",
  
  "outputs/tables/tab_6_screening.csv",
  
  "outputs/tables/tab_6_soglie_screening.csv",
  
  "outputs/tables/tab_6_profili_candidati.csv",
  
  "outputs/tables/tab_6_top20_scenari.csv"
  
)


qc_output <- tibble(
  
  file = output_files,
  
  esiste =
    file.exists(
      output_files
    )
  
)


cat("\n--- OUTPUT ---\n")
print(qc_output)

stopifnot(
  all(qc_output$esiste)
)


# ============================================================
# 28 — RIEPILOGO FINALE
# ============================================================

cat("\n============================================\n")
cat("11 COMPLETATO\n")
cat("============================================\n")

cat(
  "\nDigital Twin:",
  nrow(hex_model),
  "esagoni"
)

cat(
  "\nCandidati:",
  nrow(hex_candidates)
)

cat(
  "\nQuota candidati:",
  round(
    100 *
      nrow(hex_candidates) /
      nrow(hex_model),
    1
  ),
  "%"
)

cat(
  "\n\nSTAY high:",
  sum(
    hex_model$stay_high,
    na.rm = TRUE
  )
)

cat(
  "\nMOVE high:",
  sum(
    hex_model$move_high,
    na.rm = TRUE
  )
)

cat(
  "\nVISIT presence:",
  sum(
    hex_model$visit_high,
    na.rm = TRUE
  )
)

cat(
  "\nACCESS high:",
  sum(
    hex_model$access_high,
    na.rm = TRUE
  )
)

cat(
  "\n\nOutput dashboard:"
)

cat(
  "\n- hex_location_intelligence_FINAL_palermo.rds"
)

cat(
  "\n- hex_decision_candidates_FINAL_palermo.rds"
)

cat(
  "\n\nSUPPLY conservato come lente decisionale",
  "e non utilizzato nello screening o nello score."
)

cat(
  "\nVISIT: presenza per screening; intensità + diversità per ranking."
)

cat(
  "\n\nScript completato correttamente.\n"
)


# ============================================================
# 29 — FIGURA 6.11
# SCREENING DELLE MICROAREE CANDIDATE
# ============================================================

library(ggplot2)
library(patchwork)
library(scales)

source("pipeline/00_stile_grafici.R")


# ------------------------------------------------------------
# 29.1 — KPI
# ------------------------------------------------------------

n_hex_totali <- nrow(hex_model)

n_candidati <- sum(
  hex_model$candidato_smv,
  na.rm = TRUE
)

pct_candidati <- 100 * n_candidati / n_hex_totali

n_stay_high <- sum(
  hex_model$stay_high,
  na.rm = TRUE
)

n_move_high <- sum(
  hex_model$move_high,
  na.rm = TRUE
)

n_visit_present <- sum(
  hex_model$visit_present,
  na.rm = TRUE
)

n_access_high <- sum(
  hex_model$access_high,
  na.rm = TRUE
)


# ------------------------------------------------------------
# 29.2 — DATASET CARTOGRAFICI
# ------------------------------------------------------------

hex_non_candidati <- hex_model %>%
  filter(!candidato_smv)

hex_candidati <- hex_model %>%
  filter(candidato_smv)

confine_palermo <- hex_model %>%
  summarise(
    geometry = st_union(geometry)
  ) %>%
  st_make_valid()


# ------------------------------------------------------------
# 29.3 — MAPPA
# ------------------------------------------------------------

mappa_screening <- ggplot() +
  
  # griglia territoriale completa
  geom_sf(
    data = hex_non_candidati,
    fill = "#FCFCFD",
    color = "#C7CDD2",
    linewidth = 0.16
  ) +
  
  # microaree candidate
  geom_sf(
    data = hex_candidati,
    fill = "#1F3BFF",
    color = "#FFFFFF",
    linewidth = 0.10
  ) +
  
  # confine comunale
  geom_sf(
    data = confine_palermo,
    fill = NA,
    color = COL_BOUNDARY,
    linewidth = BOUNDARY_WIDTH
  ) +
  
  coord_sf(
    datum = NA
  ) +
  
  tema_mappa_tesi +
  
  theme(
    plot.margin = margin(
      t = 4,
      r = 6,
      b = 4,
      l = 4
    )
  )


# ------------------------------------------------------------
# 29.4 — PANNELLO KPI
# ------------------------------------------------------------

kpi_screening <- ggplot() +
  
  xlim(0, 1) +
  ylim(0, 1) +
  
  annotate(
    "text",
    x = 0.05,
    y = 0.91,
    label = format(
      n_candidati,
      big.mark = ".",
      decimal.mark = ","
    ),
    hjust = 0,
    size = 12,
    fontface = "bold",
    color = "#1F3BFF"
  ) +
  
  annotate(
    "text",
    x = 0.05,
    y = 0.855,
    label = "microaree candidate",
    hjust = 0,
    size = 5.4,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "text",
    x = 0.05,
    y = 0.805,
    label = paste0(
      format(
        round(pct_candidati, 1),
        decimal.mark = ","
      ),
      "% della griglia"
    ),
    hjust = 0,
    size = 4.4,
    color = COL_TEXT_CAPTION
  ) +
  
  annotate(
    "segment",
    x = 0.05,
    xend = 0.95,
    y = 0.75,
    yend = 0.75,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  # totale griglia
  annotate(
    "text",
    x = 0.05,
    y = 0.67,
    label = format(
      n_hex_totali,
      big.mark = ".",
      decimal.mark = ","
    ),
    hjust = 0,
    size = 8.8,
    fontface = "bold",
    color = COL_TEXT
  ) +
  
  annotate(
    "text",
    x = 0.05,
    y = 0.615,
    label = "esagoni analizzati",
    hjust = 0,
    size = 5.1,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "segment",
    x = 0.05,
    xend = 0.95,
    y = 0.55,
    yend = 0.55,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  # intestazione condizioni
  annotate(
    "text",
    x = 0.05,
    y = 0.49,
    label = "Condizioni territoriali",
    hjust = 0,
    size = 4.6,
    fontface = "bold",
    color = COL_TEXT
  ) +
  
  # STAY
  annotate(
    "text",
    x = 0.05,
    y = 0.405,
    label = format(n_stay_high, big.mark = ".", decimal.mark = ","),
    hjust = 0,
    size = 6.5,
    fontface = "bold",
    color = COL_STAY
  ) +
  
  annotate(
    "text",
    x = 0.32,
    y = 0.405,
    label = "STAY",
    hjust = 0,
    size = 4.6,
    color = COL_TEXT_SECONDARY
  ) +
  
  # MOVE
  annotate(
    "text",
    x = 0.05,
    y = 0.315,
    label = format(n_move_high, big.mark = ".", decimal.mark = ","),
    hjust = 0,
    size = 6.5,
    fontface = "bold",
    color = COL_MOVE_DARK
  ) +
  
  annotate(
    "text",
    x = 0.32,
    y = 0.315,
    label = "MOVE",
    hjust = 0,
    size = 4.6,
    color = COL_TEXT_SECONDARY
  ) +
  
  # VISIT
  annotate(
    "text",
    x = 0.05,
    y = 0.225,
    label = format(n_visit_present, big.mark = ".", decimal.mark = ","),
    hjust = 0,
    size = 6.5,
    fontface = "bold",
    color = COL_VISIT
  ) +
  
  annotate(
    "text",
    x = 0.32,
    y = 0.225,
    label = "VISIT",
    hjust = 0,
    size = 4.6,
    color = COL_TEXT_SECONDARY
  ) +
  
  # ACCESS
  annotate(
    "text",
    x = 0.05,
    y = 0.135,
    label = format(n_access_high, big.mark = ".", decimal.mark = ","),
    hjust = 0,
    size = 6.5,
    fontface = "bold",
    color = COL_ACCESS
  ) +
  
  annotate(
    "text",
    x = 0.32,
    y = 0.135,
    label = "ACCESS",
    hjust = 0,
    size = 4.6,
    color = COL_TEXT_SECONDARY
  ) +
  
  theme_void() +
  
  theme(
    plot.margin = margin(
      t = 4,
      r = 8,
      b = 4,
      l = 8
    )
  )


# ------------------------------------------------------------
# 29.5 — COMPOSIZIONE FINALE
# ------------------------------------------------------------

fig_6_11 <- (
  mappa_screening |
    kpi_screening
) +
  
  plot_layout(
    widths = c(3.15, 1)
  ) +
  
  plot_annotation(
    
    title = "Screening delle microaree candidate",
    
    subtitle = paste(
      "Esagoni con ACCESS elevato e almeno una condizione di domanda",
      "tra STAY, MOVE e VISIT"
    ),
    
    theme = theme(
      
      plot.title = element_text(
        size = 17,
        face = "bold",
        color = COL_TEXT,
        hjust = 0
      ),
      
      plot.subtitle = element_text(
        size = 11,
        color = COL_TEXT_SECONDARY,
        hjust = 0,
        margin = margin(
          t = 3,
          b = 6
        )
      ),
      
      plot.margin = margin(
        t = 14,
        r = 16,
        b = 12,
        l = 16
      )
    )
  )


# ------------------------------------------------------------
# 29.6 — ESPORTAZIONE
# ------------------------------------------------------------

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

ggsave(
  filename = "outputs/figures/fig_11_screening_microaree_candidate.jpg",
  plot = fig_6_11,
  width = 10,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)


cat(
  "\nFigura 11 salvata:",
  "outputs/figures/fig_11_screening_microaree_candidate.jpg\n"
)

# ============================================================
# 30 — FIGURA 6.12
# PROFILI STAY–MOVE–VISIT DELLE MICROAREE CANDIDATE
# ============================================================


# ------------------------------------------------------------
# 30.1 — ORDINE E COLORI DEI PROFILI
# ------------------------------------------------------------

ordine_profili <- c(
  "STAY+MOVE+VISIT",
  "STAY+MOVE",
  "STAY+VISIT",
  "MOVE+VISIT",
  "STAY",
  "MOVE",
  "VISIT"
)

colori_profili <- c(
  "STAY+MOVE+VISIT" = "#1F3BFF",
  "STAY+MOVE"       = "#2FBF71",
  "STAY+VISIT"      = "#7A5AC8",
  "MOVE+VISIT"      = "#FF9F43",
  "STAY"            = "#8FE9DC",
  "MOVE"            = "#C7F07A",
  "VISIT"           = "#FFA8D2"
)


# ------------------------------------------------------------
# 30.2 — DATASET
# ------------------------------------------------------------

hex_profili <- hex_model %>%
  filter(candidato_smv) %>%
  mutate(
    profilo_smv = factor(
      profilo_smv,
      levels = ordine_profili
    )
  )

hex_non_candidati_profili <- hex_model %>%
  filter(!candidato_smv)

confine_palermo_profili <- hex_model %>%
  summarise(
    geometry = st_union(geometry)
  ) %>%
  st_make_valid()


# ------------------------------------------------------------
# 30.3 — RIEPILOGO PROFILI
# ------------------------------------------------------------

tab_profili_fig <- hex_profili %>%
  st_drop_geometry() %>%
  count(
    profilo_smv,
    .drop = FALSE,
    name = "n"
  ) %>%
  mutate(
    pct = 100 * n / sum(n)
  )

print(tab_profili_fig)


# ------------------------------------------------------------
# 30.4 — MAPPA
# ------------------------------------------------------------

mappa_profili <- ggplot() +
  
  # griglia territoriale non candidata
  geom_sf(
    data = hex_non_candidati_profili,
    fill = "#FCFCFD",
    color = "#C7CDD2",
    linewidth = 0.16
  ) +
  
  # candidati distinti per profilo
  geom_sf(
    data = hex_profili,
    aes(fill = profilo_smv),
    color = "#FFFFFF",
    linewidth = 0.10
  ) +
  
  # confine comunale
  geom_sf(
    data = confine_palermo_profili,
    fill = NA,
    color = COL_BOUNDARY,
    linewidth = BOUNDARY_WIDTH
  ) +
  
  scale_fill_manual(
    values = colori_profili,
    breaks = ordine_profili,
    drop = FALSE,
    name = "Profilo della domanda"
  ) +
  
  coord_sf(
    datum = NA
  ) +
  
  tema_mappa_tesi +
  
  theme(
    
    legend.position = "right",
    
    legend.title = element_text(
      size = 9.5,
      face = "bold",
      color = COL_TEXT
    ),
    
    legend.text = element_text(
      size = 8.5,
      color = COL_TEXT_SECONDARY
    ),
    
    legend.key.height = grid::unit(
      8,
      "mm"
    ),
    
    legend.key.width = grid::unit(
      3.5,
      "mm"
    ),
    
    legend.spacing.y = grid::unit(
      1.5,
      "mm"
    ),
    
    plot.margin = margin(
      t = 4,
      r = 4,
      b = 4,
      l = 4
    )
  )


# ------------------------------------------------------------
# 30.5 — KPI PRINCIPALI
# ------------------------------------------------------------

n_profili_tripli <- tab_profili_fig %>%
  filter(profilo_smv == "STAY+MOVE+VISIT") %>%
  pull(n)

n_profili_doppi <- tab_profili_fig %>%
  filter(
    profilo_smv %in% c(
      "STAY+MOVE",
      "STAY+VISIT",
      "MOVE+VISIT"
    )
  ) %>%
  summarise(
    n = sum(n)
  ) %>%
  pull(n)

n_profili_singoli <- tab_profili_fig %>%
  filter(
    profilo_smv %in% c(
      "STAY",
      "MOVE",
      "VISIT"
    )
  ) %>%
  summarise(
    n = sum(n)
  ) %>%
  pull(n)

pct_tripli <- 100 * n_profili_tripli / nrow(hex_profili)
pct_doppi <- 100 * n_profili_doppi / nrow(hex_profili)
pct_singoli <- 100 * n_profili_singoli / nrow(hex_profili)


# ------------------------------------------------------------
# 30.6 — PANNELLO KPI
# ------------------------------------------------------------

kpi_profili <- ggplot() +
  
  xlim(0, 1) +
  ylim(0, 1) +
  
  # totale candidati
  annotate(
    "text",
    x = 0.05,
    y = 0.91,
    label = format(
      nrow(hex_profili),
      big.mark = ".", 
      decimal.mark = ","
    ),
    hjust = 0,
    size = 11,
    fontface = "bold",
    color = "#1F3BFF"
  ) +
  
  annotate(
    "text",
    x = 0.05,
    y = 0.855,
    label = "microaree candidate",
    hjust = 0,
    size = 5.2,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "segment",
    x = 0.05,
    xend = 0.95,
    y = 0.78,
    yend = 0.78,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  # triplo profilo
  annotate(
    "text",
    x = 0.05,
    y = 0.69,
    label = format(
      n_profili_tripli,
      big.mark = ".", decimal.mark = ","
    ),
    hjust = 0,
    size = 8.2,
    fontface = "bold",
    color = colori_profili["STAY+MOVE+VISIT"]
  ) +
  
  annotate(
    "text",
    x = 0.05,
    y = 0.635,
    label = "STAY + MOVE + VISIT",
    hjust = 0,
    size = 4.5,
    fontface = "bold",
    color = COL_TEXT
  ) +
  
  annotate(
    "text",
    x = 0.05,
    y = 0.585,
    label = paste0(
      format(
        round(pct_tripli, 1),
        decimal.mark = ","
      ),
      "% dei candidati"
    ),
    hjust = 0,
    size = 4.1,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "segment",
    x = 0.05,
    xend = 0.95,
    y = 0.52,
    yend = 0.52,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  # profili doppi
  annotate(
    "text",
    x = 0.05,
    y = 0.43,
    label = format(
      n_profili_doppi,
      big.mark = ".", 
      decimal.mark = ","
    ),
    hjust = 0,
    size = 7.5,
    fontface = "bold",
    color = COL_TEXT
  ) +
  
  annotate(
    "text",
    x = 0.05,
    y = 0.375,
    label = "due condizioni di domanda",
    hjust = 0,
    size = 4.5,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "text",
    x = 0.05,
    y = 0.325,
    label = paste0(
      format(
        round(pct_doppi, 1),
        decimal.mark = ","
      ),
      "% dei candidati"
    ),
    hjust = 0,
    size = 4.1,
    color = COL_TEXT_CAPTION
  ) +
  
  annotate(
    "segment",
    x = 0.05,
    xend = 0.95,
    y = 0.26,
    yend = 0.26,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  # profili singoli
  annotate(
    "text",
    x = 0.05,
    y = 0.17,
    label = format(
      n_profili_singoli,
      big.mark = ".", decimal.mark = ","
    ),
    hjust = 0,
    size = 7.5,
    fontface = "bold",
    color = COL_TEXT
  ) +
  
  annotate(
    "text",
    x = 0.05,
    y = 0.115,
    label = "una condizione di domanda",
    hjust = 0,
    size = 4.5,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "text",
    x = 0.05,
    y = 0.065,
    label = paste0(
      format(
        round(pct_singoli, 1),
        decimal.mark = ","
      ),
      "% dei candidati"
    ),
    hjust = 0,
    size = 4.1,
    color = COL_TEXT_CAPTION
  ) +
  
  theme_void() +
  
  theme(plot.margin = margin(
    t = 4,
    r = 4,
    b = 4,
    l = 8
  )
  )


# ------------------------------------------------------------
# 30.7 — COMPOSIZIONE FINALE
# ------------------------------------------------------------

fig_6_12 <- (
  mappa_profili |
    kpi_profili
) +
  
  plot_layout(
    widths = c(2.55, 1.45)
  ) +
  
  plot_annotation(
    
    title = "Profili STAY–MOVE–VISIT delle microaree candidate",
    
    subtitle =
      "Combinazioni delle condizioni di domanda nelle microaree che superano lo screening",
    
    theme = theme(
      
      plot.title = element_text(
        size = 17,
        face = "bold",
        color = COL_TEXT,
        hjust = 0
      ),
      
      plot.subtitle = element_text(
        size = 11,
        color = COL_TEXT_SECONDARY,
        hjust = 0,
        margin = margin(
          t = 3,
          b = 6
        )
      ),
      
      plot.margin = margin(
        t = 14,
        r = 20,
        b = 12,
        l = 16
      )
    )
  )

# ------------------------------------------------------------
# 30.8 — ESPORTAZIONE
# ------------------------------------------------------------

ggsave(
  filename =
    "outputs/figures/fig_12_profili_stay_move_visit_candidati.jpg",
  plot = fig_6_12,
  width = 10,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)


cat(
  "\nFigura 6.12 salvata:",
  "outputs/figures/fig_12_profili_stay_move_visit_candidati.jpg\n"
)

# ============================================================
# 31 — FIGURA 6.13
# CONFRONTO DEL RANKING NEI QUATTRO SCENARI
# ============================================================


# ------------------------------------------------------------
# 31.1 — PREPARAZIONE
# ------------------------------------------------------------

hex_scenari <- hex_candidates %>%
  mutate(
    
    top20_balanced =
      rank_balanced <= 20,
    
    top20_accommodation =
      rank_accommodation <= 20,
    
    top20_transit =
      rank_transit <= 20,
    
    top20_visitor =
      rank_visitor <= 20,
    
    robusto_4_scenari =
      n_top20 == 4
  )


# ------------------------------------------------------------
# 31.2 — FUNZIONE MAPPA SCENARIO
# ------------------------------------------------------------

crea_mappa_scenario <- function(
    dati,
    variabile_top20,
    titolo,
    colore
) {
  
  top20 <- dati %>%
    filter(.data[[variabile_top20]])
  
  robusti <- top20 %>%
    filter(robusto_4_scenari)
  
  ggplot() +
    
    # griglia completa
    geom_sf(
      data = hex_model,
      fill = "#FCFCFD",
      color = "#C7CDD2",
      linewidth = 0.10
    ) +
    
    # tutti i candidati come contesto
    geom_sf(
      data = hex_candidates,
      fill = "#DDE2FF",
      color = "#FFFFFF",
      linewidth = 0.08
    ) +
    
    # top 20 dello scenario
    geom_sf(
      data = top20,
      fill = colore,
      color = "#FFFFFF",
      linewidth = 0.12
    ) +
    
    # candidati robusti nei quattro scenari
    geom_sf(
      data = robusti,
      fill = COL_HIGHLIGHT,
      color = "#FFFFFF",
      linewidth = 0.16
    ) +
    
    geom_sf(
      data = confine_palermo,
      fill = NA,
      color = COL_BOUNDARY,
      linewidth = 0.26
    ) +
    
    coord_sf(
      datum = NA
    ) +
    
    tema_mappa_tesi +
    
    labs(
      title = titolo
    ) +
    
    theme(
      
      plot.title = element_text(
        size = 11,
        face = "bold",
        color = COL_TEXT,
        hjust = 0.5,
        margin = margin(
          b = 5
        )
      ),
      
      plot.margin = margin(
        t = 2,
        r = 2,
        b = 2,
        l = 2
      )
    )
}


# ------------------------------------------------------------
# 31.3 — QUATTRO SCENARI
# ------------------------------------------------------------

mappa_balanced <- crea_mappa_scenario(
  dati = hex_scenari,
  variabile_top20 = "top20_balanced",
  titolo = "Bilanciato",
  colore = "#596773"
)

mappa_accommodation <- crea_mappa_scenario(
  dati = hex_scenari,
  variabile_top20 = "top20_accommodation",
  titolo = "Accommodation",
  colore = COL_STAY
)

mappa_transit <- crea_mappa_scenario(
  dati = hex_scenari,
  variabile_top20 = "top20_transit",
  titolo = "Transit",
  colore = COL_MOVE_DARK
)

mappa_visitor <- crea_mappa_scenario(
  dati = hex_scenari,
  variabile_top20 = "top20_visitor",
  titolo = "Destinazioni urbane (VISIT)",
  colore = COL_VISIT
)


# ------------------------------------------------------------
# 31.4 — KPI ROBUSTEZZA
# ------------------------------------------------------------

n_robusti_4 <- sum(
  hex_candidates$n_top20 == 4,
  na.rm = TRUE
)

top20_balanced_ref <- hex_candidates %>%
  arrange(rank_balanced) %>%
  slice_head(n = 20)

n_robusti_3plus <- sum(
  top20_balanced_ref$n_top20 >= 3,
  na.rm = TRUE
)

n_top20_almeno_uno <- sum(
  hex_candidates$n_top20 >= 1,
  na.rm = TRUE
)


# ------------------------------------------------------------
# 31.5 — FASCIA DI SINTESI
# ------------------------------------------------------------


sintesi_scenari <- ggplot() +
  xlim(0, 1) +
  ylim(0, 1) +
  
  # Primo indicatore
  annotate(
    "text",
    x = 0.06, y = 0.65,
    label = paste0(n_robusti_4, "/20"),
    hjust = 0,
    size = 9,
    fontface = "bold",
    color = COL_HIGHLIGHT
  ) +
  annotate(
    "text",
    x = 0.06, y = 0.28,
    label = "Presenti in tutti e 4 gli scenari",
    hjust = 0,
    size = 4.2,
    color = COL_TEXT_SECONDARY
  ) +
  
  # Separatore verticale
  annotate(
    "segment",
    x = 0.50, xend = 0.50,
    y = 0.15, yend = 0.85,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  # Secondo indicatore
  annotate(
    "text",
    x = 0.56, y = 0.65,
    label = paste0(n_robusti_3plus, "/20"),
    hjust = 0,
    size = 9,
    fontface = "bold",
    color = COL_TEXT
  ) +
  annotate(
    "text",
    x = 0.56, y = 0.28,
    label = "Presenti in almeno 3 scenari",
    hjust = 0,
    size = 4.2,
    color = COL_TEXT_SECONDARY
  ) +
  
  theme_void() +
  theme(
    plot.margin = margin(2, 8, 2, 8)
  )



# ------------------------------------------------------------
# 31.6 — PANNELLO MAPPE 2 × 2
# ------------------------------------------------------------

pannello_scenari <- patchwork::wrap_plots(
  mappa_balanced,
  mappa_accommodation,
  mappa_transit,
  mappa_visitor,
  ncol = 2,
  nrow = 2,
  byrow = TRUE
)


# ------------------------------------------------------------
# 31.7 — COMPOSIZIONE FINALE
# ------------------------------------------------------------

fig_6_13 <- patchwork::wrap_plots(
  pannello_scenari,
  sintesi_scenari,
  ncol = 1,
  heights = c(5.2, 0.8)
) +
  
  patchwork::plot_annotation(
    
    title =
      "Confronto del ranking nei quattro scenari decisionali",
    
    subtitle = paste(
      "Prime 20 microaree per scenario, senza vincolo di distanza;",
      "in blu quelle comuni ai 4 scenari.",
      "Indicatori riferiti alla Top 20 Bilanciato."
    ),
    
    theme = theme(
      
      plot.title = element_text(
        size = 17,
        face = "bold",
        color = COL_TEXT,
        hjust = 0
      ),
      
      plot.subtitle = element_text(
        size = 11,
        color = COL_TEXT_SECONDARY,
        hjust = 0,
        margin = margin(
          t = 3,
          b = 4
        )
      ),
      
      plot.margin = margin(
        t = 12,
        r = 16,
        b = 8,
        l = 16
      )
    )
  )


# ------------------------------------------------------------
# 31.8 — ESPORTAZIONE
# ------------------------------------------------------------

ggsave(
  filename =
    "outputs/figures/fig_13_confronto_ranking_scenari.jpg",
  plot = fig_6_13,
  width = 10,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)


cat(
  "\nFigura 13 salvata:",
  "outputs/figures/fig_13_confronto_ranking_scenari.jpg\n"
)


# ============================================================
# 32 — FIGURA 6.14
# SENSIBILITÀ DELLA RETE ALLA DISTANZA MINIMA
# ============================================================

library(ggplot2)
library(patchwork)
library(sf)
library(dplyr)


# ------------------------------------------------------------
# 32.1 — PARAMETRI
# Coerenti con lo scenario base del DSS
# ------------------------------------------------------------

N_POOL <- 150
N_NODI <- 10

DIST_500 <- 500
DIST_800 <- 800


# ------------------------------------------------------------
# 32.2 — POOL BALANCED
# ------------------------------------------------------------

pool_balanced <- hex_candidates %>%
  arrange(rank_balanced) %>%
  slice_head(n = N_POOL)


# ------------------------------------------------------------
# 32.3 — FUNZIONE DI COSTRUZIONE RETE
# Stessa logica del DSS
# ------------------------------------------------------------

costruisci_rete_figura <- function(
    ranked_sf,
    distanza_minima_m,
    n_siti = 10
) {
  
  punti <- ranked_sf %>%
    st_point_on_surface()
  
  coords <- st_coordinates(punti)
  
  selected <- integer(0)
  
  for (i in seq_len(nrow(coords))) {
    
    if (length(selected) == 0) {
      
      selected <- i
      
    } else {
      
      dx <- coords[selected, 1] - coords[i, 1]
      dy <- coords[selected, 2] - coords[i, 2]
      
      distanze <- sqrt(dx^2 + dy^2)
      
      if (all(distanze >= distanza_minima_m)) {
        selected <- c(selected, i)
      }
    }
    
    if (length(selected) >= n_siti) {
      break
    }
  }
  
  out <- punti[selected, ]
  
  out$nodo_rete <- seq_len(nrow(out))
  out$distanza_minima <- distanza_minima_m
  
  out
}


# ------------------------------------------------------------
# 32.4 — COSTRUZIONE DELLE DUE RETI
# ------------------------------------------------------------

rete_500 <- costruisci_rete_figura(
  ranked_sf = pool_balanced,
  distanza_minima_m = DIST_500,
  n_siti = N_NODI
)

rete_800 <- costruisci_rete_figura(
  ranked_sf = pool_balanced,
  distanza_minima_m = DIST_800,
  n_siti = N_NODI
)

bind_rows(rete_500, rete_800) %>%
  st_drop_geometry() %>%
  select(distanza_minima, nodo_rete, hex_id, rank_balanced, score_balanced, profilo_smv) %>%
  write.csv("outputs/tables/tab_6_reti_500_800.csv", row.names = FALSE)

# ------------------------------------------------------------
# 32.5 — QC
# ------------------------------------------------------------

cat("\n--- FIGURA 6.14 ---\n")

cat(
  "Rete 500 m:",
  nrow(rete_500),
  "nodi\n"
)

cat(
  "Rete 800 m:",
  nrow(rete_800),
  "nodi\n"
)

cat(
  "Nodi comuni:",
  length(
    intersect(
      rete_500$hex_id,
      rete_800$hex_id
    )
  ),
  "\n"
)


# ------------------------------------------------------------
# 32.6 — FUNZIONE MAPPA
# ------------------------------------------------------------

mappa_rete_spacing <- function(
    rete,
    titolo,
    colore
) {
  
  ggplot() +
    
    # griglia completa
    geom_sf(
      data = hex_model,
      fill = "#FCFCFD",
      color = "#C7CDD2",
      linewidth = 0.16
    ) +
    
    # pool decisionale
    geom_sf(
      data = hex_candidates,
      fill = "#DDE2FF",
      color = "#FFFFFF",
      linewidth = 0.18
    ) +
    
    # nodi selezionati
    geom_sf(
      data = rete,
      shape = 21,
      size = 4.4,
      stroke = 1.1,
      fill = colore,
      color = "white"
    ) +
    
    # numerazione nodi
    geom_sf_text(
      data = rete,
      aes(label = nodo_rete),
      size = 3.1,
      fontface = "bold",
      color = "white"
    ) +
    
    # confine comunale
    geom_sf(
      data = st_union(hex_model),
      fill = NA,
      color = "#34414A",
      linewidth = 0.32
    ) +
    
    labs(
      title = titolo,
      subtitle = paste0(
        nrow(rete),
        " nodi · pool Top ",
        N_POOL,
        " Bilanciato"
      )
    ) +
    
    coord_sf(
      datum = NA
    ) +
    
    tema_mappa_tesi +
    
    theme(
      plot.title = element_text(
        size = 13,
        face = "bold",
        color = COL_TEXT
      ),
      
      plot.subtitle = element_text(
        size = 9.5,
        color = COL_TEXT_SECONDARY,
        margin = margin(t = 2, b = 5)
      )
    )
}


# ------------------------------------------------------------
# 32.7 — MAPPE
# ------------------------------------------------------------

mappa_rete_500 <- mappa_rete_spacing(
  rete = rete_500,
  titolo = "Distanza minima 500 m",
  colore = COL_HIGHLIGHT
)

mappa_rete_800 <- mappa_rete_spacing(
  rete = rete_800,
  titolo = "Distanza minima 800 m",
  colore = COL_HIGHLIGHT
)


# ------------------------------------------------------------
# 32.8 — KPI
# ------------------------------------------------------------

n_comuni_500_800 <- length(
  intersect(
    rete_500$hex_id,
    rete_800$hex_id
  )
)

sintesi_spacing <- ggplot() +
  
  xlim(0, 1) +
  ylim(0, 1) +
  
  annotate(
    "text",
    x = .08,
    y = .58,
    label = (n_comuni_500_800),
    size = 9,
    fontface = "bold",
    color = COL_HIGHLIGHT,
    hjust = 0
  ) +
  
  annotate(
    "text",
    x = .25,
    y = .58,
    label = paste0("nodi comuni alle due configurazioni"),
    size = 4.6,
    fontface = "bold",
    color = COL_TEXT,
    hjust = 0
  ) +
  
  annotate(
    "text",
    x = .08,
    y = .25,
    label =
      "Aumentando la distanza minima, la rete risulta più distribuita e cambia sensibilmente la selezione dei nodi.",
    size = 3.8,
    color = COL_TEXT_SECONDARY,
    hjust = 0
  ) +
  
  theme_void()


# ------------------------------------------------------------
# 32.9 — COMPOSIZIONE
# ------------------------------------------------------------

pannello_reti <- patchwork::wrap_plots(
  mappa_rete_500,
  mappa_rete_800,
  ncol = 2
)

fig_6_14 <- patchwork::wrap_plots(
  pannello_reti,
  sintesi_spacing,
  ncol = 1,
  heights = c(5.2, 0.8)
) +
  
  patchwork::plot_annotation(
    
    title =
      "Sensibilità della configurazione di rete alla distanza minima",
    
    subtitle =
      paste0(
        "Scenario Bilanciato · pool Top ",
        N_POOL,
        " · ",
        N_NODI,
        " nodi"
      ),
    
    theme = theme(
      
      plot.title = element_text(
        size = 17,
        face = "bold",
        color = COL_TEXT,
        hjust = 0
      ),
      
      plot.subtitle = element_text(
        size = 11,
        color = COL_TEXT_SECONDARY,
        hjust = 0,
        margin = margin(t = 3, b = 4)
      ),
      
      plot.margin = margin(
        t = 12,
        r = 16,
        b = 8,
        l = 16
      )
    )
  )


# ------------------------------------------------------------
# 32.10 — ESPORTAZIONE
# ------------------------------------------------------------

ggsave(
  filename =
    "outputs/figures/fig_14_confronto_rete_500_800.jpg",
  plot = fig_6_14,
  width = 10,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

cat(
  "\nFigura 14 salvata:",
  "outputs/figures/fig_14_confronto_rete_500_800.jpg\n"
)


# ============================================================
# 33 — FIGURA 6.15
# CONFIGURAZIONE PROPOSTA E OFFERTA ESISTENTE
# ============================================================

library(ggplot2)
library(patchwork)
library(sf)
library(dplyr)
library(grid)


# ------------------------------------------------------------
# 33.1 — CARICAMENTO SUPPLY DEFINITIVO
# ------------------------------------------------------------

competitor_raw <- read.csv(
  "data/raw/competitors_palermo_verifica_supply_4.csv",
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8"
)

competitor_sf <- competitor_raw %>%
  
  filter(
    !is.na(LAT),
    !is.na(LON)
  ) %>%
  
  st_as_sf(
    coords = c("LON", "LAT"),
    crs = 4326,
    remove = FALSE
  ) %>%
  
  st_transform(
    st_crs(hex_model)
  )


# ------------------------------------------------------------
# 33.2 — ETICHETTE SUPPLY
# ------------------------------------------------------------

competitor_sf <- competitor_sf %>%
  
  mutate(
    
    supply_label = case_when(
      
      tipo_supply == "AUTOMATICO_H24" ~
        "Automatico H24",
      
      tipo_supply == "AUTOMATICO_NON_H24" ~
        "Automatico non H24",
      
      tipo_supply == "ASSISTITO" ~
        "Assistito",
      
      tipo_supply == "NON_VERIFICABILE" ~
        "Non verificabile",
      
      TRUE ~
        "Non verificabile"
    )
  )


ordine_supply <- c(
  "Automatico H24",
  "Automatico non H24",
  "Assistito",
  "Non verificabile"
)

competitor_sf$supply_label <- factor(
  competitor_sf$supply_label,
  levels = ordine_supply
)


# ------------------------------------------------------------
# 33.3 — COLORI
# ------------------------------------------------------------

colori_supply <- c(
  "Automatico H24" = "#FF6A00",
  "Automatico non H24" = "#FFA31A",
  "Assistito" = "#FFD166",
  "Non verificabile" = "#FFF1CC"
)


# ------------------------------------------------------------
# 33.4 — QC SUPPLY
# ------------------------------------------------------------

tab_supply_fig <- competitor_sf %>%
  
  st_drop_geometry() %>%
  
  count(
    supply_label,
    name = "n_location"
  ) %>%
  
  arrange(
    match(
      supply_label,
      ordine_supply
    )
  )


cat("\n--- FIGURA 15 · SUPPLY ---\n")

print(tab_supply_fig)

cat(
  "\nLocation supply:",
  nrow(competitor_sf),
  "\n"
)

cat(
  "Nodi rete proposta:",
  nrow(rete_800),
  "\n"
)


# ------------------------------------------------------------
# 33.5 — RETE VS OFFERTA AUTOMATICA H24
# ------------------------------------------------------------

# Per la lettura competitiva consideriamo separatamente
# le location AUTOMATICHE H24, maggiormente comparabili
# con il servizio proposto.
#
# Tutte le altre tipologie restano comunque rappresentate
# sulla mappa come contesto dell'offerta esistente.

competitor_h24 <- competitor_sf %>%
  filter(
    tipo_supply == "AUTOMATICO_H24"
  )


n_supply_h24 <- nrow(
  competitor_h24
)


cat(
  "\nLocation automatiche H24:",
  n_supply_h24,
  "\n"
)


# ------------------------------------------------------------
# Distanza dal competitor H24 più vicino
# ------------------------------------------------------------

if (n_supply_h24 > 0) {
  
  dist_rete_h24 <- st_distance(
    rete_800,
    competitor_h24
  )
  
  dist_nearest_h24 <- apply(
    dist_rete_h24,
    1,
    min
  )
  
  dist_nearest_h24 <- as.numeric(
    dist_nearest_h24
  )
  
} else {
  
  dist_nearest_h24 <- rep(
    Inf,
    nrow(rete_800)
  )
}


# ------------------------------------------------------------
# Classificazione dei 10 nodi
# ------------------------------------------------------------

rete_800_fig <- rete_800 %>%
  
  mutate(
    
    dist_h24_m = dist_nearest_h24,
    
    stato_h24 = if_else(
      dist_h24_m > 500,
      "Senza H24 entro 500 m",
      "Con H24 entro 500 m"
    )
  )


rete_senza_h24_500 <- rete_800_fig %>%
  filter(
    stato_h24 == "Senza H24 entro 500 m"
  )


rete_con_h24_500 <- rete_800_fig %>%
  filter(
    stato_h24 == "Con H24 entro 500 m"
  )


n_rete_senza_h24_500 <- nrow(
  rete_senza_h24_500
)

n_rete_con_h24_500 <- nrow(
  rete_con_h24_500
)


cat(
  "Nodi senza H24 entro 500 m:",
  n_rete_senza_h24_500,
  "/",
  nrow(rete_800_fig),
  "\n"
)

cat(
  "Nodi con H24 entro 500 m:",
  n_rete_con_h24_500,
  "/",
  nrow(rete_800_fig),
  "\n"
)

cat(
  "Nodi senza H24:",
  paste(
    rete_senza_h24_500$nodo_rete,
    collapse = ", "
  ),
  "\n"
)

cat(
  "Nodi con H24:",
  paste(
    rete_con_h24_500$nodo_rete,
    collapse = ", "
  ),
  "\n"
)


# ------------------------------------------------------------
# 33.6 — MAPPA
# ------------------------------------------------------------

mappa_rete_supply <- ggplot() +
  
  # griglia territoriale
  geom_sf(
    data = hex_model,
    fill = "#FCFCFD",
    color = "#C7CDD2",
    linewidth = 0.16
  ) +
  
  # pool decisionale Top 150
  geom_sf(
    data = hex_candidates,
    fill = "#DDE2FF",
    color = "#FFFFFF",
    linewidth = 0.18
  ) +
  
  # ----------------------------------------------------------
# OFFERTA ESISTENTE
# ----------------------------------------------------------

geom_sf(
  data = competitor_sf,
  aes(
    fill = supply_label,
    shape = supply_label,
    size = supply_label
  ),
  color = "#7A3E00",
  stroke = 0.5
) +
  
  # ----------------------------------------------------------
# NODI CON H24 ENTRO 500 m
#
# Blu elettrico con anello arancione (colore dell'offerta),
# come nel DSS: area interessante, ma già prossima a offerta H24
# ----------------------------------------------------------

geom_sf(
  data = rete_con_h24_500,
  shape = 21,
  size = 5.5,
  fill = COL_HIGHLIGHT,
  color = "#FF6A00",
  stroke = 2
) +
  
  # ----------------------------------------------------------
# NODI SENZA H24 ENTRO 500 m
#
# Blu elettrico pieno:
# area interessante senza H24 automatico vicino
# ----------------------------------------------------------

geom_sf(
  data = rete_senza_h24_500,
  shape = 21,
  size = 5.5,
  fill = COL_HIGHLIGHT,
  color = "white",
  stroke = 1.15
) +
  
  # ----------------------------------------------------------
# NUMERAZIONE
# ----------------------------------------------------------

# numeri bianchi sui nodi pieni

geom_sf_text(
  data = rete_senza_h24_500,
  aes(
    label = nodo_rete
  ),
  size = 3.2,
  fontface = "bold",
  color = "white"
) +
  
  # numeri bianchi anche sui nodi con anello arancione
  
  geom_sf_text(
    data = rete_con_h24_500,
    aes(
      label = nodo_rete
    ),
    size = 3.2,
    fontface = "bold",
    color = "white"
  ) +
  
  # confine comunale
  
  geom_sf(
    data = st_union(hex_model),
    fill = NA,
    color = "#34414A",
    linewidth = 0.32
  ) +
  
  scale_fill_manual(
    values = colori_supply,
    drop = FALSE,
    name = "Offerta esistente"
  ) +
  
  # stesse forme della Figura 10 (offerta esistente)
  scale_shape_manual(
    values = c("Automatico H24" = 24, "Automatico non H24" = 22,
               "Assistito" = 21, "Non verificabile" = 23),
    drop = FALSE,
    name = "Offerta esistente"
  ) +
  
  scale_size_manual(
    values = c("Automatico H24" = 4.2, "Automatico non H24" = 3.3,
               "Assistito" = 2.8, "Non verificabile" = 2.8),
    drop = FALSE,
    name = "Offerta esistente"
  ) +
  
  coord_sf(
    datum = NA
  ) +
  
  tema_mappa_tesi +
  
  theme(
    
    legend.position = "bottom",
    
    legend.direction = "horizontal",
    
    legend.title = element_text(
      size = 9,
      face = "bold",
      color = COL_TEXT
    ),
    
    legend.text = element_text(
      size = 8.5,
      color = COL_TEXT_SECONDARY
    ),
    
    legend.key.width = unit(
      0.9,
      "cm"
    )
  )


# ------------------------------------------------------------
# 33.7 — KPI PANEL
# ------------------------------------------------------------

sintesi_rete_supply <- ggplot() +
  
  xlim(0, 1) +
  ylim(0, 1) +
  
  # ----------------------------------------------------------
# INTESTAZIONE
# ----------------------------------------------------------

annotate(
  "text",
  x = .05,
  y = .91,
  label = "CONFIGURAZIONE PROPOSTA",
  size = 3.7,
  fontface = "bold",
  color = COL_TEXT_SECONDARY,
  hjust = 0
) +
  
  # ----------------------------------------------------------
# NODI TOTALI
# ----------------------------------------------------------

annotate(
  "text",
  x = .05,
  y = .77,
  label = nrow(rete_800_fig),
  size = 10,
  fontface = "bold",
  color = COL_HIGHLIGHT,
  hjust = 0
) +
  
  annotate(
    "text",
    x = .05,
    y = .66,
    label = "nodi di rete",
    size = 4.2,
    fontface = "bold",
    color = COL_TEXT,
    hjust = 0
  ) +
  
  # ----------------------------------------------------------
# KPI GAP H24
# ----------------------------------------------------------

annotate(
  "text",
  x = .05,
  y = .49,
  label = paste0(
    n_rete_senza_h24_500,
    "/",
    nrow(rete_800_fig)
  ),
  size = 8,
  fontface = "bold",
  color = COL_HIGHLIGHT,
  hjust = 0
) +
  
  annotate(
    "text",
    x = .05,
    y = .39,
    label = "senza offerta automatica H24",
    size = 3.8,
    fontface = "bold",
    color = COL_TEXT,
    hjust = 0
  ) +
  
  annotate(
    "text",
    x = .05,
    y = .32,
    label = "entro 500 m",
    size = 3.6,
    color = COL_TEXT_SECONDARY,
    hjust = 0
  ) +
  
  # ----------------------------------------------------------
# LEGENDA DEI NODI
# ----------------------------------------------------------

# nodo pieno

annotate(
  "point",
  x = .08,
  y = .21,
  shape = 21,
  size = 5,
  stroke = 1,
  fill = COL_HIGHLIGHT,
  color = "white"
) +
  
  annotate(
    "text",
    x = .16,
    y = .21,
    label = "senza H24 entro 500 m",
    size = 3.2,
    color = COL_TEXT_SECONDARY,
    hjust = 0
  ) +
  
  # nodo con anello arancione
  
  annotate(
    "point",
    x = .08,
    y = .14,
    shape = 21,
    size = 5,
    stroke = 1.8,
    fill = COL_HIGHLIGHT,
    color = "#FF6A00"
  ) +
  
  annotate(
    "text",
    x = .16,
    y = .14,
    label = "con H24 entro 500 m",
    size = 3.2,
    color = COL_TEXT_SECONDARY,
    hjust = 0
  ) +
  
  # ----------------------------------------------------------
# NUMEROSITÀ SUPPLY
# ----------------------------------------------------------

annotate(
  "text",
  x = .05,
  y = .05,
  label = paste0(
    n_supply_h24,
    " H24 automatiche · ",
    nrow(competitor_sf),
    " location totali"
  ),
  size = 3.1,
  color = COL_TEXT_SECONDARY,
  hjust = 0
) +
  
  theme_void() +
  
  theme(
    plot.margin = margin(
      t = 10,
      r = 4,
      b = 10,
      l = 10
    )
  )


# ------------------------------------------------------------
# 33.8 — COMPOSIZIONE
# ------------------------------------------------------------

fig_6_15 <- (
  
  mappa_rete_supply +
    sintesi_rete_supply +
    
    patchwork::plot_layout(
      widths = c(
        2.55,
        1.15
      )
    )
  
) +
  
  patchwork::plot_annotation(
    
    title =
      "Configurazione proposta della rete e offerta esistente",
    
    subtitle =
      paste0(
        "Scenario Bilanciato · pool Top 150 · ",
        "10 nodi · distanza minima 800 m"
      ),
    
    theme = theme(
      
      plot.title = element_text(
        size = 17,
        face = "bold",
        color = COL_TEXT,
        hjust = 0
      ),
      
      plot.subtitle = element_text(
        size = 11,
        color = COL_TEXT_SECONDARY,
        hjust = 0,
        margin = margin(
          t = 3,
          b = 4
        )
      ),
      
      plot.margin = margin(
        t = 12,
        r = 16,
        b = 8,
        l = 16
      )
    )
  )


# ------------------------------------------------------------
# 33.9 — ESPORTAZIONE
# ------------------------------------------------------------

ggsave(
  filename =
    "outputs/figures/fig_15_rete_proposta_supply.jpg",
  plot = fig_6_15,
  width = 10,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

cat(
  "\nFigura 15 salvata:",
  "outputs/figures/fig_15_rete_proposta_supply.jpg\n"
)
