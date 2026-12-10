# ============================================================
# 05_integrazione_trasporto_pubblico.R
# ACCESS - ACCESSIBILITÀ AL TRASPORTO PUBBLICO URBANO
# ============================================================
#
# Obiettivo:
# integrare nella griglia esagonale di Palermo una misura
# dell'accessibilità al trasporto pubblico urbano AMAT.
#
# ACCESS non rappresenta una componente autonoma della domanda,
# ma una condizione territoriale abilitante.
#
# Misura principale:
# - corse GTFS distinte accessibili entro 500 m
#
# Misure complementari:
# - distanza dalla fermata AMAT più vicina
# - numero di fermate servite entro 500 m
# - numero di linee distinte entro 500 m
#
# Sensitivity analysis:
# - corse distinte entro 300 m
# - corse distinte entro 500 m
# - corse distinte entro 800 m
#
# Giornata GTFS di riferimento:
# - 16 giugno 2026
#
# Unità territoriale:
# - esagoni da 300 m
#
# CRS metrico:
# - EPSG:32633
# ============================================================


# ============================================================
# 1. PACCHETTI E STILE GRAFICO
# ============================================================

library(sf)
library(dplyr)
library(readr)
library(ggplot2)
library(patchwork)

source("pipeline/00_stile_grafici.R")


# ============================================================
# 2. PARAMETRI
# ============================================================

CRS_METRICO <- 32633

DATA_RIFERIMENTO <- as.Date("2026-06-16")

RAGGIO_PRINCIPALE <- 500
RAGGI_SENSITIVITY <- c(300, 500, 800)


# ============================================================
# 3. CARICAMENTO DATI
# ============================================================

hex_grid <- readRDS(
  "data/processed/hex_grid_300m_palermo.rds"
)

fermate_amat <- st_read(
  "data/raw/amat_fermate.geojson",
  quiet = TRUE
)

gtfs_routes <- read_csv(
  "data/raw/amat_gtfs/routes.txt",
  show_col_types = FALSE
)

gtfs_trips <- read_csv(
  "data/raw/amat_gtfs/trips.txt",
  show_col_types = FALSE
)

gtfs_stop_times <- read_csv(
  "data/raw/amat_gtfs/stop_times.txt",
  show_col_types = FALSE
)

gtfs_calendar_dates <- read_csv(
  "data/raw/amat_gtfs/calendar_dates.txt",
  show_col_types = FALSE
)


# ============================================================
# 4. QC INPUT
# ============================================================

stopifnot(nrow(hex_grid) == 2254)
stopifnot(!anyDuplicated(hex_grid$hex_id))

stopifnot(nrow(fermate_amat) > 0)
stopifnot(nrow(gtfs_trips) > 0)
stopifnot(nrow(gtfs_stop_times) > 0)
stopifnot(nrow(gtfs_calendar_dates) > 0)

cat("\n--- QC INPUT ACCESS ---\n")
cat("Esagoni:", nrow(hex_grid), "\n")
cat("Fermate con geometria:", nrow(fermate_amat), "\n")
cat("Trip GTFS:", nrow(gtfs_trips), "\n")
cat("Stop times GTFS:", nrow(gtfs_stop_times), "\n")


# ============================================================
# 5. PREPARAZIONE GEOMETRIE
# ============================================================

hex_grid <- hex_grid %>%
  st_transform(CRS_METRICO)

fermate_amat_utm <- fermate_amat %>%
  st_transform(CRS_METRICO)

# Punto rappresentativo interno di ciascun esagono
hex_centri <- hex_grid %>%
  st_point_on_surface()

# Confine dell'area di studio per le figure
confine_palermo_m <- hex_grid %>%
  summarise(
    geometry = st_union(geometry)
  )


# ============================================================
# 6. DISTANZA DALLA FERMATA AMAT PIÙ VICINA
# ============================================================

idx_nearest <- st_nearest_feature(
  hex_centri,
  fermate_amat_utm
)

dist_amat_nearest_m <- st_distance(
  hex_centri,
  fermate_amat_utm[idx_nearest, ],
  by_element = TRUE
)

hex_accessibilita <- hex_grid %>%
  mutate(
    dist_amat_nearest_m =
      as.numeric(dist_amat_nearest_m)
  )

stopifnot(
  !anyNA(hex_accessibilita$dist_amat_nearest_m)
)


# ============================================================
# 7. PREPARAZIONE CALENDARIO GTFS
# ============================================================

gtfs_calendar_dates <- gtfs_calendar_dates %>%
  mutate(
    data_servizio = as.Date(
      as.character(date),
      format = "%Y%m%d"
    )
  )

# Service ID attivi nella giornata di riferimento
service_ref <- gtfs_calendar_dates %>%
  filter(
    data_servizio == DATA_RIFERIMENTO,
    exception_type == 1
  ) %>%
  pull(service_id) %>%
  unique()

if (length(service_ref) == 0) {
  stop(
    "Nessun service_id GTFS attivo nella giornata di riferimento."
  )
}


# ============================================================
# 8. TRIP ATTIVI NELLA GIORNATA DI RIFERIMENTO
# ============================================================

trips_ref <- gtfs_trips %>%
  filter(
    service_id %in% service_ref
  ) %>%
  select(
    trip_id,
    route_id
  ) %>%
  distinct()

if (nrow(trips_ref) == 0) {
  stop(
    "Nessun trip GTFS attivo nella giornata di riferimento."
  )
}

cat("\n--- SERVIZIO GTFS DI RIFERIMENTO ---\n")
cat(
  "Data:",
  format(DATA_RIFERIMENTO, "%d/%m/%Y"),
  "\n"
)
cat(
  "Corse distinte:",
  n_distinct(trips_ref$trip_id),
  "\n"
)
cat(
  "Linee distinte:",
  n_distinct(trips_ref$route_id),
  "\n"
)


# ============================================================
# 9. ASSOCIAZIONE FERMATE - CORSE - LINEE
# ============================================================

stop_service_ref <- gtfs_stop_times %>%
  inner_join(
    trips_ref,
    by = "trip_id"
  ) %>%
  select(
    stop_id,
    trip_id,
    route_id
  ) %>%
  distinct() %>%
  mutate(
    stop_id_chr = as.character(stop_id)
  )

stop_id_gtfs_ref <- unique(
  stop_service_ref$stop_id_chr
)

fermate_amat_utm <- fermate_amat_utm %>%
  mutate(
    stop_id_chr = as.character(stop_id)
  )


# ============================================================
# 10. QC MATCH GTFS - GEOMETRIE FERMATE
# ============================================================

quota_match_fermate <- mean(
  stop_id_gtfs_ref %in%
    fermate_amat_utm$stop_id_chr
)

cat("\n--- QC MATCH GTFS / GEOMETRIE ---\n")
cat(
  "Fermate GTFS attive:",
  length(stop_id_gtfs_ref),
  "\n"
)
cat(
  "Quota con geometria:",
  round(quota_match_fermate * 100, 1),
  "%\n"
)

if (quota_match_fermate < 0.95) {
  stop(
    "Match GTFS-geometrie inferiore al 95%."
  )
}


# ============================================================
# 11. FERMATE EFFETTIVAMENTE SERVITE
# ============================================================

fermate_ref <- fermate_amat_utm %>%
  filter(
    stop_id_chr %in% stop_id_gtfs_ref
  )

if (nrow(fermate_ref) == 0) {
  stop(
    "Nessuna fermata attiva dispone di geometria."
  )
}

cat(
  "Fermate attive con geometria:",
  nrow(fermate_ref),
  "\n"
)


# ============================================================
# 12. FUNZIONE ACCESSIBILITÀ GTFS
# ============================================================
#
# Per ciascun esagono identifica le fermate servite comprese
# entro il raggio specificato e calcola:
#
# - numero di fermate
# - numero di corse GTFS distinte
# - numero di linee GTFS distinte
#
# Ogni trip_id viene conteggiato una sola volta per esagono,
# anche se attraversa più fermate comprese nello stesso
# catchment.
# ============================================================

calcola_accessibilita_gtfs <- function(raggio_m) {
  
  idx <- st_is_within_distance(
    hex_centri,
    fermate_ref,
    dist = raggio_m
  )
  
  risultato <- lapply(
    idx,
    function(i) {
      
      if (length(i) == 0) {
        
        return(
          c(
            n_fermate = 0,
            n_corse = 0,
            n_linee = 0
          )
        )
      }
      
      stop_ids <- fermate_ref$stop_id_chr[i]
      
      servizi <- stop_service_ref %>%
        filter(
          stop_id_chr %in% stop_ids
        )
      
      c(
        n_fermate =
          n_distinct(stop_ids),
        
        n_corse =
          n_distinct(servizi$trip_id),
        
        n_linee =
          n_distinct(servizi$route_id)
      )
    }
  )
  
  do.call(
    rbind,
    risultato
  )
}


# ============================================================
# 13. ACCESSIBILITÀ - SENSITIVITY 300 / 500 / 800 M
# ============================================================

servizio_300 <-
  calcola_accessibilita_gtfs(300)

servizio_500 <-
  calcola_accessibilita_gtfs(500)

servizio_800 <-
  calcola_accessibilita_gtfs(800)


# ============================================================
# 14. INTEGRAZIONE NEL LAYER ESAGONALE
# ============================================================

hex_accessibilita <-
  hex_accessibilita %>%
  mutate(
    
    n_fermate_amat_500m =
      as.numeric(
        servizio_500[, "n_fermate"]
      ),
    
    corse_distinte_amat_300m =
      as.numeric(
        servizio_300[, "n_corse"]
      ),
    
    corse_distinte_amat_500m =
      as.numeric(
        servizio_500[, "n_corse"]
      ),
    
    corse_distinte_amat_800m =
      as.numeric(
        servizio_800[, "n_corse"]
      ),
    
    linee_distinte_amat_500m =
      as.numeric(
        servizio_500[, "n_linee"]
      )
  )


# ============================================================
# 15. QC FINALE DELLE VARIABILI ACCESS
# ============================================================

stopifnot(
  nrow(hex_accessibilita) == 2254
)

stopifnot(
  !anyDuplicated(hex_accessibilita$hex_id)
)

variabili_access <- c(
  "dist_amat_nearest_m",
  "n_fermate_amat_500m",
  "corse_distinte_amat_300m",
  "corse_distinte_amat_500m",
  "corse_distinte_amat_800m",
  "linee_distinte_amat_500m"
)

if (
  anyNA(
    st_drop_geometry(
      hex_accessibilita
    )[variabili_access]
  )
) {
  stop(
    "Sono presenti NA nelle variabili ACCESS."
  )
}

cat("\n--- QC ACCESS FINALE ---\n")

print(
  summary(
    st_drop_geometry(
      hex_accessibilita
    )[variabili_access]
  )
)


# ============================================================
# 16. SENSITIVITY ANALYSIS
# ============================================================

tab_access_sensibilita <- data.frame(
  
  raggio_m = c(
    300,
    500,
    800
  ),
  
  n_hex_con_servizio = c(
    sum(
      hex_accessibilita$
        corse_distinte_amat_300m > 0
    ),
    sum(
      hex_accessibilita$
        corse_distinte_amat_500m > 0
    ),
    sum(
      hex_accessibilita$
        corse_distinte_amat_800m > 0
    )
  ),
  
  quota_hex = c(
    mean(
      hex_accessibilita$
        corse_distinte_amat_300m > 0
    ),
    mean(
      hex_accessibilita$
        corse_distinte_amat_500m > 0
    ),
    mean(
      hex_accessibilita$
        corse_distinte_amat_800m > 0
    )
  ),
  
  mediana_corse = c(
    median(
      hex_accessibilita$
        corse_distinte_amat_300m
    ),
    median(
      hex_accessibilita$
        corse_distinte_amat_500m
    ),
    median(
      hex_accessibilita$
        corse_distinte_amat_800m
    )
  ),
  
  media_corse = c(
    mean(
      hex_accessibilita$
        corse_distinte_amat_300m
    ),
    mean(
      hex_accessibilita$
        corse_distinte_amat_500m
    ),
    mean(
      hex_accessibilita$
        corse_distinte_amat_800m
    )
  ),
  
  max_corse = c(
    max(
      hex_accessibilita$
        corse_distinte_amat_300m
    ),
    max(
      hex_accessibilita$
        corse_distinte_amat_500m
    ),
    max(
      hex_accessibilita$
        corse_distinte_amat_800m
    )
  )
)

print(tab_access_sensibilita)


# ============================================================
# 17. STABILITÀ TRA I TRE RAGGI
# ============================================================

cor_access_sensibilita <- cor(
  hex_accessibilita %>%
    st_drop_geometry() %>%
    select(
      corse_distinte_amat_300m,
      corse_distinte_amat_500m,
      corse_distinte_amat_800m
    ),
  method = "spearman"
)

cat(
  "\n--- CORRELAZIONI SPEARMAN 300/500/800 M ---\n"
)

print(
  round(
    cor_access_sensibilita,
    3
  )
)


# ============================================================
# 18. TABELLA DI SINTESI ACCESS
# ============================================================

tab_accessibilita <- data.frame(
  
  indicatore = c(
    "Distanza dalla fermata più vicina (m)",
    "Fermate servite entro 500 m",
    "Corse distinte entro 500 m",
    "Linee distinte entro 500 m"
  ),
  
  media = c(
    mean(
      hex_accessibilita$
        dist_amat_nearest_m
    ),
    mean(
      hex_accessibilita$
        n_fermate_amat_500m
    ),
    mean(
      hex_accessibilita$
        corse_distinte_amat_500m
    ),
    mean(
      hex_accessibilita$
        linee_distinte_amat_500m
    )
  ),
  
  mediana = c(
    median(
      hex_accessibilita$
        dist_amat_nearest_m
    ),
    median(
      hex_accessibilita$
        n_fermate_amat_500m
    ),
    median(
      hex_accessibilita$
        corse_distinte_amat_500m
    ),
    median(
      hex_accessibilita$
        linee_distinte_amat_500m
    )
  ),
  
  minimo = c(
    min(
      hex_accessibilita$
        dist_amat_nearest_m
    ),
    min(
      hex_accessibilita$
        n_fermate_amat_500m
    ),
    min(
      hex_accessibilita$
        corse_distinte_amat_500m
    ),
    min(
      hex_accessibilita$
        linee_distinte_amat_500m
    )
  ),
  
  massimo = c(
    max(
      hex_accessibilita$
        dist_amat_nearest_m
    ),
    max(
      hex_accessibilita$
        n_fermate_amat_500m
    ),
    max(
      hex_accessibilita$
        corse_distinte_amat_500m
    ),
    max(
      hex_accessibilita$
        linee_distinte_amat_500m
    )
  )
)

print(tab_accessibilita)


# ============================================================
# 19. ESPORTAZIONE TABELLE
# ============================================================

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  tab_accessibilita,
  "outputs/tables/tab_6_accessibilita.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  tab_access_sensibilita,
  "outputs/tables/tab_6_accessibilita_sensibilita.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ============================================================
# 20. LAYER ANALITICO FINALE
# ============================================================

hex_accessibilita_final <-
  hex_accessibilita %>%
  select(
    hex_id,
    dist_amat_nearest_m,
    n_fermate_amat_500m,
    corse_distinte_amat_300m,
    corse_distinte_amat_500m,
    corse_distinte_amat_800m,
    linee_distinte_amat_500m,
    geometry
  )


# ============================================================
# 21. FIGURA 6.6 - ACCESSIBILITÀ AL TRASPORTO PUBBLICO
# ============================================================
#
# Rappresentazione della dimensione ACCESS.
#
# Variabile principale:
# corse GTFS AMAT distinte accessibili entro 500 m
# dal punto rappresentativo di ciascun esagono.
#
# Gli esagoni senza servizio entro 500 m sono rappresentati
# con la base territoriale neutra.
#
# Il pannello laterale sintetizza:
#
# - esagoni con servizio entro 500 m;
# - quota della griglia servita;
# - mediana delle corse negli esagoni serviti;
# - massimo delle corse accessibili entro 500 m.
# ============================================================


# ------------------------------------------------------------
# 21.1 VARIABILE GRAFICA
# ------------------------------------------------------------

hex_accessibilita_plot <-
  hex_accessibilita_final %>%
  mutate(
    access_500m_plot =
      if_else(
        corse_distinte_amat_500m > 0,
        corse_distinte_amat_500m,
        NA_real_
      )
  )


# ------------------------------------------------------------
# 21.2 KPI
# ------------------------------------------------------------

kpi_access_esagoni <-
  sum(
    hex_accessibilita_final$
      corse_distinte_amat_500m > 0,
    na.rm = TRUE
  )

kpi_access_quota <-
  mean(
    hex_accessibilita_final$
      corse_distinte_amat_500m > 0,
    na.rm = TRUE
  )

kpi_access_mediana <-
  median(
    hex_accessibilita_final$
      corse_distinte_amat_500m[
        hex_accessibilita_final$
          corse_distinte_amat_500m > 0
      ],
    na.rm = TRUE
  )

kpi_access_massimo <-
  max(
    hex_accessibilita_final$
      corse_distinte_amat_500m,
    na.rm = TRUE
  )


# ------------------------------------------------------------
# 21.3 MAPPA ACCESS
# ------------------------------------------------------------

fig_mappa_access <-
  ggplot() +
  
  # ----------------------------------------------------------
# TERRITORIO / GRIGLIA STANDARD
# ----------------------------------------------------------

geom_sf(
  data = hex_accessibilita_final,
  fill = "#FCFCFD",
  color = "#C7CDD2",
  linewidth = 0.16
) +
  
  
  # ----------------------------------------------------------
# ESAGONI CON ACCESSIBILITÀ > 0
# ----------------------------------------------------------

geom_sf(
  data = hex_accessibilita_plot,
  aes(
    fill = access_500m_plot
  ),
  color = "#C7CDD2",
  linewidth = 0.10
) +
  

# ----------------------------------------------------------
# PALETTE ACCESS
# ----------------------------------------------------------

scale_fill_gradientn(
  
  colours = c(
    "#F5F1FE",
    "#E2D7FC",
    "#C4AEFA",
    "#A07CF7",
    "#7442E0",
    "#4C1D95"
  ),
  
  values = scales::rescale(
    c(
      0,
      0.15,
      0.35,
      0.55,
      0.78,
      1
    )
  ),
  
  trans = "identity",
  
  labels = scales::label_number(
    accuracy = 1,
    big.mark = ".",
    decimal.mark = ","
  ),
  
  na.value = NA,
  
  name =
    "Corse distinte\nentro 500 m"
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
        size = 8.5,
        color = COL_TEXT_SECONDARY
      ),
    
    legend.key.height =
      unit(
        14,
        "mm"
      ),
    
    legend.key.width =
      unit(
        3.5,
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
# 21.4 PANNELLO KPI
# ------------------------------------------------------------

fig_kpi_access <-
  ggplot() +
  
  # ----------------------------------------------------------
# KPI 1
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.88,
  label = format(
    kpi_access_esagoni,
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
    y = 0.82,
    label = "esagoni serviti",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.8,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 0.82,
    y = 0.74,
    yend = 0.74,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # ----------------------------------------------------------
# KPI 2
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.64,
  label = scales::percent(
    kpi_access_quota,
    accuracy = 0.1,
    decimal.mark = ","
  ),
  hjust = 0,
  family = FONT_FAMILY,
  fontface = "bold",
  size = 8,
  color = COL_ACCESS
) +
  
  annotate(
    "text",
    x = 0,
    y = 0.58,
    label = "della griglia servita",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.8,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 0.82,
    y = 0.50,
    yend = 0.50,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # ----------------------------------------------------------
# KPI 3
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.40,
  label = format(
    round(kpi_access_mediana),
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
    y = 0.34,
    label = "corse mediane",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.8,
    color = COL_TEXT_SECONDARY
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.295,
    label = "negli esagoni serviti",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.1,
    color = COL_TEXT_CAPTION
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 0.82,
    y = 0.22,
    yend = 0.22,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # ----------------------------------------------------------
# KPI 4
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.12,
  label = format(
    kpi_access_massimo,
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
    y = 0.06,
    label = "massimo entro 500 m",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.8,
    color = COL_TEXT_SECONDARY
  ) +
  
  
  # ----------------------------------------------------------
# SPAZIO GRAFICO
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
# 21.5 COMPOSIZIONE PATCHWORK
# ------------------------------------------------------------

fig_accessibilita_amat <-
  
  (
    fig_mappa_access |
      fig_kpi_access
  ) +
  
  patchwork::plot_layout(
    widths = c(
      3.15,
      1
    )
  ) +
  
  patchwork::plot_annotation(
    
    title =
      "Accessibilità al trasporto pubblico urbano",
    
    subtitle =
      paste0(
        "Corse AMAT programmate distinte ",
        "accessibili entro 500 m"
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


# ============================================================
# 22. SALVATAGGIO FIGURA
# ============================================================

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)


path_fig_access <-
  paste0(
    "outputs/figures/",
    "fig_06_accessibilita_trasporto_pubblico_500m_palermo.jpg"
  )


salva_figura_tesi(
  plot = fig_accessibilita_amat,
  filename = path_fig_access,
  width = FIG_WIDTH,
  height = FIG_HEIGHT
)


cat(
  "\nFigura ACCESS:",
  file.exists(path_fig_access),
  "\n"
)

cat(
  "Esagoni serviti:",
  kpi_access_esagoni,
  "\n"
)

cat(
  "Quota griglia servita:",
  round(
    kpi_access_quota * 100,
    1
  ),
  "%\n"
)

cat(
  "Mediana corse negli esagoni serviti:",
  kpi_access_mediana,
  "\n"
)

cat(
  "Massimo corse entro 500 m:",
  kpi_access_massimo,
  "\n"
)


# ============================================================
# 23. SALVATAGGIO LAYER FINALE
# ============================================================

saveRDS(
  hex_accessibilita_final,
  "data/processed/hex_accessibilita_amat_300m_palermo.rds"
)

st_write(
  hex_accessibilita_final,
  "data/processed/hex_accessibilita_amat_300m_palermo.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)


# ============================================================
# 24. QC OUTPUT
# ============================================================

stopifnot(
  file.exists(
    "data/processed/hex_accessibilita_amat_300m_palermo.rds"
  )
)

stopifnot(
  file.exists(
    "data/processed/hex_accessibilita_amat_300m_palermo.geojson"
  )
)

stopifnot(
  file.exists(
    "outputs/tables/tab_6_accessibilita.csv"
  )
)

stopifnot(
  file.exists(
    "outputs/tables/tab_6_accessibilita_sensibilita.csv"
  )
)

stopifnot(
  file.exists(
    "outputs/figures/fig_06_accessibilita_trasporto_pubblico_500m_palermo.jpg"
  )
)

cat(
  "\n============================================================\n",
  "05_integrazione_trasporto_pubblico.R COMPLETATO\n",
  "============================================================\n"
)

