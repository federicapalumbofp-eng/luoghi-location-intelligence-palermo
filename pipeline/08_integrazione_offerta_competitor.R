# ============================================================
# 08_integrazione_offerta_competitor.R
#
# LOCATION INTELLIGENCE PALERMO
# Integrazione dell'offerta esistente di deposito bagagli
#
# INPUT
# - data/processed/hex_grid_300m_palermo.rds
# - data/raw/competitors_palermo_verifica_supply_4.csv
#
# OUTPUT
# - data/processed/competition_locations_palermo.rds
# - data/processed/competition_locations_palermo.geojson
# - data/processed/hex_competition_300m_palermo.rds
# - data/processed/hex_competition_300m_palermo.geojson
# - outputs/tables/tab_6_competitor.csv
# - outputs/tables/tab_6_competitor_esposizione.csv
# - outputs/figures/fig_09_offerta_competitor_palermo.jpg
#
# NOTA METODOLOGICA
# L'offerta esistente è utilizzata come informazione di contesto
# competitivo e non come criterio di screening della domanda.
#
# Le location sono distinte in:
# - automatiche H24;
# - automatiche non H24;
# - assistite;
# - non verificabili.
#
# Le 6 location NON_VERIFICABILE restano distinte dal flag
# territoriale che indica la presenza di almeno una di esse
# entro 500 m da un esagono.
# ============================================================


# ============================================================
# 0. PACCHETTI E STILE
# ============================================================

library(sf)
library(dplyr)
library(readr)
library(ggplot2)

source("pipeline/00_stile_grafici.R")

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


# ============================================================
# 1. CARICAMENTO DELLA BASE SPAZIALE
# ============================================================

hex_grid <- readRDS(
  "data/processed/hex_grid_300m_palermo.rds"
)

stopifnot(
  inherits(hex_grid, "sf"),
  "hex_id" %in% names(hex_grid),
  nrow(hex_grid) == 2254
)

cat("\n============================================\n")
cat("08 — INTEGRAZIONE OFFERTA COMPETITOR\n")
cat("============================================\n")

cat("\nEsagoni caricati:", nrow(hex_grid), "\n")
cat("CRS:", st_crs(hex_grid)$epsg, "\n")


# Perimetro dell'area di studio
palermo_outline <- hex_grid %>%
  summarise(
    geometry = st_union(geometry)
  )


# Punto rappresentativo interno di ogni esagono
# Utilizzato per tutte le misure di prossimità.
hex_pts <- st_point_on_surface(hex_grid)


# ============================================================
# 2. CARICAMENTO DEL MASTER CONSOLIDATO DELL'OFFERTA
# ============================================================

path_supply <-
  "data/raw/competitors_palermo_verifica_supply_4.csv"

supply_raw <- read_csv(
  path_supply,
  show_col_types = FALSE
)


# ============================================================
# 3. QC DEL MASTER
# ============================================================

classi_attese <- c(
  "AUTOMATICO_H24",
  "AUTOMATICO_NON_H24",
  "ASSISTITO",
  "NON_VERIFICABILE"
)

stopifnot(
  all(c("LAT", "LON", "tipo_supply") %in% names(supply_raw)),
  nrow(supply_raw) == 64,
  all(supply_raw$tipo_supply %in% classi_attese)
)


qc_supply <- supply_raw %>%
  count(
    tipo_supply,
    name = "n_location"
  ) %>%
  arrange(desc(n_location))


cat("\n--- CLASSIFICAZIONE DELLE LOCATION ---\n")
print(qc_supply)

cat(
  "\nLocation totali:", nrow(supply_raw),
  "\nCon coordinate:",
  sum(!is.na(supply_raw$LAT) & !is.na(supply_raw$LON)),
  "\nSenza coordinate:",
  sum(is.na(supply_raw$LAT) | is.na(supply_raw$LON)),
  "\n"
)


# Controlli bloccanti sulla versione consolidata verificata
stopifnot(
  sum(is.na(supply_raw$LAT) | is.na(supply_raw$LON)) == 0,
  sum(supply_raw$tipo_supply == "ASSISTITO") == 48,
  sum(supply_raw$tipo_supply == "AUTOMATICO_H24") == 5,
  sum(supply_raw$tipo_supply == "AUTOMATICO_NON_H24") == 5,
  sum(supply_raw$tipo_supply == "NON_VERIFICABILE") == 6
)


# ============================================================
# 4. SPAZIALIZZAZIONE DELLE LOCATION
# ============================================================

competition_sf <- supply_raw %>%
  st_as_sf(
    coords = c("LON", "LAT"),
    crs = 4326,
    remove = FALSE
  ) %>%
  st_transform(
    st_crs(hex_grid)
  )


# ============================================================
# 5. QC SPAZIALE
# ============================================================

competition_sf <- competition_sf %>%
  mutate(
    dentro_area_studio =
      lengths(
        st_intersects(
          geometry,
          palermo_outline
        )
      ) > 0
  )


cat("\n--- LOCATION NELL'AREA DI STUDIO ---\n")

print(
  table(
    competition_sf$dentro_area_studio,
    useNA = "ifany"
  )
)


if (any(!competition_sf$dentro_area_studio)) {
  
  cat("\nATTENZIONE — location fuori area di studio:\n")
  
  print(
    competition_sf %>%
      filter(!dentro_area_studio) %>%
      st_drop_geometry()
  )
}


# ============================================================
# 6. SEPARAZIONE PER FORMATO DI SERVIZIO
# ============================================================

competition_h24 <- competition_sf %>%
  filter(
    tipo_supply == "AUTOMATICO_H24"
  )

competition_auto_non_h24 <- competition_sf %>%
  filter(
    tipo_supply == "AUTOMATICO_NON_H24"
  )

competition_assistito <- competition_sf %>%
  filter(
    tipo_supply == "ASSISTITO"
  )

competition_non_verificabile <- competition_sf %>%
  filter(
    tipo_supply == "NON_VERIFICABILE"
  )

competition_verified <- competition_sf %>%
  filter(
    tipo_supply != "NON_VERIFICABILE"
  )


stopifnot(
  nrow(competition_h24) == 5,
  nrow(competition_auto_non_h24) == 5,
  nrow(competition_assistito) == 48,
  nrow(competition_non_verificabile) == 6,
  nrow(competition_verified) == 58
)


# ============================================================
# 7. FUNZIONI DI PROSSIMITÀ
# ============================================================

count_within <- function(points_from, points_to, radius_m) {
  
  lengths(
    st_is_within_distance(
      points_from,
      points_to,
      dist = radius_m
    )
  )
}


nearest_distance <- function(points_from, points_to) {
  
  nearest_id <- st_nearest_feature(
    points_from,
    points_to
  )
  
  as.numeric(
    st_distance(
      points_from,
      points_to[nearest_id, ],
      by_element = TRUE
    )
  )
}


# ============================================================
# 8. INDICATORI TERRITORIALI DI OFFERTA
# ============================================================

# ------------------------------------------------------------
# 8.1 Conteggi per formato entro 500 m
# ------------------------------------------------------------

n_supply_h24_500m <-
  count_within(
    hex_pts,
    competition_h24,
    500
  )

n_supply_auto_non_h24_500m <-
  count_within(
    hex_pts,
    competition_auto_non_h24,
    500
  )

n_supply_assistito_500m <-
  count_within(
    hex_pts,
    competition_assistito,
    500
  )

n_supply_non_verificabile_500m <-
  count_within(
    hex_pts,
    competition_non_verificabile,
    500
  )


# ------------------------------------------------------------
# 8.2 Distanze
# ------------------------------------------------------------

dist_supply_h24_nearest_m <-
  nearest_distance(
    hex_pts,
    competition_h24
  )

dist_supply_verified_nearest_m <-
  nearest_distance(
    hex_pts,
    competition_verified
  )


# ------------------------------------------------------------
# 8.3 Layer esagonale
# ------------------------------------------------------------

hex_competition <- hex_grid %>%
  mutate(
    
    n_supply_h24_500m =
      n_supply_h24_500m,
    
    n_supply_auto_non_h24_500m =
      n_supply_auto_non_h24_500m,
    
    n_supply_assistito_500m =
      n_supply_assistito_500m,
    
    n_supply_non_verificabile_500m =
      n_supply_non_verificabile_500m,
    
    dist_supply_h24_nearest_m =
      dist_supply_h24_nearest_m,
    
    dist_supply_verified_nearest_m =
      dist_supply_verified_nearest_m,
    
    # Profilo dell'offerta VERIFICATA.
    # La presenza di supply non verificabile è mantenuta
    # in una variabile separata.
    profilo_supply = case_when(
      
      n_supply_h24_500m > 0 ~
        "Automatico H24 presente",
      
      n_supply_auto_non_h24_500m > 0 ~
        "Automatico non H24 presente",
      
      n_supply_assistito_500m > 0 ~
        "Solo offerta assistita",
      
      TRUE ~
        "Nessuna offerta verificata"
    ),
    
    # ATTENZIONE:
    # questo è un flag dell'ESAGONO, non il numero di
    # competitor da verificare.
    supply_incerto_500m =
      n_supply_non_verificabile_500m > 0
  )


# ============================================================
# 9. QUALITY CONTROL DEL LAYER TERRITORIALE
# ============================================================

stopifnot(
  nrow(hex_competition) == nrow(hex_grid),
  !anyDuplicated(hex_competition$hex_id),
  !anyNA(hex_competition$n_supply_h24_500m),
  !anyNA(hex_competition$n_supply_auto_non_h24_500m),
  !anyNA(hex_competition$n_supply_assistito_500m),
  !anyNA(hex_competition$n_supply_non_verificabile_500m),
  !anyNA(hex_competition$dist_supply_h24_nearest_m),
  !anyNA(hex_competition$dist_supply_verified_nearest_m)
)


cat("\n--- PROFILO TERRITORIALE DELL'OFFERTA ---\n")

qc_profili <- hex_competition %>%
  st_drop_geometry() %>%
  count(
    profilo_supply,
    name = "n_hex"
  ) %>%
  mutate(
    quota_hex =
      n_hex / nrow(hex_competition)
  ) %>%
  arrange(desc(n_hex))

print(qc_profili)


cat("\n--- INCERTEZZA TERRITORIALE ---\n")

qc_incertezza <- hex_competition %>%
  st_drop_geometry() %>%
  count(
    supply_incerto_500m,
    name = "n_hex"
  ) %>%
  mutate(
    quota_hex =
      n_hex / nrow(hex_competition)
  )

print(qc_incertezza)


cat(
  "\nIMPORTANTE:\n",
  "Location NON_VERIFICABILE:",
  nrow(competition_non_verificabile),
  "\nEsagoni con almeno una location NON_VERIFICABILE entro 500 m:",
  sum(hex_competition$supply_incerto_500m),
  "\n"
)


# ============================================================
# 10. TABELLE DI SINTESI
# ============================================================

tab_competitor <- competition_sf %>%
  st_drop_geometry() %>%
  count(
    tipo_supply,
    name = "n_location"
  ) %>%
  mutate(
    quota_location =
      n_location / sum(n_location)
  ) %>%
  arrange(desc(n_location))


write.csv(
  tab_competitor,
  "outputs/tables/tab_6_competitor.csv",
  row.names = FALSE
)


tab_competitor_esposizione <- bind_rows(
  
  data.frame(
    indicatore =
      "Automatico H24 entro 500 m",
    n_hex =
      sum(hex_competition$n_supply_h24_500m > 0)
  ),
  
  data.frame(
    indicatore =
      "Automatico non H24 entro 500 m",
    n_hex =
      sum(
        hex_competition$n_supply_auto_non_h24_500m > 0
      )
  ),
  
  data.frame(
    indicatore =
      "Offerta assistita entro 500 m",
    n_hex =
      sum(
        hex_competition$n_supply_assistito_500m > 0
      )
  ),
  
  data.frame(
    indicatore =
      "Offerta non verificabile entro 500 m",
    n_hex =
      sum(
        hex_competition$n_supply_non_verificabile_500m > 0
      )
  )
  
) %>%
  mutate(
    quota_hex =
      n_hex / nrow(hex_competition)
  )


write.csv(
  tab_competitor_esposizione,
  "outputs/tables/tab_6_competitor_esposizione.csv",
  row.names = FALSE
)


cat("\n--- TABELLA OFFERTA ---\n")
print(tab_competitor)

cat("\n--- TABELLA ESPOSIZIONE TERRITORIALE ---\n")
print(tab_competitor_esposizione)


# ============================================================
# 11. SALVATAGGIO DEI LAYER
# ============================================================

saveRDS(
  competition_sf,
  "data/processed/competition_locations_palermo.rds"
)

st_write(
  competition_sf,
  "data/processed/competition_locations_palermo.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)


saveRDS(
  hex_competition,
  "data/processed/hex_competition_300m_palermo.rds"
)

st_write(
  hex_competition,
  "data/processed/hex_competition_300m_palermo.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)


stopifnot(
  file.exists(
    "data/processed/competition_locations_palermo.rds"
  ),
  file.exists(
    "data/processed/competition_locations_palermo.geojson"
  ),
  file.exists(
    "data/processed/hex_competition_300m_palermo.rds"
  ),
  file.exists(
    "data/processed/hex_competition_300m_palermo.geojson"
  )
)

# ============================================================
# 12. FIGURA 6.9 — OFFERTA COMPETITOR
# ============================================================

library(patchwork)


# ------------------------------------------------------------
# 12.1 ETICHETTE E ORDINE DELLE CATEGORIE
# ------------------------------------------------------------

competition_map <-
  competition_sf %>%
  mutate(
    
    tipo_supply_label = case_when(
      
      tipo_supply == "AUTOMATICO_H24" ~
        "Automatico H24",
      
      tipo_supply == "AUTOMATICO_NON_H24" ~
        "Automatico non H24",
      
      tipo_supply == "ASSISTITO" ~
        "Assistito",
      
      tipo_supply == "NON_VERIFICABILE" ~
        "Non verificabile",
      
      TRUE ~ tipo_supply
    ),
    
    tipo_supply_label = factor(
      tipo_supply_label,
      levels = c(
        "Automatico H24",
        "Automatico non H24",
        "Assistito",
        "Non verificabile"
      )
    )
  )


# ------------------------------------------------------------
# 12.2 PALETTE E SIMBOLI
# ------------------------------------------------------------

# Offerta automatica:
# colori più forti e immediatamente riconoscibili.
#
# Offerta assistita:
# colore più neutro perché rappresenta la componente
# quantitativamente prevalente ma meno direttamente
# confrontabile con il servizio oggetto della tesi.
#
# Non verificabile:
# grigio scuro + simbolo distinto.

palette_competitor <- c(
  "Automatico H24" = "#FF6A00",
  "Automatico non H24" = "#FFA31A",
  "Assistito" = "#FFD166",
  "Non verificabile" = "#FFF1CC"
)

shape_competitor <- c(
  "Automatico H24" = 24,
  "Automatico non H24" = 22,
  "Assistito" = 21,
  "Non verificabile" = 23
)

# Arancioni più scuri per i numeri del pannello (leggibili su bianco)
palette_competitor_testo <- c(
  "Automatico H24" = "#E05A00",
  "Automatico non H24" = "#D98200",
  "Assistito" = "#B88A00",
  "Non verificabile" = "#B88A00"
)

# Bordo dei simboli: marrone scuro, così anche i toni chiari restano visibili
COL_SUPPLY_BORDO <- "#7A3E00"


# ------------------------------------------------------------
# 12.3 KPI
# ------------------------------------------------------------

kpi_location_totali <-
  nrow(competition_sf)

kpi_location_verificate <-
  nrow(competition_verified)

kpi_location_non_verificabili <-
  nrow(competition_non_verificabile)

kpi_h24 <-
  nrow(competition_h24)

kpi_auto_non_h24 <-
  nrow(competition_auto_non_h24)

kpi_assistite <-
  nrow(competition_assistito)


# ------------------------------------------------------------
# 12.4 MAPPA
# ------------------------------------------------------------

fig_mappa_competitor <-
  ggplot() +
  
  # ----------------------------------------------------------
# GRIGLIA TERRITORIALE
# ----------------------------------------------------------

geom_sf(
  data = hex_grid,
  fill = "#FCFCFD",
  color = "#C7CDD2",
  linewidth = 0.16
) +
  
  
  # ----------------------------------------------------------
# LOCATION COMPETITOR
# ----------------------------------------------------------

# ----------------------------------------------------------
# LOCATION COMPETITOR
# ordine dei layer:
# assistiti → non verificabili → automatici non H24 → H24
# ----------------------------------------------------------

# Assistiti
geom_sf(
  data = competition_map %>%
    filter(
      tipo_supply_label == "Assistito"
    ),
  aes(
    fill = tipo_supply_label,
    shape = tipo_supply_label
  ),
  size = 3.6,
  color = COL_SUPPLY_BORDO,
  stroke = 0.6
) +
  
  # Non verificabili
  geom_sf(
    data = competition_map %>%
      filter(
        tipo_supply_label == "Non verificabile"
      ),
    aes(
      fill = tipo_supply_label,
      shape = tipo_supply_label
    ),
    size = 3.6,
    color = COL_SUPPLY_BORDO,
    stroke = 0.6
  ) +
  
  # Automatici non H24
  geom_sf(
    data = competition_map %>%
      filter(
        tipo_supply_label == "Automatico non H24"
      ),
    aes(
      fill = tipo_supply_label,
      shape = tipo_supply_label
    ),
    size = 4.2,
    color = COL_SUPPLY_BORDO,
    stroke = 0.6
  ) +
  
  # Automatici H24
  geom_sf(
    data = competition_map %>%
      filter(
        tipo_supply_label == "Automatico H24"
      ),
    aes(
      fill = tipo_supply_label,
      shape = tipo_supply_label
    ),
    size = 5.2,
    color = COL_SUPPLY_BORDO,
    stroke = 0.6
  ) +
  
  
  # ----------------------------------------------------------
# CONTORNO COMUNALE
# ----------------------------------------------------------

geom_sf(
  data = palermo_outline,
  fill = NA,
  color = "#34414A",
  linewidth = 0.32
) +
  
  
  # ----------------------------------------------------------
# SCALE
# ----------------------------------------------------------

scale_fill_manual(
  name = "Formato di servizio",
  values = palette_competitor,
  drop = FALSE
) +
  
  scale_shape_manual(
    name = "Formato di servizio",
    values = shape_competitor,
    drop = FALSE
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
        fill = "#FFFFFF",
        color = NA
      ),
    
    panel.background =
      element_rect(
        fill = "#FFFFFF",
        color = NA
      ),
    
    legend.position = "right",
    
    legend.title =
      element_text(
        size = 9.5,
        face = "bold",
        color = "#17212B"
      ),
    
    legend.text =
      element_text(
        size = 8.5,
        color = "#53606B"
      ),
    
    legend.key.height =
      unit(
        7,
        "mm"
      ),
    
    legend.spacing.y =
      unit(
        1.5,
        "mm"
      ),
    
    plot.margin =
      margin(
        t = 0,
        r = 8,
        b = 0,
        l = 0
      )
  )


# ------------------------------------------------------------
# 12.5 PANNELLO KPI
# ------------------------------------------------------------

fig_kpi_competitor <-
  ggplot() +
  
  
  # ----------------------------------------------------------
# KPI 1 — TOTALE
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.92,
  label = kpi_location_totali,
  hjust = 0,
  size = 10,
  fontface = "bold",
  color = "#17212B"
) +
  
  annotate(
    "text",
    x = 0,
    y = 0.865,
    label = "location censite",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.815,
    label = paste0(
      kpi_location_verificate,
      " verificate · ",
      kpi_location_non_verificabili,
      " in verifica"
    ),
    hjust = 0,
    size = 3.7,
    color = "#66727C"
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 1,
    y = 0.75,
    yend = 0.75,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # ----------------------------------------------------------
# KPI 2 — AUTOMATICO H24
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.65,
  label = kpi_h24,
  hjust = 0,
  size = 9,
  fontface = "bold",
  color = palette_competitor_testo[
    "Automatico H24"
  ]
) +
  
  annotate(
    "text",
    x = 0,
    y = 0.595,
    label = "automatiche H24",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 1,
    y = 0.52,
    yend = 0.52,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # ----------------------------------------------------------
# KPI 3 — AUTOMATICO NON H24
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.42,
  label = kpi_auto_non_h24,
  hjust = 0,
  size = 9,
  fontface = "bold",
  color = palette_competitor_testo[
    "Automatico non H24"
  ]
) +
  
  annotate(
    "text",
    x = 0,
    y = 0.365,
    label = "automatiche non H24",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 1,
    y = 0.29,
    yend = 0.29,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # ----------------------------------------------------------
# KPI 4 — ASSISTITE
# ----------------------------------------------------------

annotate(
  "text",
  x = 0,
  y = 0.19,
  label = kpi_assistite,
  hjust = 0,
  size = 9,
  fontface = "bold",
  color = palette_competitor_testo[
    "Assistito"
  ]
) +
  
  annotate(
    "text",
    x = 0,
    y = 0.135,
    label = "location assistite",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  xlim(
    0,
    1
  ) +
  
  ylim(
    0,
    1
  ) +
  
  theme_void(
    base_family = FONT_FAMILY
  ) +
  
  theme(
    
    plot.background =
      element_rect(
        fill = "#FFFFFF",
        color = NA
      ),
    
    plot.margin =
      margin(
        t = 0,
        r = 8,
        b = 0,
        l = 8
      )
  )


# ------------------------------------------------------------
# 12.6 COMPOSIZIONE PATCHWORK
# ------------------------------------------------------------

fig_competitor <-
  fig_mappa_competitor +
  fig_kpi_competitor +
  
  patchwork::plot_layout(
    widths = c(
      3.15,
      1
    )
  ) +
  
  patchwork::plot_annotation(
    
    title =
      "Offerta esistente di deposito bagagli",
    
    subtitle =
      "Location censite a Palermo distinte per formato di servizio",
    
    theme =
      theme(
        
        plot.title =
          element_text(
            family = FONT_FAMILY,
            size = 17,
            face = "bold",
            color = "#17212B",
            hjust = 0,
            margin = margin(
              b = 5
            )
          ),
        
        plot.subtitle =
          element_text(
            family = FONT_FAMILY,
            size = 11,
            color = "#53606B",
            hjust = 0,
            margin = margin(
              b = 12
            )
          ),
        
        plot.background =
          element_rect(
            fill = "#FFFFFF",
            color = NA
          ),
        
        plot.margin =
          margin(
            t = 14,
            r = 16,
            b = 12,
            l = 16
          )
      )
  )


# ------------------------------------------------------------
# 12.7 ESPORTAZIONE
# ------------------------------------------------------------

path_fig_competitor <-
  paste0(
    "outputs/figures/",
    "fig_09_offerta_competitor_palermo.jpg"
  )


ggsave(
  filename = path_fig_competitor,
  plot = fig_competitor,
  device = "jpeg",
  width = 10,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "#FFFFFF"
)


cat(
  "\nFigura competitor:",
  file.exists(path_fig_competitor),
  "\n"
)


# ============================================================
# 13. RIEPILOGO FINALE
# ============================================================

cat("\n============================================\n")
cat("08 COMPLETATO\n")
cat("============================================\n")

cat(
  "Location censite:",
  nrow(competition_sf),
  "\n"
)

cat(
  "Location verificate:",
  nrow(competition_verified),
  "\n"
)

cat(
  "  - Automatiche H24:",
  nrow(competition_h24),
  "\n"
)

cat(
  "  - Automatiche non H24:",
  nrow(competition_auto_non_h24),
  "\n"
)

cat(
  "  - Assistite:",
  nrow(competition_assistito),
  "\n"
)

cat(
  "Location non verificabili:",
  nrow(competition_non_verificabile),
  "\n"
)

cat(
  "Esagoni con supply non verificabile entro 500 m:",
  sum(hex_competition$supply_incerto_500m),
  "\n"
)

cat(
  "\nATTENZIONE:",
  "quest'ultimo valore è un numero di ESAGONI,",
  "non un numero di competitor.\n"
)

cat("\nScript completato correttamente.\n")

