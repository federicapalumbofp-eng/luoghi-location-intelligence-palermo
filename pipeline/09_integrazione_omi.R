# ============================================================
# 09_integrazione_omi.R
#
# LOCATION INTELLIGENCE PALERMO
# Integrazione del contesto immobiliare commerciale OMI
#
# INPUT
# - data/processed/hex_grid_300m_palermo.rds   (script 01)
# - data/processed/omi_palermo.csv             (script P07 – valori OMI I semestre 2026)
# - data/processed/zone_omi_palermo.geojson    (script P07 – zone OMI I semestre 2026)
#
# OUTPUT
# - data/processed/hex_omi_context_300m_palermo.rds
# - data/processed/hex_omi_context_300m_palermo.geojson
# - outputs/tables/tab_6_omi.csv
# - outputs/figures/fig_6.10_quotazioni_locative_commerciali_omi_palermo.jpg
#
# NOTA METODOLOGICA
# Le quotazioni OMI rappresentano intervalli minimo-massimo
# riferiti a zone territoriali e non canoni puntuali osservati.
#
# Il punto centrale dell'intervallo viene utilizzato esclusivamente
# come indicatore sintetico descrittivo del contesto immobiliare.
#
# A ciascun esagono viene associata la zona OMI con maggiore
# superficie di sovrapposizione.
#
# Non vengono effettuate interpolazioni o imputazioni.
# ============================================================


# ============================================================
# 0. PACCHETTI E STILE
# ============================================================

library(dplyr)
library(sf)
library(readr)
library(ggplot2)
library(scales)
library(patchwork)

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
# 1. CARICAMENTO DATI
# ============================================================

hex_grid <- readRDS(
  "data/processed/hex_grid_300m_palermo.rds"
)

omi <- read_csv(
  "data/processed/omi_palermo.csv",
  show_col_types = FALSE
)

zone_omi <- st_read(
  "data/processed/zone_omi_palermo.geojson",
  quiet = TRUE
)


stopifnot(
  inherits(hex_grid, "sf"),
  "hex_id" %in% names(hex_grid),
  nrow(hex_grid) == 2254
)


cat("\n============================================\n")
cat("09 — INTEGRAZIONE CONTESTO OMI\n")
cat("============================================\n")

cat("\nEsagoni caricati:", nrow(hex_grid), "\n")
cat("CRS griglia:", st_crs(hex_grid)$epsg, "\n")
cat("Zone OMI geometriche:", nrow(zone_omi), "\n")
cat("Record quotazioni OMI:", nrow(omi), "\n")


# Perimetro dell'area di studio
palermo_outline <- hex_grid %>%
  summarise(
    geometry = st_union(geometry)
  )


# ============================================================
# 2. PERIODO DI RIFERIMENTO
# ============================================================

# Il semestre è verificato nello script P07 sull'intestazione dei
# file originali dell'Agenzia delle Entrate (VALORI, ZONE e KML).

cat("\nRiferimento OMI: I semestre 2026 (verificato in P07)\n")

# ============================================================
# 3. COSTRUZIONE DELL'INDICATORE COMMERCIALE
# ============================================================

# Il valore centrale NON rappresenta un canone medio osservato.
#
# È il punto centrale dell'intervallo OMI:
#
# C_z = (C_min + C_max) / 2

omi_current <- omi %>%
  mutate(
    
    canone_mq_centrale_commerciale = (
      canone_mq_min_commerciale +
        canone_mq_max_commerciale
    ) / 2,
    
    ampiezza_intervallo_canone_commerciale =
      canone_mq_max_commerciale -
      canone_mq_min_commerciale
  )


# ============================================================
# 4. QC QUOTAZIONI COMMERCIALI
# ============================================================

cat("\n--- QC QUOTAZIONI COMMERCIALI ---\n")

print(
  summary(
    omi_current$canone_mq_min_commerciale
  )
)

print(
  summary(
    omi_current$canone_mq_max_commerciale
  )
)

print(
  summary(
    omi_current$canone_mq_centrale_commerciale
  )
)


cat(
  "\nZone OMI con record:",
  n_distinct(omi_current$zona_omi_id),
  
  "\nZone senza canone minimo:",
  sum(
    is.na(
      omi_current$canone_mq_min_commerciale
    )
  ),
  
  "\nZone senza canone massimo:",
  sum(
    is.na(
      omi_current$canone_mq_max_commerciale
    )
  ),
  
  "\n"
)


# Controllo degli intervalli più ampi.
# Il punto centrale sintetizza intervalli che possono avere
# ampiezze differenti: l'ampiezza viene quindi conservata
# come informazione di QC.

qc_intervalli <- omi_current %>%
  arrange(
    desc(
      ampiezza_intervallo_canone_commerciale
    )
  ) %>%
  select(
    zona_omi_id,
    nome_zona_omi,
    canone_mq_min_commerciale,
    canone_mq_max_commerciale,
    canone_mq_centrale_commerciale,
    ampiezza_intervallo_canone_commerciale
  )


cat("\n--- INTERVALLI OMI PIÙ AMPI ---\n")
print(head(qc_intervalli, 10))


# ============================================================
# 5. JOIN QUOTAZIONI × GEOMETRIE OMI
# ============================================================

zone_omi_valori <- zone_omi %>%
  left_join(
    
    omi_current %>%
      select(
        zona_omi_id,
        nome_zona_omi,
        canone_mq_min_commerciale,
        canone_mq_max_commerciale,
        canone_mq_centrale_commerciale,
        ampiezza_intervallo_canone_commerciale
      ),
    
    by = "zona_omi_id"
    
  ) %>%
  st_transform(
    st_crs(hex_grid)
  )


cat("\n--- ZONE SENZA QUOTAZIONE COMMERCIALE ---\n")

zone_senza_quotazione <- zone_omi_valori %>%
  filter(
    is.na(
      canone_mq_centrale_commerciale
    )
  ) %>%
  st_drop_geometry() %>%
  select(
    zona_omi_id,
    nome_zona_omi,
    canone_mq_min_commerciale,
    canone_mq_max_commerciale
  )

print(zone_senza_quotazione)


# ============================================================
# 6. INTERSEZIONE ESAGONI × ZONE OMI
# ============================================================

# La zona OMI viene attribuita all'esagono sulla base della
# maggiore superficie di sovrapposizione.
#
# Non viene calcolata una media ponderata tra quotazioni
# appartenenti a zone OMI differenti.

omi_intersection <- st_intersection(
  
  hex_grid %>%
    select(hex_id),
  
  zone_omi_valori %>%
    select(
      zona_omi_id,
      nome_zona_omi,
      canone_mq_min_commerciale,
      canone_mq_max_commerciale,
      canone_mq_centrale_commerciale,
      ampiezza_intervallo_canone_commerciale
    )
  
) %>%
  mutate(
    area_overlap_m2 =
      as.numeric(
        st_area(geometry)
      )
  )


# ============================================================
# 7. IDENTIFICAZIONE DELLA ZONA OMI PREVALENTE
# ============================================================

omi_overlap_tot <- omi_intersection %>%
  st_drop_geometry() %>%
  group_by(hex_id) %>%
  summarise(
    
    area_omi_tot_m2 =
      sum(area_overlap_m2),
    
    n_zone_omi_hex =
      n_distinct(zona_omi_id),
    
    .groups = "drop"
  )


omi_hex_prevalente <- omi_intersection %>%
  group_by(hex_id) %>%
  arrange(
    desc(area_overlap_m2),
    .by_group = TRUE
  ) %>%
  slice(1) %>%
  ungroup() %>%
  st_drop_geometry() %>%
  left_join(
    omi_overlap_tot,
    by = "hex_id"
  ) %>%
  mutate(
    quota_zona_omi_prevalente =
      area_overlap_m2 /
      area_omi_tot_m2
  )


# ============================================================
# 8. QC ASSEGNAZIONE DELLA ZONA OMI
# ============================================================

cat("\n--- QC ZONA OMI PREVALENTE ---\n")

print(
  summary(
    omi_hex_prevalente$
      quota_zona_omi_prevalente
  )
)


cat("\nNumero di zone OMI per esagono:\n")

print(
  table(
    omi_hex_prevalente$n_zone_omi_hex
  )
)


cat(
  "\nEsagoni profilati:",
  nrow(omi_hex_prevalente),
  
  "\nEsagoni con una sola zona OMI:",
  sum(
    omi_hex_prevalente$n_zone_omi_hex == 1
  ),
  
  "\nEsagoni con più di una zona OMI:",
  sum(
    omi_hex_prevalente$n_zone_omi_hex > 1
  ),
  
  "\nEsagoni con quota prevalente < 50%:",
  sum(
    omi_hex_prevalente$
      quota_zona_omi_prevalente < 0.50
  ),
  
  "\nEsagoni con quota prevalente < 60%:",
  sum(
    omi_hex_prevalente$
      quota_zona_omi_prevalente < 0.60
  ),
  
  "\n"
)


# ============================================================
# 9. COSTRUZIONE DEL LAYER OMI FINALE
# ============================================================

omi_hex_final <- omi_hex_prevalente %>%
  select(
    hex_id,
    zona_omi_id,
    nome_zona_omi,
    
    canone_mq_min_commerciale,
    canone_mq_max_commerciale,
    canone_mq_centrale_commerciale,
    ampiezza_intervallo_canone_commerciale,
    
    n_zone_omi_hex,
    quota_zona_omi_prevalente
  )


hex_omi_final <- hex_grid %>%
  left_join(
    omi_hex_final,
    by = "hex_id"
  )


# ============================================================
# 10. QC DATASET FINALE
# ============================================================

stopifnot(
  nrow(hex_omi_final) == nrow(hex_grid),
  !anyDuplicated(hex_omi_final$hex_id)
)


cat("\n--- DATASET OMI FINALE ---\n")


cat(
  "Esagoni totali:",
  nrow(hex_omi_final),
  
  "\nCon zona OMI:",
  sum(
    !is.na(
      hex_omi_final$zona_omi_id
    )
  ),
  
  "\nSenza zona OMI:",
  sum(
    is.na(
      hex_omi_final$zona_omi_id
    )
  ),
  
  "\nCon quotazione commerciale:",
  sum(
    !is.na(
      hex_omi_final$
        canone_mq_centrale_commerciale
    )
  ),
  
  "\nSenza quotazione commerciale:",
  sum(
    is.na(
      hex_omi_final$
        canone_mq_centrale_commerciale
    )
  ),
  
  "\n"
)


cat("\nSintesi valore centrale OMI:\n")

print(
  summary(
    hex_omi_final$
      canone_mq_centrale_commerciale
  )
)


cat(
  "\nZone attribuite agli esagoni",
  "ma prive di quotazione commerciale:\n"
)

zone_attribuite_senza_quotazione <-
  hex_omi_final %>%
  st_drop_geometry() %>%
  filter(
    !is.na(zona_omi_id),
    is.na(
      canone_mq_centrale_commerciale
    )
  ) %>%
  count(
    zona_omi_id,
    nome_zona_omi
  )


print(
  zone_attribuite_senza_quotazione
)


# ============================================================
# 11. TABELLA DI SINTESI
# ============================================================

tab_omi <- hex_omi_final %>%
  st_drop_geometry() %>%
  filter(
    !is.na(zona_omi_id)
  ) %>%
  group_by(
    zona_omi_id,
    nome_zona_omi
  ) %>%
  summarise(
    
    n_hex =
      n(),
    
    canone_mq_min_commerciale =
      first(
        canone_mq_min_commerciale
      ),
    
    canone_mq_max_commerciale =
      first(
        canone_mq_max_commerciale
      ),
    
    canone_mq_centrale_commerciale =
      first(
        canone_mq_centrale_commerciale
      ),
    
    ampiezza_intervallo_canone_commerciale =
      first(
        ampiezza_intervallo_canone_commerciale
      ),
    
    .groups = "drop"
  ) %>%
  arrange(
    desc(
      canone_mq_centrale_commerciale
    )
  )


write.csv(
  tab_omi,
  "outputs/tables/tab_6_omi.csv",
  row.names = FALSE
)


cat("\n--- TABELLA OMI ---\n")
print(tab_omi)


# ============================================================
# 12. SALVATAGGIO DEL LAYER
# ============================================================

saveRDS(
  hex_omi_final,
  "data/processed/hex_omi_context_300m_palermo.rds"
)


st_write(
  hex_omi_final,
  "data/processed/hex_omi_context_300m_palermo.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)


stopifnot(
  file.exists(
    "data/processed/hex_omi_context_300m_palermo.rds"
  ),
  file.exists(
    "data/processed/hex_omi_context_300m_palermo.geojson"
  )
)


# ============================================================
# 13. FIGURA 6.10 — QUOTAZIONI LOCATIVE COMMERCIALI OMI
# ============================================================

library(patchwork)


# ------------------------------------------------------------
# 13.1 VARIABILE GRAFICA
# ------------------------------------------------------------

hex_omi_plot <-
  hex_omi_final %>%
  mutate(
    canone_omi_plot =
      if_else(
        !is.na(
          canone_mq_centrale_commerciale
        ),
        canone_mq_centrale_commerciale,
        NA_real_
      )
  )


# ------------------------------------------------------------
# 13.2 KPI
# ------------------------------------------------------------

kpi_zone_omi <-
  omi_current %>%
  filter(
    !is.na(
      canone_mq_centrale_commerciale
    )
  ) %>%
  summarise(
    n = n_distinct(zona_omi_id)
  ) %>%
  pull(n)


kpi_esagoni_omi <-
  sum(
    !is.na(
      hex_omi_final$
        canone_mq_centrale_commerciale
    )
  )


kpi_canone_min <-
  min(
    omi_current$
      canone_mq_centrale_commerciale,
    na.rm = TRUE
  )


kpi_canone_max <-
  max(
    omi_current$
      canone_mq_centrale_commerciale,
    na.rm = TRUE
  )


# ------------------------------------------------------------
# 13.3 MAPPA
# ------------------------------------------------------------

fig_mappa_omi <-
  ggplot() +
  
  # ----------------------------------------------------------
# GRIGLIA TERRITORIALE
# ----------------------------------------------------------

geom_sf(
  data = hex_omi_final,
  fill = "#FCFCFD",
  color = "#C7CDD2",
  linewidth = 0.16
) +
  
  
  # ----------------------------------------------------------
# QUOTAZIONE OMI
# ----------------------------------------------------------

geom_sf(
  data = hex_omi_plot,
  aes(
    fill = canone_omi_plot
  ),
  color = "#C7CDD2",
  linewidth = 0.10
) +
  
  
  # ----------------------------------------------------------
# PALETTE OMI
# ----------------------------------------------------------

scale_fill_gradientn(
  
  colours = c(
    "#F6F7F9",
    "#DDE3EA",
    "#B4C0CD",
    "#8496AA",
    "#56697F",
    "#2E3D50"
  ),
  
  values = scales::rescale(
    c(
      0,
      0.20,
      0.40,
      0.60,
      0.80,
      1
    )
  ),
  
  trans = "identity",
  
  labels = scales::label_number(
    accuracy = 0.1,
    big.mark = ".",
    decimal.mark = ",",
    suffix = " €/m² mese"
  ),
  
  na.value = NA,
  
  name =
    "Valore centrale\nOMI"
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
        t = 0,
        r = 8,
        b = 0,
        l = 0
      )
  )


# ------------------------------------------------------------
# 13.4 PANNELLO KPI
# ------------------------------------------------------------

fig_kpi_omi <-
  ggplot() +
  
  
  # KPI 1 — ZONE OMI
  
  annotate(
    "text",
    x = 0,
    y = 0.92,
    label = format(
      kpi_zone_omi,
      big.mark = ".",
      decimal.mark = ","
    ),
    hjust = 0,
    size = 10,
    fontface = "bold",
    color = "#17212B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.865,
    label = "zone OMI con quotazione",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 1,
    y = 0.79,
    yend = 0.79,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # KPI 2 — ESAGONI COPERTI
  
  annotate(
    "text",
    x = 0,
    y = 0.69,
    label = format(
      kpi_esagoni_omi,
      big.mark = ".",
      decimal.mark = ","
    ),
    hjust = 0,
    size = 9,
    fontface = "bold",
    color = "#56697F"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.635,
    label = "esagoni con quotazione",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.585,
    label = "commerciale disponibile",
    hjust = 0,
    size = 3.8,
    color = "#66727C"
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
  
  
  # KPI 3 — MINIMO
  
  annotate(
    "text",
    x = 0,
    y = 0.42,
    label = scales::number(
      kpi_canone_min,
      accuracy = 0.01,
      big.mark = ".",
      decimal.mark = ",",
      suffix = " €/m²"
    ),
    hjust = 0,
    size = 9,
    fontface = "bold",
    color = "#17212B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.365,
    label = "valore centrale minimo",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.315,
    label = "canone mensile per zona",
    hjust = 0,
    size = 3.8,
    color = "#66727C"
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 1,
    y = 0.24,
    yend = 0.24,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # KPI 4 — MASSIMO
  
  annotate(
    "text",
    x = 0,
    y = 0.14,
    label = scales::number(
      kpi_canone_max,
      accuracy = 0.01,
      big.mark = ".",
      decimal.mark = ",",
      suffix = " €/m²"
    ),
    hjust = 0,
    size = 9,
    fontface = "bold",
    color = "#17212B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.085,
    label = "valore centrale massimo",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.035,
    label = "canone mensile per zona",
    hjust = 0,
    size = 3.8,
    color = "#66727C"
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
# 13.5 COMPOSIZIONE PATCHWORK
# ------------------------------------------------------------

fig_omi <-
  fig_mappa_omi +
  fig_kpi_omi +
  
  patchwork::plot_layout(
    widths = c(
      2.85,
      1.15
    )
  ) +
  
  patchwork::plot_annotation(
    
    title =
      "Quotazioni locative commerciali OMI",

    subtitle = paste0(
      "Valore centrale dell'intervallo dei canoni commerciali ",
      "OMI (negozi), I semestre 2026"
    ),
    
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
# 13.6 ESPORTAZIONE
# ------------------------------------------------------------

path_fig_omi <-
  paste0(
    "outputs/figures/",
    "fig_09_quotazioni_locative_commerciali_omi_palermo.jpg"
  )


ggsave(
  filename = path_fig_omi,
  plot = fig_omi,
  device = "jpeg",
  width = 10,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "#FFFFFF"
)


cat(
  "\nFigura OMI:",
  file.exists(path_fig_omi),
  "\n"
)

cat(
  "Zone OMI con quotazione:",
  kpi_zone_omi,
  "\n"
)

cat(
  "Esagoni con quotazione:",
  kpi_esagoni_omi,
  "\n"
)

cat(
  "Valore centrale minimo:",
  kpi_canone_min,
  "\n"
)

cat(
  "Valore centrale massimo:",
  kpi_canone_max,
  "\n"
)


# ============================================================
# 14. RIEPILOGO FINALE
# ============================================================

cat("\n============================================\n")
cat("09 COMPLETATO\n")
cat("============================================\n")

cat(
  "Esagoni totali:",
  nrow(hex_omi_final),
  
  "\nCon zona OMI:",
  sum(
    !is.na(
      hex_omi_final$zona_omi_id
    )
  ),
  
  "\nCon quotazione commerciale:",
  sum(
    !is.na(
      hex_omi_final$
        canone_mq_centrale_commerciale
    )
  ),
  
  "\n"
)

cat(
  "\nNota:",
  "il valore centrale OMI è un indicatore descrittivo",
  "del contesto immobiliare e non un canone osservato.\n"
)

cat("\nScript completato correttamente.\n")

