# ============================================================
# PIPELINE 25.09 - DIGITAL TWIN PALERMO
# 01 - COSTRUZIONE DELLA GRIGLIA ESAGONALE
# ============================================================
#
# OBIETTIVO
# Costruire la base spaziale comune dell'analisi:
# una griglia esagonale di 300 m sul territorio comunale
# di Palermo.
#
# LOGICA
# 1. Leggere le sezioni censuarie ISTAT di Palermo.
# 2. Ricostruire il confine comunale.
# 3. Trasformare le geometrie in un CRS metrico.
# 4. Generare una griglia esagonale di 300 m.
# 5. Selezionare e ritagliare gli esagoni sul confine.
# 6. Assegnare a ogni esagono un identificativo univoco.
# 7. Calcolare superficie e celle di bordo.
# 8. Eseguire i controlli di qualità.
# 9. Salvare la base spaziale e la relativa figura.
#
# INPUT
# data/processed/master_geo_census_ricettivo_2023_palermo.rds
#
# OUTPUT DATI
# data/processed/hex_grid_300m_palermo.rds
# data/processed/hex_grid_300m_palermo.geojson
#
# OUTPUT FIGURA
# outputs/figures/fig_6_griglia_esagonale_300m_palermo.jpg
#
# NOTA
# Questo script costruisce esclusivamente la base spaziale.
# Non aggiunge popolazione, ricettività, mobilità, attrattori,
# competitor, score o ranking.
# ============================================================


# ------------------------------------------------------------
# 0. CARTELLA DI LAVORO, PACCHETTI E STILE
# ------------------------------------------------------------

# Cartella di lavoro: la radice del progetto (aprire il file .Rproj in RStudio)

library(sf)
library(dplyr)
library(patchwork)

# Stile grafico comune della tesi e della dashboard.
source("pipeline/00_stile_grafici.R")


# ------------------------------------------------------------
# 1. PARAMETRI SPAZIALI
# ------------------------------------------------------------

# EPSG:4326 = WGS84.
# Sistema geografico utilizzato per longitudine e latitudine.
CRS_GEO <- 4326

# EPSG:32633 = WGS84 / UTM zona 33N.
# Sistema metrico utilizzato per distanze, superfici e griglia.
CRS_METRICO <- 32633

# Dimensione della griglia.
# Poiché lavoriamo in UTM, il valore è espresso in metri.
HEX_SIZE_M <- 300


# ------------------------------------------------------------
# 2. LETTURA DELL'INPUT TERRITORIALE
# ------------------------------------------------------------

# Il file contiene le sezioni censuarie ISTAT di Palermo.
# In questo script utilizziamo esclusivamente la geometria
# per ricostruire il perimetro comunale.

path_sezioni <-
  "data/processed/master_geo_census_2023_palermo.rds"

if (!file.exists(path_sezioni)) {
  stop(
    "File delle sezioni censuarie non trovato: ",
    path_sezioni
  )
}

sezioni <- readRDS(path_sezioni)

# Verifica che l'oggetto contenga geometrie sf.
if (!inherits(sezioni, "sf")) {
  stop(
    "L'oggetto delle sezioni censuarie non è un oggetto sf."
  )
}


# ------------------------------------------------------------
# 3. COSTRUZIONE DEL CONFINE COMUNALE
# ------------------------------------------------------------

# Manteniamo esclusivamente la geometria.
# Le altre informazioni associate alle sezioni censuarie
# saranno integrate negli script successivi.

sezioni_geo <- sezioni %>%
  select(geometry) %>%
  st_make_valid()

# La costruzione della griglia richiede misure espresse in metri.
# Le geometrie vengono quindi trasformate nel CRS UTM 33N.

sezioni_m <- st_transform(
  sezioni_geo,
  CRS_METRICO
)

# st_union() dissolve i confini interni delle sezioni
# censuarie e restituisce il perimetro complessivo del Comune.

confine_palermo_m <- sezioni_m %>%
  summarise(
    geometry = st_union(geometry)
  ) %>%
  st_make_valid()


# ------------------------------------------------------------
# 4. QC DEL CONFINE COMUNALE
# ------------------------------------------------------------

area_palermo_km2 <-
  as.numeric(st_area(confine_palermo_m)) / 1e6

cat("\n--- QC CONFINE PALERMO ---\n")

cat(
  "Numero geometrie:",
  nrow(confine_palermo_m),
  "\n"
)

cat(
  "CRS:",
  st_crs(confine_palermo_m)$epsg,
  "\n"
)

cat(
  "Geometria valida:",
  all(st_is_valid(confine_palermo_m)),
  "\n"
)

cat(
  "Superficie ricostruita:",
  round(area_palermo_km2, 2),
  "km²\n"
)


# ------------------------------------------------------------
# 5. COSTRUZIONE DELLA GRIGLIA ESAGONALE
# ------------------------------------------------------------

# st_make_grid() genera una griglia regolare che copre
# l'estensione del territorio comunale.
#
# cellsize = 300 definisce la scala spaziale dell'analisi.
# square = FALSE richiede celle esagonali.
#
# In questa fase alcune celle possono estendersi oltre
# il confine comunale. Verranno ritagliate successivamente.

griglia_raw <- st_make_grid(
  confine_palermo_m,
  cellsize = HEX_SIZE_M,
  square = FALSE
)

# Convertiamo la griglia in un oggetto sf.

hex <- st_sf(
  geometry = griglia_raw
)


# ------------------------------------------------------------
# 6. SELEZIONE DELLE CELLE CHE INTERSECANO PALERMO
# ------------------------------------------------------------

# st_filter(..., st_intersects) mantiene soltanto gli esagoni
# che hanno almeno una porzione in comune con il territorio
# comunale.

hex <- st_filter(
  hex,
  confine_palermo_m,
  .predicate = st_intersects
)


# ------------------------------------------------------------
# 7. IDENTIFICATIVO UNIVOCO DEGLI ESAGONI
# ------------------------------------------------------------

# Ogni esagono riceve un identificativo nel formato:
#
# HEX_0001
# HEX_0002
# ...
#
# hex_id costituisce la chiave territoriale comune attraverso
# cui saranno collegati tutti i layer successivi del Digital Twin.

hex <- hex %>%
  mutate(
    hex_id = sprintf(
      "HEX_%04d",
      row_number()
    )
  ) %>%
  select(
    hex_id,
    geometry
  )


# ------------------------------------------------------------
# 8. RITAGLIO SUL CONFINE COMUNALE
# ------------------------------------------------------------

# È importante distinguere due operazioni:
#
# st_intersects / st_filter
#   seleziona le celle che toccano il territorio;
#
# st_intersection
#   modifica la geometria delle celle di bordo, mantenendo
#   soltanto la porzione effettivamente interna al Comune.
#
# In questo modo la base spaziale finale non si estende
# oltre il territorio oggetto di studio.

hex <- st_intersection(
  hex,
  confine_palermo_m
)


# ------------------------------------------------------------
# 9. SUPERFICIE DELLE CELLE
# ------------------------------------------------------------

# Dopo il ritaglio, gli esagoni interni mantengono la propria
# superficie completa, mentre quelli lungo il confine possono
# avere una superficie inferiore.

hex <- hex %>%
  mutate(
    hex_area_m2 =
      as.numeric(st_area(geometry)),
    
    hex_area_km2 =
      hex_area_m2 / 1e6
  )


# ------------------------------------------------------------
# 10. IDENTIFICAZIONE DELLE CELLE DI BORDO
# ------------------------------------------------------------

# Utilizziamo la superficie massima osservata come riferimento
# empirico per una cella esagonale integra.
#
# Una cella è classificata come cella di bordo quando conserva
# meno del 99% della superficie della cella integra.

area_cella_integra <- max(
  hex$hex_area_m2,
  na.rm = TRUE
)

hex <- hex %>%
  mutate(
    quota_area_cella =
      hex_area_m2 / area_cella_integra,
    
    cella_bordo =
      quota_area_cella < 0.99
  )


# ------------------------------------------------------------
# 11. QC DELLA GRIGLIA FINALE
# ------------------------------------------------------------

cat("\n--- QC GRIGLIA ESAGONALE ---\n")

cat(
  "Numero esagoni:",
  nrow(hex),
  "\n"
)

cat(
  "hex_id univoci:",
  n_distinct(hex$hex_id) == nrow(hex),
  "\n"
)

cat(
  "Geometrie valide:",
  all(st_is_valid(hex)),
  "\n"
)

cat(
  "CRS:",
  st_crs(hex)$epsg,
  "\n"
)

cat(
  "Superficie totale griglia:",
  round(
    sum(hex$hex_area_km2),
    2
  ),
  "km²\n"
)

cat(
  "Superficie confine Palermo:",
  round(area_palermo_km2, 2),
  "km²\n"
)

cat(
  "Celle di bordo:",
  sum(hex$cella_bordo),
  "\n"
)

cat(
  "Celle integre:",
  sum(!hex$cella_bordo),
  "\n"
)

# Controlli bloccanti.
# Lo script si interrompe se vengono violate proprietà
# fondamentali della base spaziale.

stopifnot(
  nrow(hex) == n_distinct(hex$hex_id),
  all(st_is_valid(hex)),
  st_crs(hex)$epsg == CRS_METRICO
)


# ------------------------------------------------------------
# 12. SALVATAGGIO DELLA BASE TERRITORIALE
# ------------------------------------------------------------

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

# RDS
# È il formato utilizzato dagli script successivi perché
# conserva geometria, CRS e struttura dell'oggetto sf.

saveRDS(
  hex,
  "data/processed/hex_grid_300m_palermo.rds"
)

# GeoJSON
# Versione interoperabile utile per visualizzazione,
# GIS e controlli esterni.

st_write(
  hex,
  "data/processed/hex_grid_300m_palermo.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)

# ------------------------------------------------------------
# 13. FIGURA - BASE SPAZIALE DEL DIGITAL TWIN
# ------------------------------------------------------------

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 13.1 KPI DELLA BASE TERRITORIALE
# ------------------------------------------------------------

kpi_esagoni_totali <- nrow(hex)

kpi_dimensione_griglia <- HEX_SIZE_M

kpi_celle_integre <- sum(
  !hex$cella_bordo,
  na.rm = TRUE
)

kpi_celle_bordo <- sum(
  hex$cella_bordo,
  na.rm = TRUE
)


# ------------------------------------------------------------
# 13.2 CONTORNO TERRITORIALE
# ------------------------------------------------------------

contorno_palermo <-
  confine_palermo_m %>%
  summarise(
    geometry = sf::st_union(geometry)
  )


# ------------------------------------------------------------
# 13.3 MAPPA DELLA GRIGLIA
# ------------------------------------------------------------

fig_mappa_griglia <-
  ggplot() +
  
  # Griglia esagonale
  geom_sf(
    data = hex,
    fill = "#FCFCFD",
    color = "#C7CDD2",
    linewidth = 0.16
  ) +
  
  # Confine comunale
  geom_sf(
    data = contorno_palermo,
    fill = NA,
    color = COL_BOUNDARY,
    linewidth = 0.32
  ) +
  
  coord_sf(
    datum = NA,
    expand = FALSE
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
    
    panel.background =
      element_rect(
        fill = COL_BACKGROUND,
        color = NA
      ),
    
    plot.margin =
      margin(
        t = 2,
        r = 8,
        b = 2,
        l = 0
      )
  )


# ------------------------------------------------------------
# 13.4 PANNELLO KPI
# ------------------------------------------------------------

fig_kpi_griglia <-
  ggplot() +
  
  annotate(
    "text",
    x = 0,
    y = 0.91,
    label = format(
      kpi_esagoni_totali,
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
    y = 0.84,
    label = "esagoni totali",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.8,
    color = COL_TEXT_SECONDARY
  ) +
  
  
  annotate(
    "segment",
    x = 0,
    xend = 0.82,
    y = 0.76,
    yend = 0.76,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  annotate(
    "text",
    x = 0,
    y = 0.66,
    label = paste0(
      kpi_dimensione_griglia,
      " m"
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
    y = 0.59,
    label = "ampiezza della cella esagonale",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.8,
    color = COL_TEXT_SECONDARY
  ) +
  
  
  annotate(
    "segment",
    x = 0,
    xend = 0.82,
    y = 0.51,
    yend = 0.51,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  annotate(
    "text",
    x = 0,
    y = 0.41,
    label = format(
      kpi_celle_integre,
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
    label = "celle integre",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.8,
    color = COL_TEXT_SECONDARY
  ) +
  
  
  annotate(
    "segment",
    x = 0,
    xend = 0.82,
    y = 0.26,
    yend = 0.26,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  annotate(
    "text",
    x = 0,
    y = 0.16,
    label = format(
      kpi_celle_bordo,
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
    y = 0.09,
    label = "celle di bordo",
    hjust = 0,
    family = FONT_FAMILY,
    size = 3.8,
    color = COL_TEXT_SECONDARY
  ) +
  
  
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
# 13.5 COMPOSIZIONE MAPPA + KPI
# ------------------------------------------------------------

fig_griglia_300m <-
  
  (
    fig_mappa_griglia |
      fig_kpi_griglia
  ) +
  
  patchwork::plot_layout(
    widths = c(
      3.15,
      1
    )
  ) +
  
  patchwork::plot_annotation(
    
    title =
      "Griglia esagonale di 300 m",
    
    subtitle =
      paste0(
        "Unità territoriale di analisi del prototipo di ",
        "Digital Twin del Comune di Palermo"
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
        
        plot.caption =
          element_text(
            family = FONT_FAMILY,
            size = CAPTION_SIZE,
            color = COL_TEXT_CAPTION,
            hjust = 0,
            margin = margin(
              t = 8
            )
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

path_figura <-
  "outputs/figures/fig_01_griglia_esagonale_300m_palermo.jpg"


salva_figura_tesi(
  plot = fig_griglia_300m,
  filename = path_figura,
  width = FIG_WIDTH,
  height = FIG_HEIGHT
)

# ------------------------------------------------------------
# 14. CONTROLLO FINALE DEGLI OUTPUT
# ------------------------------------------------------------

cat("\n--- OUTPUT SCRIPT 01 ---\n")

cat(
  "RDS creato:",
  file.exists(
    "data/processed/hex_grid_300m_palermo.rds"
  ),
  "\n"
)

cat(
  "GeoJSON creato:",
  file.exists(
    "data/processed/hex_grid_300m_palermo.geojson"
  ),
  "\n"
)

cat(
  "Figura JPG creata:",
  file.exists(path_figura),
  "\n"
)

cat(
  "Dimensione griglia:",
  nrow(hex),
  "esagoni\n"
)

cat("\nSCRIPT 01 COMPLETATO.\n")

