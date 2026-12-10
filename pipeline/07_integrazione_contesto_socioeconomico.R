# ============================================================
# 07_integrazione_contesto_socioeconomico.R
# CONTESTO SOCIOECONOMICO - CAP E REDDITO
# ============================================================
#
# Obiettivo:
# associare alla griglia esagonale di Palermo un indicatore
# territoriale di contesto socioeconomico derivato dai dati
# MEF 2024 disponibili a livello subcomunale (CAP).
#
# Procedura:
# 1. selezione dei civici ANNCSU con CAP validato;
# 2. assegnazione dei civici agli esagoni;
# 3. identificazione del CAP prevalente per esagono;
# 4. gestione prudenziale delle parità tra CAP;
# 5. associazione del reddito medio MEF 2024;
# 6. produzione del layer socioeconomico finale.
#
# Nota metodologica:
# il reddito resta un indicatore alla scala del CAP.
# L'associazione agli esagoni serve alla rappresentazione
# territoriale e non implica una stima del reddito a 300 m.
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
library(scales)

source("pipeline/00_stile_grafici.R")


# ============================================================
# 2. PARAMETRI
# ============================================================

CRS_METRICO <- 32633

CODICE_CATASTALE_PALERMO <- "G273"

CLASSI_QC_CAP_AMMESSE <- c(
  "UNIVOCO_INTERVALLO",
  "UNICO_CAP_FUORI_INTERVALLO"
)


# ============================================================
# 3. CARICAMENTO GRIGLIA
# ============================================================

hex_grid <- readRDS(
  "data/processed/hex_grid_300m_palermo.rds"
) %>%
  st_transform(CRS_METRICO)

stopifnot(nrow(hex_grid) == 2254)
stopifnot(!anyDuplicated(hex_grid$hex_id))

# Confine dell'area di studio
confine_palermo_m <- hex_grid %>%
  summarise(
    geometry = st_union(geometry)
  )

cat("\n--- GRIGLIA TERRITORIALE ---\n")
cat("Esagoni:", nrow(hex_grid), "\n")
cat("EPSG:", st_crs(hex_grid)$epsg, "\n")


# ============================================================
# 4. IMPORT CIVICI ANNCSU CON CAP
# ============================================================

civici_cap <- read_csv(
  "data/raw/civici_anncsu_palermo_cap_qc.csv",
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
)

cat("\n--- CIVICI ANNCSU ---\n")
cat("Civici totali:", nrow(civici_cap), "\n")


# ============================================================
# 5. SELEZIONE CIVICI VALIDI
# ============================================================
#
# Si mantengono le stesse classi di qualità utilizzate
# nell'analisi originale.
# ============================================================

civici_cap_validi <- civici_cap %>%
  filter(
    CLASSE_QC_CAP %in% CLASSI_QC_CAP_AMMESSE,
    !is.na(CAP_ATTRIBUITO),
    CAP_ATTRIBUITO != "",
    !is.na(LON),
    !is.na(LAT),
    LON != "",
    LAT != ""
  )

quota_civici_validi <-
  nrow(civici_cap_validi) /
  nrow(civici_cap)

cat(
  "Civici utilizzabili:",
  nrow(civici_cap_validi),
  "\n"
)

cat(
  "Quota sul totale:",
  round(
    quota_civici_validi * 100,
    2
  ),
  "%\n"
)

cat(
  "CAP distinti:",
  n_distinct(
    civici_cap_validi$CAP_ATTRIBUITO
  ),
  "\n"
)

if (nrow(civici_cap_validi) == 0) {
  stop("Nessun civico valido disponibile.")
}


# ============================================================
# 6. CONVERSIONE CIVICI IN PUNTI SF
# ============================================================

civici_cap_sf <- civici_cap_validi %>%
  mutate(
    LON = parse_double(
      LON,
      locale = locale(decimal_mark = ".")
    ),
    LAT = parse_double(
      LAT,
      locale = locale(decimal_mark = ".")
    )
  )

if (
  anyNA(civici_cap_sf$LON) ||
  anyNA(civici_cap_sf$LAT)
) {
  stop(
    "Coordinate non numeriche dopo la conversione."
  )
}

civici_cap_sf <- civici_cap_sf %>%
  st_as_sf(
    coords = c("LON", "LAT"),
    crs = 4326,
    remove = FALSE
  ) %>%
  st_transform(CRS_METRICO)

stopifnot(!any(st_is_empty(civici_cap_sf)))

cat(
  "Civici trasformati in sf:",
  nrow(civici_cap_sf),
  "\n"
)


# ============================================================
# 7. ASSEGNAZIONE CIVICI AGLI ESAGONI
# ============================================================

civici_hex <- st_join(
  civici_cap_sf,
  hex_grid %>%
    select(hex_id),
  join = st_within,
  left = TRUE
)

n_civici_assegnati <-
  sum(!is.na(civici_hex$hex_id))

quota_civici_assegnati <-
  mean(!is.na(civici_hex$hex_id))

cat("\n--- ASSEGNAZIONE AI 300 M ---\n")

cat(
  "Civici assegnati:",
  n_civici_assegnati,
  "\n"
)

cat(
  "Civici non assegnati:",
  sum(is.na(civici_hex$hex_id)),
  "\n"
)

cat(
  "Quota assegnata:",
  round(
    quota_civici_assegnati * 100,
    2
  ),
  "%\n"
)

cat(
  "Esagoni con almeno un civico:",
  n_distinct(
    civici_hex$hex_id[
      !is.na(civici_hex$hex_id)
    ]
  ),
  "\n"
)


# ============================================================
# 8. PROFILO CAP PER ESAGONO
# ============================================================

hex_cap_count <- civici_hex %>%
  st_drop_geometry() %>%
  filter(
    !is.na(hex_id)
  ) %>%
  count(
    hex_id,
    CAP_ATTRIBUITO,
    name = "n_civici_cap"
  )


# Totale civici e numero di CAP presenti
hex_cap_totali <- hex_cap_count %>%
  group_by(hex_id) %>%
  summarise(
    n_civici_hex =
      sum(n_civici_cap),
    
    n_cap_hex =
      n_distinct(CAP_ATTRIBUITO),
    
    .groups = "drop"
  )


# CAP con il maggior numero di civici
hex_cap_prevalente <- hex_cap_count %>%
  group_by(hex_id) %>%
  arrange(
    desc(n_civici_cap),
    CAP_ATTRIBUITO
  ) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  rename(
    cap_prevalente =
      CAP_ATTRIBUITO,
    
    n_civici_cap_prevalente =
      n_civici_cap
  ) %>%
  left_join(
    hex_cap_totali,
    by = "hex_id"
  ) %>%
  mutate(
    quota_civici_cap_prevalente =
      n_civici_cap_prevalente /
      n_civici_hex
  )


# ============================================================
# 9. IDENTIFICAZIONE DELLE PARITÀ
# ============================================================
#
# Se due o più CAP presentano lo stesso numero massimo
# di civici nello stesso esagono, il CAP non viene attribuito.
# ============================================================

qc_parita_cap <- hex_cap_count %>%
  group_by(hex_id) %>%
  mutate(
    max_civici =
      max(n_civici_cap),
    
    n_cap_al_massimo =
      sum(
        n_civici_cap == max_civici
      )
  ) %>%
  summarise(
    parita_primo_posto =
      max(n_cap_al_massimo) > 1,
    
    .groups = "drop"
  )


# ============================================================
# 10. ATTRIBUZIONE CAP FINALE
# ============================================================

hex_cap_finale <- hex_cap_prevalente %>%
  left_join(
    qc_parita_cap,
    by = "hex_id"
  ) %>%
  mutate(
    
    cap_prevalente =
      if_else(
        parita_primo_posto,
        NA_character_,
        cap_prevalente
      ),
    
    qc_cap_hex =
      case_when(
        parita_primo_posto ~
          "PARITA",
        
        n_cap_hex == 1 ~
          "UNIVOCO",
        
        n_cap_hex > 1 ~
          "PREVALENTE",
        
        TRUE ~
          NA_character_
      )
  )


cat("\n--- QC CAP PER ESAGONO ---\n")

cat(
  "Esagoni profilati:",
  nrow(hex_cap_finale),
  "\n"
)

cat(
  "Esagoni con CAP attribuito:",
  sum(
    !is.na(
      hex_cap_finale$cap_prevalente
    )
  ),
  "\n"
)

cat(
  "Esagoni con parità:",
  sum(
    hex_cap_finale$qc_cap_hex ==
      "PARITA",
    na.rm = TRUE
  ),
  "\n"
)

print(
  table(
    hex_cap_finale$qc_cap_hex,
    useNA = "ifany"
  )
)

cat(
  "\nQuota CAP prevalente:\n"
)

print(
  summary(
    hex_cap_finale$
      quota_civici_cap_prevalente
  )
)


# ============================================================
# 11. IMPORT DATI MEF 2024
# ============================================================

path_mef <- paste0(
  "data/raw/",
  "Redditi_e_principali_variabili_IRPEF_",
  "su_base_subcomunale_CSV_2024.csv"
)

# Nota: l'intestazione del file MEF termina con ";" -> readr segnala
# "parsing issues" (54 colonne attese, 53 presenti). L'ultima colonna
# è vuota: i valori non sono alterati (verificato).

mef_raw <- read_delim(
  path_mef,
  delim = ";",
  locale = locale(
    encoding = "UTF-8"
  ),
  show_col_types = FALSE
)

cat("\n--- DATI MEF ---\n")
cat("Righe totali:", nrow(mef_raw), "\n")


# ============================================================
# 12. ESTRAZIONE COMUNE DI PALERMO
# ============================================================

mef_palermo <- mef_raw %>%
  filter(
    `Codice catastale` ==
      CODICE_CATASTALE_PALERMO
  ) %>%
  select(
    `Anno di imposta`,
    CAP,
    `Codice catastale`,
    `Denominazione Comune`,
    `Numero contribuenti`,
    `Reddito complessivo - Frequenza`,
    `Reddito complessivo - Ammontare in euro`
  )

if (nrow(mef_palermo) == 0) {
  stop(
    "Nessun dato MEF trovato per Palermo."
  )
}

cat(
  "Righe Palermo:",
  nrow(mef_palermo),
  "\n"
)

cat(
  "CAP MEF distinti:",
  n_distinct(mef_palermo$CAP),
  "\n"
)


# ============================================================
# 13. COSTRUZIONE REDDITO MEDIO PER CAP
# ============================================================
#
# Reddito complessivo medio =
# ammontare complessivo / frequenza dei dichiaranti.
# ============================================================

mef_cap_reddito <- mef_palermo %>%
  transmute(
    CAP,
    
    reddito_medio_cap =
      `Reddito complessivo - Ammontare in euro` /
      `Reddito complessivo - Frequenza`
  )

if (
  anyDuplicated(mef_cap_reddito$CAP)
) {
  stop(
    "Il dataset MEF contiene CAP duplicati per Palermo."
  )
}

cat("\nReddito medio per CAP:\n")

print(
  summary(
    mef_cap_reddito$
      reddito_medio_cap
  )
)


# ============================================================
# 14. QC COERENZA CAP CIVICI / MEF
# ============================================================

cap_civici <- sort(
  unique(
    civici_cap_validi$CAP_ATTRIBUITO
  )
)

cap_mef <- sort(
  unique(
    mef_cap_reddito$CAP
  )
)

cap_senza_mef <-
  setdiff(
    cap_civici,
    cap_mef
  )

cat(
  "\nCAP presenti nei civici ma non nel MEF:",
  length(cap_senza_mef),
  "\n"
)

if (length(cap_senza_mef) > 0) {
  print(cap_senza_mef)
}


# ============================================================
# 15. JOIN REDDITO AL CAP PREVALENTE
# ============================================================

hex_cap_reddito <- hex_cap_finale %>%
  left_join(
    mef_cap_reddito,
    by = c(
      "cap_prevalente" = "CAP"
    )
  )

cat("\n--- QC REDDITO ---\n")

cat(
  "Esagoni con CAP prevalente:",
  sum(
    !is.na(
      hex_cap_reddito$cap_prevalente
    )
  ),
  "\n"
)

cat(
  "Esagoni con reddito disponibile:",
  sum(
    !is.na(
      hex_cap_reddito$reddito_medio_cap
    )
  ),
  "\n"
)

cat(
  "CAP attribuito ma reddito mancante:",
  sum(
    !is.na(
      hex_cap_reddito$cap_prevalente
    ) &
      is.na(
        hex_cap_reddito$reddito_medio_cap
      )
  ),
  "\n"
)


# ============================================================
# 16. INTEGRAZIONE CON LA GRIGLIA COMPLETA
# ============================================================

hex_socioeconomico <- hex_grid %>%
  left_join(
    hex_cap_reddito %>%
      select(
        hex_id,
        cap_prevalente,
        n_civici_hex,
        n_cap_hex,
        n_civici_cap_prevalente,
        quota_civici_cap_prevalente,
        parita_primo_posto,
        qc_cap_hex,
        reddito_medio_cap
      ),
    by = "hex_id"
  )


# ============================================================
# 17. QC FINALE
# ============================================================

stopifnot(
  nrow(hex_socioeconomico) == 2254
)

stopifnot(
  !anyDuplicated(
    hex_socioeconomico$hex_id
  )
)

cat("\n--- QC FINALE SOCIOECONOMICO ---\n")

cat(
  "Esagoni totali:",
  nrow(hex_socioeconomico),
  "\n"
)

cat(
  "Esagoni con almeno un civico valido:",
  sum(
    !is.na(
      hex_socioeconomico$n_civici_hex
    )
  ),
  "\n"
)

cat(
  "Esagoni con CAP attribuito:",
  sum(
    !is.na(
      hex_socioeconomico$cap_prevalente
    )
  ),
  "\n"
)

cat(
  "Esagoni con parità CAP:",
  sum(
    hex_socioeconomico$qc_cap_hex ==
      "PARITA",
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Esagoni con reddito disponibile:",
  sum(
    !is.na(
      hex_socioeconomico$reddito_medio_cap
    )
  ),
  "\n"
)

cat(
  "Esagoni senza civici:",
  sum(
    is.na(
      hex_socioeconomico$n_civici_hex
    )
  ),
  "\n"
)


# ============================================================
# 18. TABELLA DI SINTESI
# ============================================================

tab_socioeconomico <- data.frame(
  
  indicatore = c(
    "Esagoni totali",
    "Esagoni con almeno un civico valido",
    "Esagoni con CAP attribuito",
    "Esagoni con parità tra CAP",
    "Esagoni con reddito disponibile",
    "Esagoni senza civici"
  ),
  
  valore = c(
    nrow(hex_socioeconomico),
    
    sum(
      !is.na(
        hex_socioeconomico$n_civici_hex
      )
    ),
    
    sum(
      !is.na(
        hex_socioeconomico$cap_prevalente
      )
    ),
    
    sum(
      hex_socioeconomico$qc_cap_hex ==
        "PARITA",
      na.rm = TRUE
    ),
    
    sum(
      !is.na(
        hex_socioeconomico$reddito_medio_cap
      )
    ),
    
    sum(
      is.na(
        hex_socioeconomico$n_civici_hex
      )
    )
  )
)

print(tab_socioeconomico)


# ============================================================
# 19. TABELLA REDDITO PER CAP
# ============================================================

tab_reddito_cap <- mef_cap_reddito %>%
  arrange(
    desc(reddito_medio_cap)
  )

print(tab_reddito_cap)


# ============================================================
# 20. ESPORTAZIONE TABELLE
# ============================================================

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  tab_socioeconomico,
  "outputs/tables/tab_6_contesto_socioeconomico.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  tab_reddito_cap,
  "outputs/tables/tab_6_reddito_cap.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ============================================================
# 21. FIGURA 6.8 - REDDITO MEDIO PER CAP
# ============================================================

library(patchwork)


# ------------------------------------------------------------
# 21.1 VARIABILE GRAFICA
# ------------------------------------------------------------

hex_reddito_plot <-
  hex_socioeconomico %>%
  mutate(
    reddito_plot =
      if_else(
        !is.na(reddito_medio_cap),
        reddito_medio_cap,
        NA_real_
      )
  )


# ------------------------------------------------------------
# 21.2 KPI
# ------------------------------------------------------------

kpi_cap_mef <-
  n_distinct(
    mef_cap_reddito$CAP[
      !is.na(mef_cap_reddito$reddito_medio_cap)
    ]
  )

kpi_esagoni_reddito <-
  sum(
    !is.na(
      hex_socioeconomico$reddito_medio_cap
    )
  )

kpi_reddito_min <-
  min(
    mef_cap_reddito$reddito_medio_cap,
    na.rm = TRUE
  )

kpi_reddito_max <-
  max(
    mef_cap_reddito$reddito_medio_cap,
    na.rm = TRUE
  )


# ------------------------------------------------------------
# 21.3 MAPPA
# ------------------------------------------------------------

fig_mappa_reddito <-
  ggplot() +
  
  # Griglia territoriale standard
  geom_sf(
    data = hex_socioeconomico,
    fill = "#FCFCFD",
    color = "#C7CDD2",
    linewidth = 0.16
  ) +
  
  # Reddito associato tramite CAP prevalente
  geom_sf(
    data = hex_reddito_plot,
    aes(
      fill = reddito_plot
    ),
    color = "#C7CDD2",
    linewidth = 0.10
  ) +
  
  # Palette socioeconomica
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
      accuracy = 1,
      big.mark = ".",
      decimal.mark = ",",
      suffix = " €"
    ),
    
    na.value = NA,
    
    name =
      "Reddito medio\nper CAP"
  ) +
  
  # Confine comunale
  geom_sf(
    data = confine_palermo_m,
    fill = NA,
    color = "#34414A",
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
# 21.4 PANNELLO KPI
# ------------------------------------------------------------

fig_kpi_reddito <-
  ggplot() +
  
  # KPI 1 - CAP MEF
  
  annotate(
    "text",
    x = 0,
    y = 0.92,
    label = format(
      kpi_cap_mef,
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
    label = "CAP con dato MEF",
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
  
  
  # KPI 2 - esagoni coperti
  
  annotate(
    "text",
    x = 0,
    y = 0.69,
    label = format(
      kpi_esagoni_reddito,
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
    label = "esagoni con reddito",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.585,
    label = "disponibile",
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
  
  
  # KPI 3 - minimo CAP
  
  annotate(
    "text",
    x = 0,
    y = 0.42,
    label = scales::number(
      kpi_reddito_min,
      accuracy = 1,
      big.mark = ".",
      decimal.mark = ",",
      suffix = " €"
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
    label = "reddito medio minimo",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.315,
    label = "tra i CAP disponibili",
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
  
  
  # KPI 4 - massimo CAP
  
  annotate(
    "text",
    x = 0,
    y = 0.14,
    label = scales::number(
      kpi_reddito_max,
      accuracy = 1,
      big.mark = ".",
      decimal.mark = ",",
      suffix = " €"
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
    label = "reddito medio massimo",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.035,
    label = "tra i CAP disponibili",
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
# 21.5 COMPOSIZIONE PATCHWORK
# ------------------------------------------------------------

fig_reddito <-
  fig_mappa_reddito +
  fig_kpi_reddito +
  
  patchwork::plot_layout(
    widths = c(
      3.15,
      1
    )
  ) +
  
  patchwork::plot_annotation(
    
    title =
      "Reddito complessivo medio per CAP",
    
    subtitle =
      paste0(
        "Reddito complessivo medio MEF 2024 associato ",
        "agli esagoni tramite CAP prevalente"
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


# ============================================================
# 22. SALVATAGGIO FIGURA
# ============================================================

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)


path_fig_reddito <-
  paste0(
    "outputs/figures/",
    "fig_08_reddito_medio_cap_palermo.jpg"
  )


ggsave(
  filename = path_fig_reddito,
  plot = fig_reddito,
  device = "jpeg",
  width = 10,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "#FFFFFF"
)


cat(
  "\nFigura reddito:",
  file.exists(path_fig_reddito),
  "\n"
)

cat(
  "CAP con dato MEF:",
  kpi_cap_mef,
  "\n"
)

cat(
  "Esagoni con reddito:",
  kpi_esagoni_reddito,
  "\n"
)

cat(
  "Reddito medio minimo CAP:",
  round(kpi_reddito_min),
  "\n"
)

cat(
  "Reddito medio massimo CAP:",
  round(kpi_reddito_max),
  "\n"
)

# ============================================================
# 23. SALVATAGGIO LAYER SOCIOECONOMICO
# ============================================================

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  hex_socioeconomico,
  "data/processed/hex_socioeconomico_300m_palermo.rds"
)

st_write(
  hex_socioeconomico,
  "data/processed/hex_socioeconomico_300m_palermo.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)


# ============================================================
# 24. QC OUTPUT
# ============================================================

stopifnot(
  file.exists(
    "data/processed/hex_socioeconomico_300m_palermo.rds"
  )
)

stopifnot(
  file.exists(
    "data/processed/hex_socioeconomico_300m_palermo.geojson"
  )
)

stopifnot(
  file.exists(
    "outputs/tables/tab_6_contesto_socioeconomico.csv"
  )
)

stopifnot(
  file.exists(
    "outputs/tables/tab_6_reddito_cap.csv"
  )
)

stopifnot(
  file.exists(
    "outputs/figures/fig_08_reddito_medio_cap_palermo.jpg"
  )
)

cat(
  "\n============================================================\n",
  "07_integrazione_contesto_socioeconomico.R COMPLETATO\n",
  "============================================================\n"
)

# Nota QC:
# per il CAP 90148 il dataset MEF 2024 non riporta
# né la frequenza né l'ammontare del reddito complessivo.
# Gli esagoni associati a tale CAP mantengono pertanto
# reddito_medio_cap = NA, senza procedure di imputazione.