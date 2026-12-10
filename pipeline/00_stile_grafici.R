# ============================================================
# PIPELINE 25.09 - DIGITAL TWIN PALERMO
# 00 - STILE GRAFICO COMUNE TESI / DASHBOARD
# ============================================================

# OBIETTIVO
# Definire uno stile grafico unico per tutte le figure prodotte
# dalla pipeline della tesi.
#
# PRINCIPI VISIVI
# - sfondo bianco;
# - territorio neutro;
# - colori elettrici per le dimensioni del Digital Twin;
# - assenza del fenomeno rappresentata in grigio chiarissimo;
# - confine territoriale antracite;
# - tipografia e dimensioni uniformi;
# - leggibilità sia a schermo sia su carta;
# - esportazione standard 10 x 7 pollici a 300 dpi.
#
# UTILIZZO
#
# source("pipeline/00_stile_grafici.R")
#
# ============================================================

library(ggplot2)

# ------------------------------------------------------------
# 1. PALETTE GENERALE
# ------------------------------------------------------------

# Testo principale
COL_TEXT <- "#17212B"

# Testo secondario
COL_TEXT_SECONDARY <- "#53606B"

# Caption / fonte
COL_TEXT_CAPTION <- "#66727C"

# Sfondo
COL_BACKGROUND <- "#FFFFFF"

# Territorio senza fenomeno / valore zero
COL_ZERO <- "#ECEFF1"

# Informazioni territoriali secondarie
COL_CONTEXT <- "#D9DEE2"

# Grigio intermedio
COL_GREY <- "#9CA3AF"

# Confine territoriale
COL_BOUNDARY <- "#34414A"

# Separazione tra esagoni
COL_HEX_BORDER <- "#FFFFFF"


# ------------------------------------------------------------
# 2. COLORI DELLE DIMENSIONI DEL DIGITAL TWIN
# ------------------------------------------------------------

# Colori principali delle quattro dimensioni.
#
# Questi colori identificano concettualmente:
#
# STAY   = ricettività / permanenza
# MOVE   = interfacce di viaggio / mobilità
# VISIT  = destinazioni / attrattori
# ACCESS = accessibilità urbana

COL_STAY   <- "#00C2A8"   # verde acqua
COL_MOVE   <- "#A3E635"   # lime (aree)
COL_MOVE_DARK <- "#6A9C0F"   # lime scuro (punti, testi, numeri)
COL_VISIT  <- "#FF2D95"   # magenta
COL_ACCESS <- "#8B5CF6"   # viola


# ------------------------------------------------------------
# 3. COLORI DECISIONALI E SUPPLY
# ------------------------------------------------------------

# Evidenze decisionali / ranking / candidati prioritari
COL_HIGHLIGHT <- "#1F3BFF"

# Offerta / competitor
COL_SUPPLY <- "#343A40"

# Compatibilità con script precedenti
COL_PRIMARY <- COL_STAY
COL_SECONDARY <- "#8FE9DC"


# ------------------------------------------------------------
# 4. PALETTE CONTINUE
# ------------------------------------------------------------

# STAY
PAL_STAY <- c(
  "#E6FAF7",
  "#A7EDE3",
  "#4FD8C5",
  "#00C2A8",
  "#00897A",
  "#00574E"
)

# MOVE
PAL_MOVE <- c(
  "#F4FCE3",
  "#D9F99D",
  "#BEF264",
  "#A3E635",
  "#6A9C0F",
  "#3F6212"
)

# VISIT
PAL_VISIT <- c(
  "#FFE4F1",
  "#FFB3D7",
  "#FF70B5",
  "#FF2D95",
  "#C2126E",
  "#7A0B45"
)

# ACCESS
PAL_ACCESS <- c(
  "#EFE9FE",
  "#D4C5FD",
  "#B39BFA",
  "#8B5CF6",
  "#6D28D9",
  "#4C1D95"
)

# CONTESTO (popolazione, reddito, OMI): scala neutra unica,
# perché queste variabili non entrano nel modello decisionale
PAL_CONTEXT <- c(
  "#F6F7F9",
  "#DDE3EA",
  "#B4C0CD",
  "#8496AA",
  "#56697F",
  "#2E3D50"
)

COL_CONTEXT_ACCENT <- "#56697F"


# ------------------------------------------------------------
# 5. POSIZIONE DEI COLORI NELLE SCALE CONTINUE
# ------------------------------------------------------------

# La distribuzione non uniforme permette ai valori medio-bassi
# di diventare visibili senza comprimere gli hotspot.

SCALE_VALUES_TESI <- c(
  0,
  0.08,
  0.20,
  0.40,
  0.70,
  1
)


# ------------------------------------------------------------
# 6. DIMENSIONI STANDARD DELLE FIGURE
# ------------------------------------------------------------

FIG_WIDTH <- 10
FIG_HEIGHT <- 7

# Variante compatta
FIG_HEIGHT_COMPACT <- 6

# Risoluzione
FIG_DPI <- 300

# Qualità JPEG
FIG_QUALITY <- 95


# ------------------------------------------------------------
# 7. PARAMETRI TIPOGRAFICI
# ------------------------------------------------------------

FONT_FAMILY <- "sans"

TITLE_SIZE <- 17
SUBTITLE_SIZE <- 11
LEGEND_TITLE_SIZE <- 9.5
LEGEND_TEXT_SIZE <- 8.5
CAPTION_SIZE <- 8

# Compatibilità con eventuali grafici base R
TITLE_CEX <- 1.15
SUBTITLE_CEX <- 0.95
AXIS_CEX <- 0.90
LEGEND_CEX <- 0.85


# ------------------------------------------------------------
# 8. PARAMETRI CARTOGRAFICI
# ------------------------------------------------------------

HEX_BORDER_WIDTH <- 0.05
BOUNDARY_WIDTH <- 0.32

LEGEND_KEY_HEIGHT <- 14
LEGEND_KEY_WIDTH <- 3.5


# ------------------------------------------------------------
# 9. TEMA GGPLOT - MAPPE
# ------------------------------------------------------------

tema_mappa_tesi <-
  ggplot2::theme_void(
    base_family = FONT_FAMILY
  ) +
  
  ggplot2::theme(
    
    # Sfondo
    plot.background =
      ggplot2::element_rect(
        fill = COL_BACKGROUND,
        color = NA
      ),
    
    panel.background =
      ggplot2::element_rect(
        fill = COL_BACKGROUND,
        color = NA
      ),
    
    
    # Titolo
    plot.title =
      ggplot2::element_text(
        size = TITLE_SIZE,
        face = "bold",
        color = COL_TEXT,
        hjust = 0,
        margin = ggplot2::margin(
          b = 5
        )
      ),
    
    
    # Sottotitolo
    plot.subtitle =
      ggplot2::element_text(
        size = SUBTITLE_SIZE,
        color = COL_TEXT_SECONDARY,
        hjust = 0,
        margin = ggplot2::margin(
          b = 12
        )
      ),
    
    
    # Caption
    plot.caption =
      ggplot2::element_text(
        size = CAPTION_SIZE,
        color = COL_TEXT_CAPTION,
        hjust = 0,
        lineheight = 1.15,
        margin = ggplot2::margin(
          t = 10
        )
      ),
    
    
    # Legenda
    legend.position = "right",
    
    legend.title =
      ggplot2::element_text(
        size = LEGEND_TITLE_SIZE,
        face = "bold",
        color = COL_TEXT
      ),
    
    legend.text =
      ggplot2::element_text(
        size = LEGEND_TEXT_SIZE,
        color = COL_TEXT_SECONDARY
      ),
    
    legend.key.height =
      grid::unit(
        LEGEND_KEY_HEIGHT,
        "mm"
      ),
    
    legend.key.width =
      grid::unit(
        LEGEND_KEY_WIDTH,
        "mm"
      ),
    
    
    # Margini
    plot.margin =
      ggplot2::margin(
        t = 14,
        r = 16,
        b = 12,
        l = 16
      )
  )


# ------------------------------------------------------------
# 10. TEMA GGPLOT - GRAFICI TRADIZIONALI
# ------------------------------------------------------------

tema_grafico_tesi <-
  ggplot2::theme_minimal(
    base_family = FONT_FAMILY
  ) +
  
  ggplot2::theme(
    
    plot.background =
      ggplot2::element_rect(
        fill = COL_BACKGROUND,
        color = NA
      ),
    
    panel.background =
      ggplot2::element_rect(
        fill = COL_BACKGROUND,
        color = NA
      ),
    
    plot.title =
      ggplot2::element_text(
        size = TITLE_SIZE,
        face = "bold",
        color = COL_TEXT
      ),
    
    plot.subtitle =
      ggplot2::element_text(
        size = SUBTITLE_SIZE,
        color = COL_TEXT_SECONDARY
      ),
    
    plot.caption =
      ggplot2::element_text(
        size = CAPTION_SIZE,
        color = COL_TEXT_CAPTION,
        hjust = 0
      ),
    
    axis.title =
      ggplot2::element_text(
        color = COL_TEXT,
        size = 10
      ),
    
    axis.text =
      ggplot2::element_text(
        color = COL_TEXT_SECONDARY,
        size = 9
      ),
    
    panel.grid.minor =
      ggplot2::element_blank(),
    
    panel.grid.major =
      ggplot2::element_line(
        color = "#E8ECEF",
        linewidth = 0.35
      ),
    
    legend.title =
      ggplot2::element_text(
        size = LEGEND_TITLE_SIZE,
        face = "bold",
        color = COL_TEXT
      ),
    
    legend.text =
      ggplot2::element_text(
        size = LEGEND_TEXT_SIZE,
        color = COL_TEXT_SECONDARY
      )
  )


# ------------------------------------------------------------
# 11. FUNZIONI PER LE SCALE CONTINUE
# ------------------------------------------------------------

scala_fill_stay <- function(
    name = NULL,
    trans = "sqrt",
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ","
    )
) {
  
  ggplot2::scale_fill_gradientn(
    colours = PAL_STAY,
    values = scales::rescale(
      SCALE_VALUES_TESI
    ),
    trans = trans,
    labels = labels,
    na.value = NA,
    name = name
  )
}


scala_fill_move <- function(
    name = NULL,
    trans = "sqrt",
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ","
    )
) {
  
  ggplot2::scale_fill_gradientn(
    colours = PAL_MOVE,
    values = scales::rescale(
      SCALE_VALUES_TESI
    ),
    trans = trans,
    labels = labels,
    na.value = NA,
    name = name
  )
}


scala_fill_visit <- function(
    name = NULL,
    trans = "sqrt",
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ","
    )
) {
  
  ggplot2::scale_fill_gradientn(
    colours = PAL_VISIT,
    values = scales::rescale(
      SCALE_VALUES_TESI
    ),
    trans = trans,
    labels = labels,
    na.value = NA,
    name = name
  )
}


scala_fill_access <- function(
    name = NULL,
    trans = "sqrt",
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ","
    )
) {
  
  ggplot2::scale_fill_gradientn(
    colours = PAL_ACCESS,
    values = scales::rescale(
      SCALE_VALUES_TESI
    ),
    trans = trans,
    labels = labels,
    na.value = NA,
    name = name
  )
}


# ------------------------------------------------------------
# 12. FUNZIONE CONTORNO TERRITORIALE
# ------------------------------------------------------------

# Utilizzo:
#
# geom_contorno_tesi(contorno_palermo)

geom_contorno_tesi <- function(data) {
  
  ggplot2::geom_sf(
    data = data,
    fill = NA,
    color = COL_BOUNDARY,
    linewidth = BOUNDARY_WIDTH,
    inherit.aes = FALSE
  )
}


# ------------------------------------------------------------
# 13. FUNZIONE BASE TERRITORIALE
# ------------------------------------------------------------

# Disegna tutti gli esagoni in grigio chiarissimo.
#
# Utilizzo:
#
# geom_base_esagoni(hex_data)

geom_base_esagoni <- function(data) {
  
  ggplot2::geom_sf(
    data = data,
    fill = COL_ZERO,
    color = COL_HEX_BORDER,
    linewidth = HEX_BORDER_WIDTH,
    inherit.aes = FALSE
  )
}


# ------------------------------------------------------------
# 14. FUNZIONE DI ESPORTAZIONE GGPLOT
# ------------------------------------------------------------

salva_figura_tesi <- function(
    plot,
    filename,
    width = FIG_WIDTH,
    height = FIG_HEIGHT
) {
  
  if (height > 8) {
    stop(
      "L'altezza richiesta supera il limite massimo di 8 pollici."
    )
  }
  
  ggplot2::ggsave(
    filename = filename,
    plot = plot,
    device = "jpeg",
    width = width,
    height = height,
    units = "in",
    dpi = FIG_DPI,
    bg = COL_BACKGROUND
  )
}


# ------------------------------------------------------------
# 15. FUNZIONE PER APRIRE UN FILE JPG - BASE R
# ------------------------------------------------------------

# Mantenuta per compatibilità con eventuali figure base R.

apri_jpg_tesi <- function(
    filename,
    width = FIG_WIDTH,
    height = FIG_HEIGHT
) {
  
  if (height > 8) {
    stop(
      "L'altezza richiesta supera il limite massimo di 8 pollici."
    )
  }
  
  jpeg(
    filename = filename,
    width = width,
    height = height,
    units = "in",
    res = FIG_DPI,
    quality = FIG_QUALITY,
    bg = COL_BACKGROUND
  )
}


# ------------------------------------------------------------
# 16. IMPOSTAZIONI BASE R - MAPPE
# ------------------------------------------------------------

imposta_mappa_tesi <- function() {
  
  par(
    mar = c(0.5, 0.5, 2.2, 0.5),
    family = FONT_FAMILY,
    bg = COL_BACKGROUND
  )
}


# ------------------------------------------------------------
# 17. IMPOSTAZIONI BASE R - GRAFICI
# ------------------------------------------------------------

imposta_grafico_tesi <- function() {
  
  par(
    mar = c(4.5, 4.5, 2.5, 1),
    family = FONT_FAMILY,
    bg = COL_BACKGROUND,
    col.axis = COL_TEXT,
    col.lab = COL_TEXT
  )
}


# ------------------------------------------------------------
# 18. CONTROLLO
# ------------------------------------------------------------

message(
  paste0(
    "Stile grafico tesi/DSS caricato | ",
    "10x7 in | 300 dpi | ",
    "palette Digital Twin attiva."
  )
)

