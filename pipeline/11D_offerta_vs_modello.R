# ============================================================
# 11D_offerta_vs_modello.R
# Lettura dell'offerta esistente con il modello.
#
# 1. In quali microaree si trovano le 64 location esistenti
#    (Top 20, rank 21-150, oltre 150, fuori screening).
# 2. Copertura entro 500 m (linea d'aria, punto rappresentativo)
#    di posti letto autonomi, destinazioni VISIT e interfacce MOVE:
#    automatici H24 esistenti, rete proposta (800 m) e insieme.
# 3. Sovrapposizione: solo H24, entrambi, solo rete (barre e mappa).
#
# Output:
#   outputs/tables/tab_6_offerta_vs_modello.csv
#   outputs/tables/tab_6_offerta_copertura.csv
#   outputs/figures/fig_17_offerta_vs_modello.jpg
#   outputs/tables/tab_6_sovrapposizione_h24_rete.csv
#   outputs/figures/fig_6_sovrapposizione_barre.png
#   outputs/figures/fig_6_sovrapposizione_mappa.png
# ============================================================

library(sf)
library(dplyr)
library(ggplot2)
library(patchwork)

source("pipeline/00_stile_grafici.R")

hex_model <- readRDS("data/processed/hex_location_intelligence_FINAL_palermo.rds")
hex_candidates <- readRDS("data/processed/hex_decision_candidates_FINAL_palermo.rds")
visit_poi <- readRDS("data/processed/visit_poi_final_palermo.rds")
travel_poi <- readRDS("data/processed/travel_interfaces_palermo.rds")
reti <- read.csv("outputs/tables/tab_6_reti_500_800.csv", stringsAsFactors = FALSE)
offerta <- read.csv("data/raw/competitors_palermo_verifica_supply_4.csv",
                    stringsAsFactors = FALSE, fileEncoding = "UTF-8")
offerta <- offerta[!is.na(offerta$LAT) & !is.na(offerta$LON), ]
stopifnot(nrow(offerta) == 64)

crs_m <- st_crs(hex_model)
offerta_sf <- st_transform(st_as_sf(offerta, coords = c("LON", "LAT"), crs = 4326), crs_m)
cand <- st_drop_geometry(hex_candidates)
master <- st_drop_geometry(hex_model)

# ------------------------------------------------------------
# 1. POSIZIONE DELL'OFFERTA NEL MODELLO
# ------------------------------------------------------------

idx <- vapply(st_intersects(offerta_sf, hex_model), function(i) if (length(i)) i[1] else NA_integer_, 1L)
offerta$hex_id <- hex_model$hex_id[idx]
offerta$rank_balanced <- cand$rank_balanced[match(offerta$hex_id, cand$hex_id)]
livelli <- c("Top 20", "Rank 21–150", "Candidate oltre 150", "Fuori screening")
r <- offerta$rank_balanced
offerta$classe <- factor(ifelse(is.na(r), livelli[4], ifelse(r <= 20, livelli[1], ifelse(r <= 150, livelli[2], livelli[3]))),
                         levels = livelli)

tab_pos <- as.data.frame(table(classe = offerta$classe))
names(tab_pos)[2] <- "location"
tab_pos$di_cui_h24 <- as.integer(table(factor(offerta$classe[offerta$tipo_supply == "AUTOMATICO_H24"],
                                              levels = levels(offerta$classe))))
tab_pos$microaree <- as.integer(tapply(offerta$hex_id, offerta$classe, function(x) length(unique(x)))[levels(offerta$classe)])
tab_pos$microaree[is.na(tab_pos$microaree)] <- 0L
tab_pos$etichetta <- paste0(tab_pos$location, " location\n", tab_pos$microaree, " microaree")
n_hex_offerta <- length(unique(offerta$hex_id))
write.csv(tab_pos[, c("classe", "location", "microaree", "di_cui_h24")], "outputs/tables/tab_6_offerta_vs_modello.csv", row.names = FALSE, fileEncoding = "UTF-8")

cat("\n========================================\n")
cat("OFFERTA ESISTENTE NEL MODELLO\n")
cat("========================================\n")
print(tab_pos[, c("classe", "location", "microaree", "di_cui_h24")], row.names = FALSE)
cat("Microaree distinte occupate dall'offerta:", n_hex_offerta, "\n")
cat("In microaree candidate:", sum(!is.na(offerta$rank_balanced)), "su", nrow(offerta), "\n")

# ------------------------------------------------------------
# 2. COPERTURA ENTRO 500 M
# ------------------------------------------------------------

xy_hex <- st_coordinates(suppressWarnings(st_point_on_surface(st_geometry(hex_model))))
rownames(xy_hex) <- hex_model$hex_id
xy_visit <- st_coordinates(st_transform(visit_poi, crs_m))
xy_travel <- st_coordinates(st_transform(travel_poi, crs_m))
xy_off <- st_coordinates(offerta_sf)

entro_500 <- function(A, N) {
  d <- vapply(seq_len(nrow(N)), function(j) sqrt((A[, 1] - N[j, 1])^2 + (A[, 2] - N[j, 2])^2), numeric(nrow(A)))
  apply(matrix(d, nrow(A)) <= 500, 1, any)
}
copertura <- function(N) {
  h <- entro_500(xy_hex, N)
  c(posti_letto_pct = 100 * sum(master$posti_letto_autonoma[h], na.rm = TRUE) /
                      sum(master$posti_letto_autonoma, na.rm = TRUE),
    destinazioni = sum(entro_500(xy_visit, N)),
    interfacce = sum(entro_500(xy_travel, N)))
}

rete <- reti$hex_id[reti$distanza_minima == 800]
stopifnot(length(rete) == 10)
h24 <- offerta$tipo_supply == "AUTOMATICO_H24"

tab_cop <- data.frame(
  configurazione = c("Automatici H24 esistenti", "Tutta l'offerta esistente", "Rete proposta", "Insieme: rete + H24 esistenti"),
  punti = c(sum(h24), nrow(offerta), 10, 10 + sum(h24)),
  rbind(copertura(xy_off[h24, , drop = FALSE]), copertura(xy_off),
        copertura(xy_hex[rete, , drop = FALSE]),
        copertura(rbind(xy_hex[rete, , drop = FALSE], xy_off[h24, , drop = FALSE]))),
  row.names = NULL
)
tab_cop$posti_letto_pct <- round(tab_cop$posti_letto_pct, 1)
write.csv(tab_cop, "outputs/tables/tab_6_offerta_copertura.csv", row.names = FALSE, fileEncoding = "UTF-8")
print(tab_cop, row.names = FALSE)

# ------------------------------------------------------------
# 3. FIGURA
# ------------------------------------------------------------

col_classi <- c("Top 20" = COL_HIGHLIGHT, "Rank 21–150" = "#6F86FF",
                "Candidate oltre 150" = "#C9D1FF", "Fuori screening" = "#C9CFD4")

pannello_a <- ggplot(tab_pos, aes(x = location, y = classe, fill = classe)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = etichetta), hjust = -0.08, fontface = "bold", size = 3.5, lineheight = 0.95, color = COL_TEXT) +
  scale_y_discrete(limits = rev(levels(tab_pos$classe))) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.6))) +
  scale_fill_manual(values = col_classi, guide = "none") +
  labs(title = paste0("A · Le ", nrow(offerta), " location nel modello"),
       subtitle = paste0("Rank della microarea nello scenario Bilanciato\n", nrow(offerta), " location in ", n_hex_offerta,
                         " microaree: più operatori nello stesso esagono"), x = NULL, y = NULL) +
  tema_grafico_tesi +
  theme(panel.grid.major.y = element_blank(), axis.text.x = element_blank(),
        panel.grid.major.x = element_blank(), plot.title.position = "plot",
        plot.title = element_text(size = 14, face = "bold"), plot.subtitle = element_text(size = 10.5))

sel <- c("Automatici H24 esistenti", "Rete proposta", "Insieme: rete + H24 esistenti")
cop <- tab_cop[tab_cop$configurazione %in% sel, ]
dati_b <- rbind(
  data.frame(configurazione = cop$configurazione, misura = "Posti letto autonomi",
             quota = cop$posti_letto_pct / 100, etichetta = paste0(formatC(cop$posti_letto_pct, format = "f", digits = 0), "%")),
  data.frame(configurazione = cop$configurazione, misura = "Destinazioni VISIT",
             quota = cop$destinazioni / nrow(visit_poi), etichetta = paste0(cop$destinazioni, "/", nrow(visit_poi))),
  data.frame(configurazione = cop$configurazione, misura = "Interfacce di viaggio",
             quota = cop$interfacce / nrow(travel_poi), etichetta = paste0(cop$interfacce, "/", nrow(travel_poi)))
)
dati_b$configurazione <- factor(dati_b$configurazione, levels = sel)
dati_b$misura <- factor(dati_b$misura, levels = c("Posti letto autonomi", "Destinazioni VISIT", "Interfacce di viaggio"))
col_conf <- c("Automatici H24 esistenti" = "#FF6A00", "Rete proposta" = COL_HIGHLIGHT,
              "Insieme: rete + H24 esistenti" = "#0B1530")

pannello_b <- ggplot(dati_b, aes(x = misura, y = quota, fill = configurazione)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.72) +
  geom_text(aes(label = etichetta), position = position_dodge(width = 0.78),
            vjust = -0.45, size = 3.1, fontface = "bold", color = COL_TEXT) +
  scale_fill_manual(values = col_conf, name = NULL) +
  scale_y_continuous(limits = c(0, 1), labels = function(z) paste0(z * 100, "%"), expand = c(0, 0)) +
  labs(title = "B · Cosa raggiungono entro 500 m",
       subtitle = "Quota coperta entro 500 m in linea d'aria da almeno un punto", x = NULL, y = NULL) +
  tema_grafico_tesi +
  theme(legend.position = "bottom", panel.grid.major.x = element_blank(), plot.title.position = "plot",
        plot.title = element_text(size = 14, face = "bold"), plot.subtitle = element_text(size = 10.5))

fig_offerta_modello <- (pannello_a | pannello_b) +
  plot_layout(widths = c(0.8, 1.2)) +
  plot_annotation(
    title = "L'offerta esistente letta con il modello",
    caption = paste0("Copertura indicativa: distanze in linea d'aria; posti letto riferiti alle microaree il cui punto rappresentativo ",
                     "cade entro 500 m.\nRete proposta: scenario Bilanciato, pool Top 150, 10 nodi, distanza minima 800 m. Elaborazione propria."),
    theme = tema_grafico_tesi
  )

salva_figura_tesi(fig_offerta_modello, "outputs/figures/fig_17_offerta_vs_modello.jpg",
                  width = FIG_WIDTH, height = FIG_HEIGHT_COMPACT)
cat("Figura salvata: outputs/figures/fig_17_offerta_vs_modello.jpg\n")

# ============================================================
# 4. SOVRAPPOSIZIONE TRA H24 ESISTENTI E RETE PROPOSTA
# Stessi oggetti e stessa regola dei 500 m della Figura 17B.
# Ogni elemento è raggiunto solo dagli H24, da entrambi o solo
# dalla rete.
#
# Output:
#   outputs/tables/tab_6_sovrapposizione_h24_rete.csv
#   outputs/figures/fig_6_sovrapposizione_barre.png
#   outputs/figures/fig_6_sovrapposizione_mappa.png
# ============================================================

COL_SOLO_H24 <- "#EE7A1E"
COL_ENTRAMBI <- "#7B5CC4"
COL_SOLO_RETE <- "#2338F5"
COL_FONDO_BARRA <- "#E9ECF1"

xy_h24 <- xy_off[h24, , drop = FALSE]
xy_rete <- xy_hex[rete, , drop = FALSE]

scomponi <- function(A, peso = rep(1, nrow(A))) {
  a <- entro_500(A, xy_h24)
  b <- entro_500(A, xy_rete)
  peso[is.na(peso)] <- 0
  c(solo_h24 = sum(peso[a & !b]), entrambi = sum(peso[a & b]),
    solo_rete = sum(peso[b & !a]), insieme = sum(peso[a | b]), totale = sum(peso))
}

tab_sov <- data.frame(
  categoria = c("Posti letto in ricettività autonoma", "Destinazioni VISIT", "Interfacce di viaggio"),
  rbind(scomponi(xy_hex, master$posti_letto_autonoma), scomponi(xy_visit), scomponi(xy_travel)),
  row.names = NULL
)

# Controllo: l'insieme deve coincidere con la Figura 17B
cop_insieme <- tab_cop[tab_cop$configurazione == "Insieme: rete + H24 esistenti", ]
stopifnot(
  abs(100 * tab_sov$insieme[1] / tab_sov$totale[1] - cop_insieme$posti_letto_pct) < 0.05,
  tab_sov$insieme[2] == cop_insieme$destinazioni,
  tab_sov$insieme[3] == cop_insieme$interfacce,
  all(tab_sov$solo_h24 + tab_sov$entrambi + tab_sov$solo_rete == tab_sov$insieme)
)

tab_sov_out <- tab_sov
tab_sov_out$unita <- c("% posti letto", "destinazioni", "interfacce")
tab_sov_out[1, c("solo_h24", "entrambi", "solo_rete", "insieme")] <-
  round(100 * tab_sov[1, c("solo_h24", "entrambi", "solo_rete", "insieme")] / tab_sov$totale[1], 1)
tab_sov_out$totale[1] <- 100
write.csv(tab_sov_out[, c("categoria", "unita", "solo_h24", "entrambi", "solo_rete", "insieme", "totale")],
          "outputs/tables/tab_6_sovrapposizione_h24_rete.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("\nSOVRAPPOSIZIONE H24 / RETE (entro 500 m)\n")
print(tab_sov_out[, c("categoria", "solo_h24", "entrambi", "solo_rete", "insieme", "totale")], row.names = FALSE)

# ------------------------------------------------------------
# 4A. BARRE DI COMPLEMENTARITÀ
# ------------------------------------------------------------

parti <- c("Solo H24 esistenti", "Entrambi", "Solo rete proposta")
col_parti <- setNames(c(COL_SOLO_H24, COL_ENTRAMBI, COL_SOLO_RETE), parti)
categorie <- tab_sov$categoria

etichetta_valore <- function(v, i) {
  if (i == 1) paste0(formatC(100 * v / tab_sov$totale[1], format = "f", digits = 0), "%") else as.character(v)
}

dati_barre <- do.call(rbind, lapply(seq_len(nrow(tab_sov)), function(i) {
  v <- unlist(tab_sov[i, c("solo_h24", "entrambi", "solo_rete")])
  q <- v / tab_sov$totale[i]
  data.frame(categoria = categorie[i], parte = parti, quota = q,
             inizio = cumsum(q) - q, fine = cumsum(q),
             etichetta = vapply(v, etichetta_valore, character(1), i = i))
}))
dati_barre$categoria <- factor(dati_barre$categoria, levels = rev(categorie))
dati_barre$parte <- factor(dati_barre$parte, levels = parti)
dati_barre$y <- as.numeric(dati_barre$categoria)

dati_tot <- data.frame(
  categoria = factor(categorie, levels = rev(categorie)),
  fine = tab_sov$insieme / tab_sov$totale,
  etichetta = c(paste0("insieme ", formatC(100 * tab_sov$insieme[1] / tab_sov$totale[1], format = "f", digits = 0), "%"),
                paste0("insieme ", tab_sov$insieme[2], "/", tab_sov$totale[2]),
                paste0("insieme ", tab_sov$insieme[3], "/", tab_sov$totale[3]))
)
dati_tot$y <- as.numeric(dati_tot$categoria)
dati_tot$etichetta_totale <- c("100% dei posti letto", paste0(tab_sov$totale[2], " destinazioni"),
                               paste0(tab_sov$totale[3], " interfacce"))

h_barra <- 0.27
fig_barre <- ggplot() +
  geom_rect(data = dati_tot, aes(xmin = 0, xmax = 1, ymin = y - h_barra, ymax = y + h_barra),
            fill = COL_FONDO_BARRA) +
  geom_rect(data = dati_barre, aes(xmin = inizio, xmax = fine, ymin = y - h_barra, ymax = y + h_barra, fill = parte)) +
  geom_text(data = dati_barre[dati_barre$quota >= 0.03, ],
            aes(x = (inizio + fine) / 2, y = y, label = etichetta),
            color = "white", fontface = "bold", size = 4, family = FONT_FAMILY) +
  geom_text(data = dati_tot, aes(x = fine + 0.012, y = y, label = etichetta),
            hjust = 0, fontface = "bold", size = 3.9, color = COL_TEXT, family = FONT_FAMILY) +
  geom_text(data = dati_tot, aes(x = 1, y = y + h_barra + 0.08, label = etichetta_totale),
            hjust = 1, vjust = 0, size = 3.1, color = COL_TEXT_CAPTION, family = FONT_FAMILY) +
  scale_y_continuous(breaks = dati_tot$y, labels = as.character(dati_tot$categoria),
                     expand = expansion(add = c(0.45, 0.55))) +
  scale_x_continuous(limits = c(0, 1.02), expand = c(0, 0)) +
  scale_fill_manual(values = col_parti, name = NULL, drop = FALSE) +
  labs(title = "Chi raggiunge cosa, entro 500 m",
       subtitle = "5 depositi automatici H24 esistenti e 10 nodi della rete proposta: cosa raggiunge ciascuno e cosa entrambi",
       caption = paste0("Distanze in linea d'aria; posti letto riferiti alle microaree il cui punto rappresentativo cade entro 500 m.\n",
                        "Rete proposta: scenario Bilanciato, pool Top 150, 10 nodi, distanza minima 800 m. Elaborazione propria."),
       x = NULL, y = NULL) +
  tema_grafico_tesi +
  theme(legend.position = "bottom", panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        axis.text.x = element_blank(), axis.text.y = element_text(size = 11.5, color = COL_TEXT),
        plot.title.position = "plot", plot.title = element_text(size = 16, face = "bold"),
        plot.subtitle = element_text(size = 11))

ggsave("outputs/figures/fig_6_sovrapposizione_barre.png", fig_barre,
       width = FIG_WIDTH, height = 4.6, units = "in", dpi = FIG_DPI, bg = COL_BACKGROUND)
cat("Figura salvata: outputs/figures/fig_6_sovrapposizione_barre.png\n")

# ------------------------------------------------------------
# 4B. MAPPA DELLE AREE SOVRAPPOSTE
# ------------------------------------------------------------

h24_sf <- offerta_sf[h24, ]
nodi_sf <- st_as_sf(data.frame(hex_id = rete, nodo = reti$nodo_rete[reti$distanza_minima == 800]),
                    geometry = st_sfc(lapply(seq_len(nrow(xy_rete)), function(i) st_point(xy_rete[i, ])), crs = crs_m))
confine <- st_union(hex_model)

area_h24 <- st_union(st_buffer(h24_sf, 500))
area_rete <- st_union(st_buffer(nodi_sf, 500))
area_entrambi <- st_intersection(area_h24, area_rete)
area_solo_h24 <- st_difference(area_h24, area_rete)
area_solo_rete <- st_difference(area_rete, area_h24)

aree <- st_sf(parte = factor(parti, levels = parti),
              geometry = c(area_solo_h24, area_entrambi, area_solo_rete))
aree <- aree[!st_is_empty(aree), ]

# Inquadratura sul gruppo principale: i punti a più di 3 km da ogni
# altro punto (Mondello) restano visibili nel riquadro di Palermo.
punti_tutti <- rbind(xy_rete, xy_h24)
d_min <- apply(as.matrix(dist(punti_tutti)) + diag(Inf, nrow(punti_tutti)), 1, min)
isolati <- d_min > 3000
nodi_fuori <- nodi_sf$nodo[isolati[seq_len(nrow(xy_rete))]]
punti_zoom <- st_as_sf(as.data.frame(punti_tutti[!isolati, , drop = FALSE]), coords = c("X", "Y"), crs = crs_m)
bb <- st_bbox(st_buffer(punti_zoom, 500))
xlim_z <- c(bb[["xmin"]], bb[["xmax"]]) + c(-800, 800)
ylim_z <- c(bb[["ymin"]], bb[["ymax"]]) + c(-800, 800)
hex_vista <- st_crop(hex_model["hex_id"], c(xmin = xlim_z[1], xmax = xlim_z[2], ymin = ylim_z[1], ymax = ylim_z[2]))

mappa_zoom <- ggplot() +
  geom_sf(data = confine, fill = "#F4F6FA", colour = NA) +
  geom_sf(data = hex_vista, fill = NA, colour = "#DCE2EA", linewidth = 0.15) +
  geom_sf(data = confine, fill = NA, colour = "#9AA8BD", linewidth = 0.5) +
  geom_sf(data = aree, aes(fill = parte), alpha = 0.55, colour = NA) +
  geom_sf(data = h24_sf, aes(shape = "Deposito automatico H24"), size = 3.4, colour = "#C25A00", fill = "#FFFFFF", stroke = 1.1) +
  geom_sf(data = nodi_sf, size = 6, colour = "#FFFFFF", fill = "#0B2A8B", shape = 21, stroke = 0.8) +
  geom_sf_text(data = nodi_sf, aes(label = nodo), colour = "#FFFFFF", fontface = "bold", size = 3, family = FONT_FAMILY) +
  scale_fill_manual(values = col_parti, name = NULL, drop = FALSE) +
  scale_shape_manual(values = c("Deposito automatico H24" = 24), name = NULL) +
  coord_sf(xlim = xlim_z, ylim = ylim_z, expand = FALSE, datum = NA) +
  guides(fill = guide_legend(order = 1, override.aes = list(alpha = 0.7)), shape = guide_legend(order = 2)) +
  labs(title = "Dove si sovrappongono, entro 500 m",
       subtitle = "Aree entro 500 m dai 5 depositi automatici H24 esistenti e dai 10 nodi della rete proposta",
       caption = paste0("Buffer di 500 m in linea d'aria. Numerazione dei nodi come nella Figura 15.\n",
                        if (length(nodi_fuori)) paste0("Fuori riquadro: nodo ", paste(nodi_fuori, collapse = ", "),
                                                        ", raggiunto solo dalla rete (vedi riquadro).") else "",
                        "\n",
                        "Rete proposta: scenario Bilanciato, pool Top 150, 10 nodi, distanza minima 800 m. Elaborazione propria.")) +
  tema_mappa_tesi +
  theme(legend.position = "bottom", plot.title.position = "plot", legend.key.height = unit(0.45, "cm"), legend.key.width = unit(0.6, "cm"),
        plot.title = element_text(size = 16, face = "bold"), plot.subtitle = element_text(size = 11))

riquadro <- ggplot() +
  geom_sf(data = confine, fill = "#F4F6FA", colour = "#9AA8BD", linewidth = 0.3) +
  geom_sf(data = aree, aes(fill = parte), alpha = 0.8, colour = NA, show.legend = FALSE) +
  geom_sf(data = nodi_sf[nodi_sf$nodo %in% nodi_fuori, ], size = 1.6, colour = "#0B2A8B") +
  geom_sf_text(data = nodi_sf[nodi_sf$nodo %in% nodi_fuori, ], aes(label = nodo), nudge_x = 900,
               size = 2.6, fontface = "bold", colour = "#0B2A8B", family = FONT_FAMILY) +
  geom_rect(aes(xmin = xlim_z[1], xmax = xlim_z[2], ymin = ylim_z[1], ymax = ylim_z[2]),
            fill = NA, colour = COL_TEXT, linewidth = 0.4) +
  scale_fill_manual(values = col_parti, drop = FALSE) +
  coord_sf(datum = NA) +
  theme_void() +
  theme(panel.background = element_rect(fill = "#FFFFFF", colour = "#C9CFD4", linewidth = 0.4))

fig_mappa <- mappa_zoom + inset_element(riquadro, left = 0.0, bottom = 0.0, right = 0.2, top = 0.33, align_to = "panel")

ggsave("outputs/figures/fig_6_sovrapposizione_mappa.png", fig_mappa,
       width = FIG_WIDTH, height = FIG_HEIGHT, units = "in", dpi = FIG_DPI, bg = COL_BACKGROUND)
cat("Figura salvata: outputs/figures/fig_6_sovrapposizione_mappa.png\n")
