# ============================================================
# 11C_profilo_nodi_rete.R
# Tabella e figura dei nodi della rete proposta
# (scenario Bilanciato, pool Top 150, distanza minima 800 m).
#
# Ogni nodo riceve un nome di riferimento: il luogo noto più
# vicino tra destinazioni VISIT e interfacce MOVE, con la
# stessa regola usata nel DSS:
#   1. luogo simbolo entro 450 m
#   2. luogo noto entro 450 m
#   3. altrimenti il punto di riferimento più vicino entro 400 m
# Il nome indica la zona, non l'indirizzo del nodo.
#
# Output:
#   outputs/tables/tab_6_nodi_rete_800.csv
#   outputs/tables/tab_A2_stabilita_top20.csv  (Tabella A.2)
#   outputs/figures/fig_16_profilo_nodi_rete.jpg
# ============================================================

library(sf)
library(dplyr)
library(ggplot2)

source("pipeline/00_stile_grafici.R")

hex_model <- readRDS("data/processed/hex_location_intelligence_FINAL_palermo.rds")
hex_candidates <- readRDS("data/processed/hex_decision_candidates_FINAL_palermo.rds")
visit_poi <- readRDS("data/processed/visit_poi_final_palermo.rds")
travel_poi <- readRDS("data/processed/travel_interfaces_palermo.rds")
reti <- read.csv("outputs/tables/tab_6_reti_500_800.csv", stringsAsFactors = FALSE)

rete <- reti[reti$distanza_minima == 800, ]
rete <- rete[order(rete$nodo_rete), ]
stopifnot(nrow(rete) == 10, all(rete$hex_id %in% hex_candidates$hex_id))

# ------------------------------------------------------------
# 1. NOME DI RIFERIMENTO DEI NODI
# ------------------------------------------------------------

FAMOSI <- rbind(
  data.frame(liv = 1,
    n = c("Quattro Canti", "Teatro Massimo Vittorio Emanuele", "Politeama", "Cattedrale",
          "Palazzo Reale o dei Normanni", "Stazione Centrale", "Palermo Centrale", "Vucciria", "Ballaro'", "Capo",
          "Mondello", "Orto Botanico", "Fontana Pretoria", "Palermo (Siremar)", "Palermo (Liberty Lines)",
          "Aeroporto Falcone Borsellino", "Parco Piersanti Mattarella (ex Giardino Inglese)", "Villa Giulia"),
    breve = c("Quattro Canti", "Teatro Massimo", "Politeama", "Cattedrale",
              "Palazzo dei Normanni", "Stazione Centrale", "Stazione Centrale", "Vucciria", "Ballarò", "Mercato del Capo",
              "Mondello", "Orto Botanico", "Piazza Pretoria", "Porto", "Porto",
              "Aeroporto", "Giardino Inglese", "Villa Giulia")),
  data.frame(liv = 2,
    n = c("Chiesa Santa Maria dell'Ammiraglio (detta Martorana)", "Chiesa di San Cataldo", "Porta Nuova",
          "Palazzo Chiaramonte o Steri", "Galleria Regionale della Sicilia \"Palazzo Abatellis\"",
          "Museo Archeologico Regionale \"A. Salinas\"", "Spasimo (Chiesa di S. Maria dello Spasimo)",
          "Chiesa della Santissima Trinità o Magione", "Chiesa di San Domenico", "Palazzo della Zisa", "Foro Italico",
          "Porta Felice", "Chiesa di San Giovanni degli Eremiti", "Palazzo delle Aquile (o Pretorio)", "Villa Bonanno",
          "Palazzo Butera", "Teatro Biondo", "Parco della Favorita", "Villa Trabia", "Castello a Mare",
          "Palermo Notarbartolo", "Chiesa del Gesu' o di Casa Professa", "Teatro Garibaldi", "Via Roma / Rinascente",
          "Palermo Libertà", "Villa Malfitano", "Giardino della Zisa", "Stand Florio", "Villa Sperlinga"),
    breve = c("Martorana", "San Cataldo", "Porta Nuova", "Steri", "Palazzo Abatellis", "Museo Salinas",
              "Lo Spasimo", "La Magione", "San Domenico", "Zisa", "Foro Italico", "Porta Felice",
              "San Giovanni degli Eremiti", "Palazzo delle Aquile", "Villa Bonanno", "Palazzo Butera", "Teatro Biondo",
              "Parco della Favorita", "Villa Trabia", "Castello a Mare", "Stazione Notarbartolo", "Casa Professa",
              "Teatro Garibaldi", "Via Roma", "Via Libertà", "Villa Malfitano", "Zisa", "Stand Florio", "Villa Sperlinga"))
)

crs_m <- st_crs(hex_model)
landmarks <- rbind(
  data.frame(n = visit_poi$nome, st_coordinates(st_transform(visit_poi, crs_m))),
  data.frame(n = travel_poi$nome_interfaccia, st_coordinates(st_transform(travel_poi, crs_m)))
)
landmarks$liv <- FAMOSI$liv[match(landmarks$n, FAMOSI$n)]
landmarks$breve <- ifelse(is.na(landmarks$liv), landmarks$n, FAMOSI$breve[match(landmarks$n, FAMOSI$n)])
via_lib <- grepl("^Via Libert", landmarks$n)
landmarks$breve[via_lib] <- "Via Libertà"
landmarks$liv[via_lib] <- 2

punti_rete <- suppressWarnings(st_point_on_surface(
  st_geometry(hex_model[match(rete$hex_id, hex_model$hex_id), ])))
xy_rete <- st_coordinates(punti_rete)

nome_riferimento <- vapply(seq_len(nrow(xy_rete)), function(i) {
  d <- sqrt((landmarks$X - xy_rete[i, 1])^2 + (landmarks$Y - xy_rete[i, 2])^2)
  for (ok in list(landmarks$liv %in% 1 & d <= 450, landmarks$liv %in% 2 & d <= 450, d <= 400))
    if (any(ok)) return(landmarks$breve[ok][which.min(d[ok])])
  rete$hex_id[i]
}, "")

# Nomi fissati a mano dove la regola dà un nome poco riconoscibile
# (stessi valori di NOMI_MANUALI nel DSS)
NOMI_MANUALI <- c(HEX_1453 = "Via Libertà / Via Paternò")
i_man <- match(names(NOMI_MANUALI), rete$hex_id)
nome_riferimento[i_man[!is.na(i_man)]] <- NOMI_MANUALI[!is.na(i_man)]

# ------------------------------------------------------------
# 2. TABELLA
# ------------------------------------------------------------

cand <- st_drop_geometry(hex_candidates)[match(rete$hex_id, hex_candidates$hex_id), ]

tab_nodi <- data.frame(
  nodo = rete$nodo_rete,
  riferimento = nome_riferimento,
  hex_id = rete$hex_id,
  rank_balanced = cand$rank_balanced,
  score_balanced = round(cand$score_balanced, 3),
  profilo = gsub("\\s+", "", cand$profilo_smv),
  stay = round(cand$mcda_stay, 2),
  move = round(cand$mcda_move, 2),
  visit = round(cand$mcda_visit, 2),
  access = round(cand$mcda_access, 2),
  h24_entro_500m = cand$n_supply_h24_500m,
  stringsAsFactors = FALSE
)

write.csv(tab_nodi, "outputs/tables/tab_6_nodi_rete_800.csv", row.names = FALSE, fileEncoding = "UTF-8")

cat("\n========================================\n")
cat("NODI DELLA RETE PROPOSTA (800 m)\n")
cat("========================================\n")
print(tab_nodi, row.names = FALSE)

# ------------------------------------------------------------
# 2B. TABELLA A.2: STABILITÀ DELLE PRIME 20 DEL BILANCIATO
# ------------------------------------------------------------
# Per le prime 20 microaree dello scenario Bilanciato:
# rank medio e rank peggiore nei quattro scenari e numero di
# scenari nei quali la microarea compare nella Top 20.

scenari <- c("balanced", "accommodation", "transit", "visitor")
cand_df <- st_drop_geometry(hex_candidates)
ranghi <- sapply(scenari, function(s) cand_df[[paste0("rank_", s)]])
top20 <- order(cand_df$rank_balanced)[1:20]

tab_a2 <- data.frame(
  rank_bilanciato = cand_df$rank_balanced[top20],
  hex_id = cand_df$hex_id[top20],
  rank_medio = rowMeans(ranghi[top20, , drop = FALSE]),
  rank_peggiore = apply(ranghi[top20, , drop = FALSE], 1, max),
  presenza_top20 = paste0(rowSums(ranghi[top20, , drop = FALSE] <= 20), "/4"),
  stringsAsFactors = FALSE
)

write.csv(tab_a2, "outputs/tables/tab_A2_stabilita_top20.csv", row.names = FALSE, fileEncoding = "UTF-8")

n_top20 <- rowSums(ranghi[top20, , drop = FALSE] <= 20)
cat("\nTop 20 Bilanciato: in tutti e 4 gli scenari", sum(n_top20 == 4),
    "· in almeno 3", sum(n_top20 >= 3), "\n")
print(tab_a2, row.names = FALSE)

# ------------------------------------------------------------
# 3. FIGURA: PROFILO DEI NODI SULLE QUATTRO DIMENSIONI
# ------------------------------------------------------------

etichette_nodi <- paste0(tab_nodi$nodo, "  ", tab_nodi$riferimento,
                         ifelse(tab_nodi$h24_entro_500m > 0, "  *", ""))

dati_fig <- rbind(
  data.frame(nodo = etichette_nodi, dimensione = "STAY", valore = tab_nodi$stay),
  data.frame(nodo = etichette_nodi, dimensione = "MOVE", valore = tab_nodi$move),
  data.frame(nodo = etichette_nodi, dimensione = "VISIT", valore = tab_nodi$visit),
  data.frame(nodo = etichette_nodi, dimensione = "ACCESS", valore = tab_nodi$access)
)
dati_fig$nodo <- factor(dati_fig$nodo, levels = rev(etichette_nodi))
dati_fig$dimensione <- factor(dati_fig$dimensione, levels = c("STAY", "MOVE", "VISIT", "ACCESS"))
dati_fig$etichetta <- formatC(dati_fig$valore, format = "f", digits = 2, decimal.mark = ",")

colori_dim <- c(STAY = COL_STAY, MOVE = COL_MOVE, VISIT = COL_VISIT, ACCESS = COL_ACCESS)

fig_profilo_nodi <- ggplot(dati_fig, aes(y = nodo)) +
  geom_col(aes(x = 1), fill = "#EEF1F4", width = 0.68) +
  geom_col(aes(x = valore, fill = dimensione), width = 0.68) +
  geom_text(aes(x = valore, label = etichetta), hjust = 1.12, size = 3,
            fontface = "bold", color = COL_TEXT) +
  facet_wrap(~ dimensione, nrow = 1) +
  scale_fill_manual(values = colori_dim, guide = "none") +
  scale_x_continuous(limits = c(0, 1), breaks = 0.5,
                     labels = "0,5", expand = c(0, 0)) +
  labs(
    title = "Profilo dei nodi della rete proposta",
    subtitle = "Percentile sulla città per ciascuna dimensione · scenario Bilanciato · distanza minima 800 m",
    x = NULL, y = NULL,
    caption = paste0(
      "* deposito automatico H24 già presente entro 500 m.\n",
      "Il nome indica il luogo noto più vicino alla microarea, non l'indirizzo del nodo. Elaborazione propria."
    )
  ) +
  tema_grafico_tesi +
  theme(
    strip.text = element_text(face = "bold", size = 11, color = COL_TEXT, hjust = 0),
    axis.text.y = element_text(size = 10, color = COL_TEXT, hjust = 0),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.spacing.x = grid::unit(14, "pt"),
    plot.title.position = "plot",
    plot.caption.position = "plot"
  )

salva_figura_tesi(fig_profilo_nodi, "outputs/figures/fig_16_profilo_nodi_rete.jpg",
                  width = FIG_WIDTH, height = FIG_HEIGHT_COMPACT)

cat("Figura salvata: outputs/figures/fig_16_profilo_nodi_rete.jpg\n")
