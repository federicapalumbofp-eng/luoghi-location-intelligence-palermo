# ============================================================
# PIPELINE FINALE - DIGITAL TWIN PALERMO
# 06 - INTEGRAZIONE DELLA POPOLAZIONE RESIDENTE
# ============================================================
#
# OBIETTIVO
# Trasferire le informazioni demografiche disponibili nelle
# sezioni censuarie ISTAT alla griglia esagonale di 300 m che
# costituisce la base spaziale comune del Digital Twin.
#
# Il risultato non rappresenta una nuova osservazione diretta
# della popolazione a livello di esagono.
#
# La popolazione osservata nelle sezioni censuarie viene invece
# stimata sugli esagoni mediante INTERPOLAZIONE AREALE:
# ciascun valore viene distribuito in proporzione alla superficie
# della sezione censuaria che ricade in ogni esagono.
#
#
# LOGICA DEL PROCEDIMENTO
#
# 1. Leggere la griglia esagonale costruita nello script 01.
#
# 2. Leggere le sezioni censuarie con i dati demografici.
#
# 3. Sovrapporre spazialmente sezioni ed esagoni.
#
# 4. Per ogni porzione di sovrapposizione calcolare:
#
#       quota_sezione =
#       area della sezione contenuta nell'esagono
#       -----------------------------------------
#       area totale della sezione
#
# 5. Applicare la stessa quota ai conteggi demografici.
#
#    ESEMPIO
#    Se una sezione contiene 1.000 residenti e il 30% della
#    sua superficie ricade in un determinato esagono:
#
#       residenti allocati = 1.000 × 0,30 = 300
#
# 6. Sommare, per ciascun esagono, i contributi provenienti
#    dalle diverse sezioni censuarie che lo intersecano.
#
# 7. Calcolare indicatori derivati:
#    - densità di popolazione;
#    - struttura per età;
#    - famiglie unipersonali;
#    - occupazione;
#    - istruzione;
#    - residenti stranieri.
#
#
# ASSUNZIONE METODOLOGICA
#
# L'interpolazione areale assume che la popolazione sia
# uniformemente distribuita all'interno di ciascuna sezione.
#
# Si tratta quindi di una stima territoriale e non della
# localizzazione puntuale delle persone o delle abitazioni.
#
# L'approccio consente di riportare dati originariamente
# disponibili su unità territoriali irregolari sulla griglia
# comune di 300 m utilizzata dal Digital Twin.
#
#
# INPUT
#
# data/processed/hex_grid_300m_palermo.rds
#
# data/processed/
# master_geo_census_2023_palermo.rds
#
#
# OUTPUT
#
# data/processed/hex_demografia_300m_palermo.rds
#
# data/processed/hex_demografia_300m_palermo.geojson
#
# outputs/figures/
# fig_6_popolazione_residente_hex_300m.jpg
#
# outputs/figures/
# fig_6_densita_residenti_hex_300m.jpg
#
#
# QUESTO SCRIPT NON:
#
# - utilizza flussi di pendolarismo;
# - stima la popolazione insistente;
# - stima direttamente i city users;
# - aggiunge reddito;
# - aggiunge ricettività;
# - costruisce STAY, MOVE, VISIT o ACCESS;
# - costruisce score o ranking;
# - seleziona microaree candidate.
#
# ============================================================


# ------------------------------------------------------------
# 0. CARTELLA DI LAVORO, PACCHETTI E STILE
# ------------------------------------------------------------

# Cartella di lavoro: la radice del progetto (aprire il file .Rproj in RStudio)

library(sf)
library(dplyr)
library(ggplot2)

# Stile grafico comune della tesi e della dashboard.
source("pipeline/00_stile_grafici.R")


# ------------------------------------------------------------
# 1. PARAMETRI SPAZIALI
# ------------------------------------------------------------

# EPSG:32633 = WGS84 / UTM zona 33N.
#
# L'interpolazione areale richiede il calcolo di superfici.
# È quindi necessario lavorare in un sistema di coordinate
# metrico e non direttamente in longitudine/latitudine.

CRS_METRICO <- 32633


# ------------------------------------------------------------
# 2. LETTURA DEGLI INPUT
# ------------------------------------------------------------

path_hex <-
  "data/processed/hex_grid_300m_palermo.rds"

path_sezioni <-
  paste0(
    "data/processed/",
    "master_geo_census_2023_palermo.rds"
  )


# Verifica dell'esistenza dei file.

if (!file.exists(path_hex)) {
  stop(
    "Griglia esagonale non trovata: ",
    path_hex
  )
}

if (!file.exists(path_sezioni)) {
  stop(
    "Dataset censuario non trovato: ",
    path_sezioni
  )
}


# Lettura.

hex <- readRDS(path_hex)

sezioni <- readRDS(path_sezioni)


# Entrambi gli oggetti devono contenere geometrie sf.

if (!inherits(hex, "sf")) {
  stop("La griglia esagonale non è un oggetto sf.")
}

if (!inherits(sezioni, "sf")) {
  stop("Il dataset censuario non è un oggetto sf.")
}


cat("\n--- INPUT SCRIPT 06 ---\n")
cat("Esagoni:", nrow(hex), "\n")
cat("Sezioni censuarie:", nrow(sezioni), "\n")


# ------------------------------------------------------------
# 3. CONTROLLO DELLA VARIABILE DI POPOLAZIONE
# ------------------------------------------------------------

# La variabile utilizzata per l'interpolazione areale è:
#
#   demo_popolazione_totale
#
# Verifichiamo:
# - il totale osservato;
# - l'eventuale presenza di valori mancanti;
# - la coerenza con la somma della popolazione maschile
#   e femminile.

cat("\n--- QC VARIABILE POPOLAZIONE ---\n")

cat(
  "Totale demo_popolazione_totale:",
  sum(
    sezioni$demo_popolazione_totale,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Missing demo_popolazione_totale:",
  sum(
    is.na(sezioni$demo_popolazione_totale)
  ),
  "\n"
)

cat(
  "Maschi + femmine = popolazione totale:",
  isTRUE(
    all.equal(
      sezioni$demo_popolazione_maschile +
        sezioni$demo_popolazione_femminile,
      sezioni$demo_popolazione_totale
    )
  ),
  "\n"
)


# ------------------------------------------------------------
# 4. CONTROLLO DELLE SEZIONI SENZA DATO DEMOGRAFICO
# ------------------------------------------------------------

# Le sezioni senza popolazione totale valorizzata non possono
# contribuire all'interpolazione.
#
# Le identifichiamo prima di costruire il layer demografico.

cat("\n--- QC SEZIONI SENZA POPOLAZIONE ---\n")

cat(
  "Sezioni totali:",
  nrow(sezioni),
  "\n"
)

cat(
  "Sezioni con popolazione valorizzata:",
  sum(
    !is.na(sezioni$demo_popolazione_totale)
  ),
  "\n"
)

cat(
  "Sezioni con popolazione NA:",
  sum(
    is.na(sezioni$demo_popolazione_totale)
  ),
  "\n"
)

cat(
  "NA con popolazione maschile valorizzata:",
  sum(
    is.na(sezioni$demo_popolazione_totale) &
      !is.na(sezioni$demo_popolazione_maschile)
  ),
  "\n"
)

cat(
  "NA con popolazione femminile valorizzata:",
  sum(
    is.na(sezioni$demo_popolazione_totale) &
      !is.na(sezioni$demo_popolazione_femminile)
  ),
  "\n"
)


# ------------------------------------------------------------
# 5. PREPARAZIONE DEL BLOCCO DEMOGRAFICO
# ------------------------------------------------------------

# Conserviamo le variabili demografiche utili all'analisi.
#
# Oltre alla popolazione totale manteniamo alcune caratteristiche
# della struttura residente che potranno essere utilizzate per
# descrivere il contesto territoriale degli esagoni.
#
# Le sezioni prive del valore di popolazione totale vengono
# escluse dall'interpolazione.

sezioni_pop <- sezioni %>%
  filter(
    !is.na(demo_popolazione_totale)
  ) %>%
  select(
    
    # Popolazione totale
    demo_popolazione_totale,
    
    # Struttura per età
    demo_popolazione_0_14,
    demo_popolazione_15_29,
    demo_popolazione_30_44,
    demo_popolazione_45_64,
    demo_popolazione_65_plus,
    demo_popolazione_15_64,
    
    # Famiglie
    fam_famiglie_totali,
    fam_famiglie_unipersonali,
    
    # Occupazione
    lav_occupati_15_64,
    
    # Istruzione
    edu_popolazione_9_plus,
    edu_titolo_terziario,
    
    # Popolazione straniera
    str_residenti_totali,
    
    geometry
  ) %>%
  st_make_valid() %>%
  st_transform(CRS_METRICO) %>%
  mutate(
    
    # Identificativo tecnico della sezione.
    sezione_id = row_number(),
    
    # Superficie complessiva della sezione.
    # Costituirà il denominatore per calcolare la quota
    # di superficie assegnata a ciascun esagono.
    area_sezione_m2 =
      as.numeric(
        st_area(geometry)
      )
  )


# Anche la griglia viene portata nel CRS metrico,
# se necessario.

hex <- st_transform(
  hex,
  CRS_METRICO
)


# ------------------------------------------------------------
# 6. INTERSEZIONE TRA SEZIONI ED ESAGONI
# ------------------------------------------------------------

# Per l'intersezione spaziale utilizziamo soltanto
# hex_id e geometria della griglia.

hex_base <- hex %>%
  select(
    hex_id,
    geometry
  )


# st_intersection() spezza le geometrie delle sezioni
# lungo i confini degli esagoni.
#
# Il risultato contiene una riga per ogni combinazione
# sezione-esagono che presenta una sovrapposizione spaziale.

intersezioni <- suppressWarnings(
  st_intersection(
    sezioni_pop,
    hex_base
  )
)


# ------------------------------------------------------------
# 7. CALCOLO DELLA QUOTA DI SUPERFICIE
# ------------------------------------------------------------

# Per ogni frammento calcoliamo:
#
#                    area intersezione
# quota_sezione = -------------------------
#                    area della sezione
#
# La quota indica quale parte della sezione censuaria ricade
# nel singolo esagono.
#
# Esempio:
#
# se il 25% della superficie di una sezione ricade
# nell'esagono HEX_0100, a quell'esagono viene attribuito
# il 25% dei conteggi demografici della sezione.

intersezioni <- intersezioni %>%
  mutate(
    
    area_intersezione_m2 =
      as.numeric(
        st_area(geometry)
      ),
    
    quota_sezione =
      area_intersezione_m2 /
      area_sezione_m2
  )


# ------------------------------------------------------------
# 8. ALLOCAZIONE DEI CONTEGGI DEMOGRAFICI
# ------------------------------------------------------------

# Tutti i conteggi vengono allocati utilizzando la stessa
# quota di superficie.
#
# Questa è l'ipotesi centrale dell'interpolazione areale:
# all'interno della singola sezione ogni caratteristica
# demografica viene considerata uniformemente distribuita.

intersezioni <- intersezioni %>%
  mutate(
    
    # Popolazione totale
    pop_tot_alloc =
      demo_popolazione_totale *
      quota_sezione,
    
    # Fasce di età
    pop_0_14_alloc =
      demo_popolazione_0_14 *
      quota_sezione,
    
    pop_15_29_alloc =
      demo_popolazione_15_29 *
      quota_sezione,
    
    pop_30_44_alloc =
      demo_popolazione_30_44 *
      quota_sezione,
    
    pop_45_64_alloc =
      demo_popolazione_45_64 *
      quota_sezione,
    
    pop_65_plus_alloc =
      demo_popolazione_65_plus *
      quota_sezione,
    
    pop_15_64_alloc =
      demo_popolazione_15_64 *
      quota_sezione,
    
    # Famiglie
    famiglie_alloc =
      fam_famiglie_totali *
      quota_sezione,
    
    famiglie_unip_alloc =
      fam_famiglie_unipersonali *
      quota_sezione,
    
    # Occupazione
    occupati_15_64_alloc =
      lav_occupati_15_64 *
      quota_sezione,
    
    # Istruzione
    pop_9_plus_alloc =
      edu_popolazione_9_plus *
      quota_sezione,
    
    titolo_terziario_alloc =
      edu_titolo_terziario *
      quota_sezione,
    
    # Residenti stranieri
    stranieri_alloc =
      str_residenti_totali *
      quota_sezione
  )


# ------------------------------------------------------------
# 9. QC DELL'INTERPOLAZIONE AREALE
# ------------------------------------------------------------

# Un controllo importante consiste nel confrontare:
#
# - il totale originale delle sezioni;
# - il totale ricostruito dopo l'allocazione.
#
# Se la copertura territoriale è completa, i valori dovrebbero
# risultare uguali o molto vicini, salvo minime differenze
# numeriche dovute alle operazioni geometriche.

qc_totali <- data.frame(
  
  variabile = c(
    "Popolazione totale",
    "0-14",
    "15-29",
    "30-44",
    "45-64",
    "65+",
    "15-64",
    "Famiglie",
    "Famiglie unipersonali",
    "Occupati 15-64",
    "Popolazione 9+",
    "Titolo terziario",
    "Stranieri"
  ),
  
  originale = c(
    sum(
      sezioni_pop$demo_popolazione_totale,
      na.rm = TRUE
    ),
    sum(
      sezioni_pop$demo_popolazione_0_14,
      na.rm = TRUE
    ),
    sum(
      sezioni_pop$demo_popolazione_15_29,
      na.rm = TRUE
    ),
    sum(
      sezioni_pop$demo_popolazione_30_44,
      na.rm = TRUE
    ),
    sum(
      sezioni_pop$demo_popolazione_45_64,
      na.rm = TRUE
    ),
    sum(
      sezioni_pop$demo_popolazione_65_plus,
      na.rm = TRUE
    ),
    sum(
      sezioni_pop$demo_popolazione_15_64,
      na.rm = TRUE
    ),
    sum(
      sezioni_pop$fam_famiglie_totali,
      na.rm = TRUE
    ),
    sum(
      sezioni_pop$fam_famiglie_unipersonali,
      na.rm = TRUE
    ),
    sum(
      sezioni_pop$lav_occupati_15_64,
      na.rm = TRUE
    ),
    sum(
      sezioni_pop$edu_popolazione_9_plus,
      na.rm = TRUE
    ),
    sum(
      sezioni_pop$edu_titolo_terziario,
      na.rm = TRUE
    ),
    sum(
      sezioni_pop$str_residenti_totali,
      na.rm = TRUE
    )
  ),
  
  allocato = c(
    sum(
      intersezioni$pop_tot_alloc,
      na.rm = TRUE
    ),
    sum(
      intersezioni$pop_0_14_alloc,
      na.rm = TRUE
    ),
    sum(
      intersezioni$pop_15_29_alloc,
      na.rm = TRUE
    ),
    sum(
      intersezioni$pop_30_44_alloc,
      na.rm = TRUE
    ),
    sum(
      intersezioni$pop_45_64_alloc,
      na.rm = TRUE
    ),
    sum(
      intersezioni$pop_65_plus_alloc,
      na.rm = TRUE
    ),
    sum(
      intersezioni$pop_15_64_alloc,
      na.rm = TRUE
    ),
    sum(
      intersezioni$famiglie_alloc,
      na.rm = TRUE
    ),
    sum(
      intersezioni$famiglie_unip_alloc,
      na.rm = TRUE
    ),
    sum(
      intersezioni$occupati_15_64_alloc,
      na.rm = TRUE
    ),
    sum(
      intersezioni$pop_9_plus_alloc,
      na.rm = TRUE
    ),
    sum(
      intersezioni$titolo_terziario_alloc,
      na.rm = TRUE
    ),
    sum(
      intersezioni$stranieri_alloc,
      na.rm = TRUE
    )
  )
)

qc_totali <- qc_totali %>%
  mutate(
    differenza =
      allocato - originale,
    
    differenza_percentuale =
      ifelse(
        originale != 0,
        100 * differenza / originale,
        NA_real_
      )
  )

cat("\n--- QC ALLOCAZIONE DEMOGRAFICA ---\n")

print(qc_totali)


# ------------------------------------------------------------
# 10. AGGREGAZIONE PER ESAGONO
# ------------------------------------------------------------

# Una stessa cella può ricevere popolazione da più sezioni
# censuarie.
#
# Dopo l'intersezione sommiamo quindi tutti i contributi
# appartenenti allo stesso hex_id.

demo_hex <- intersezioni %>%
  st_drop_geometry() %>%
  group_by(hex_id) %>%
  summarise(
    
    popolazione_residente =
      sum(
        pop_tot_alloc,
        na.rm = TRUE
      ),
    
    popolazione_0_14 =
      sum(
        pop_0_14_alloc,
        na.rm = TRUE
      ),
    
    popolazione_15_29 =
      sum(
        pop_15_29_alloc,
        na.rm = TRUE
      ),
    
    popolazione_30_44 =
      sum(
        pop_30_44_alloc,
        na.rm = TRUE
      ),
    
    popolazione_45_64 =
      sum(
        pop_45_64_alloc,
        na.rm = TRUE
      ),
    
    popolazione_65_plus =
      sum(
        pop_65_plus_alloc,
        na.rm = TRUE
      ),
    
    popolazione_15_64 =
      sum(
        pop_15_64_alloc,
        na.rm = TRUE
      ),
    
    famiglie_totali =
      sum(
        famiglie_alloc,
        na.rm = TRUE
      ),
    
    famiglie_unipersonali =
      sum(
        famiglie_unip_alloc,
        na.rm = TRUE
      ),
    
    occupati_15_64 =
      sum(
        occupati_15_64_alloc,
        na.rm = TRUE
      ),
    
    popolazione_9_plus =
      sum(
        pop_9_plus_alloc,
        na.rm = TRUE
      ),
    
    titolo_terziario =
      sum(
        titolo_terziario_alloc,
        na.rm = TRUE
      ),
    
    residenti_stranieri =
      sum(
        stranieri_alloc,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )


# ------------------------------------------------------------
# 11. JOIN CON LA GRIGLIA TERRITORIALE
# ------------------------------------------------------------

# Riportiamo le informazioni demografiche sulla griglia
# originale tramite hex_id.
#
# La geometria rimane quindi quella costruita nello script 01.

hex_demo <- hex %>%
  left_join(
    demo_hex,
    by = "hex_id"
  )


# ------------------------------------------------------------
# 12. COSTRUZIONE DEGLI INDICATORI DERIVATI
# ------------------------------------------------------------

# Oltre ai conteggi stimati costruiamo alcuni indicatori
# relativi, più adatti al confronto tra aree.
#
# DENSITÀ
# Residenti stimati per km² di superficie effettiva
# dell'esagono.
#
# QUOTE
# Peso dei diversi gruppi sul rispettivo denominatore.

hex_demo <- hex_demo %>%
  mutate(
    
    # Densità demografica
    densita_residenti_km2 =
      popolazione_residente /
      hex_area_km2,
    
    # Struttura per età
    quota_0_14 =
      popolazione_0_14 /
      popolazione_residente,
    
    quota_15_29 =
      popolazione_15_29 /
      popolazione_residente,
    
    quota_30_44 =
      popolazione_30_44 /
      popolazione_residente,
    
    quota_45_64 =
      popolazione_45_64 /
      popolazione_residente,
    
    quota_65_plus =
      popolazione_65_plus /
      popolazione_residente,
    
    # Famiglie
    quota_famiglie_unipersonali =
      famiglie_unipersonali /
      famiglie_totali,
    
    # Occupazione
    quota_occupati_15_64 =
      occupati_15_64 /
      popolazione_15_64,
    
    # Istruzione
    quota_titolo_terziario =
      titolo_terziario /
      popolazione_9_plus,
    
    # Popolazione straniera
    quota_stranieri =
      residenti_stranieri /
      popolazione_residente
  )


# ------------------------------------------------------------
# 13. PULIZIA DEGLI INDICATORI DERIVATI
# ------------------------------------------------------------

# Quando il denominatore è zero, una divisione può produrre
# Inf, -Inf o NaN.
#
# Questi valori non rappresentano una quota interpretabile
# e vengono quindi convertiti in NA.
#
# Non vengono modificati i conteggi originali o allocati.

variabili_quota <- c(
  "quota_0_14",
  "quota_15_29",
  "quota_30_44",
  "quota_45_64",
  "quota_65_plus",
  "quota_famiglie_unipersonali",
  "quota_occupati_15_64",
  "quota_titolo_terziario",
  "quota_stranieri"
)

hex_demo <- hex_demo %>%
  mutate(
    across(
      all_of(variabili_quota),
      ~ ifelse(
        is.finite(.x),
        .x,
        NA_real_
      )
    ),
    
    densita_residenti_km2 =
      ifelse(
        is.finite(densita_residenti_km2),
        densita_residenti_km2,
        NA_real_
      )
  )


# ------------------------------------------------------------
# 14. QC DEL LAYER DEMOGRAFICO
# ------------------------------------------------------------

cat("\n--- QC LAYER DEMOGRAFICO ---\n")

cat(
  "Esagoni:",
  nrow(hex_demo),
  "\n"
)

cat(
  "hex_id univoci:",
  n_distinct(hex_demo$hex_id) ==
    nrow(hex_demo),
  "\n"
)

cat(
  "Popolazione totale allocata:",
  round(
    sum(
      hex_demo$popolazione_residente,
      na.rm = TRUE
    ),
    2
  ),
  "\n"
)

cat(
  "Esagoni senza dato demografico:",
  sum(
    is.na(
      hex_demo$popolazione_residente
    )
  ),
  "\n"
)

cat(
  "Densità mancanti:",
  sum(
    is.na(
      hex_demo$densita_residenti_km2
    )
  ),
  "\n"
)

cat(
  "Geometrie valide:",
  all(
    st_is_valid(hex_demo)
  ),
  "\n"
)

cat(
  "CRS:",
  st_crs(hex_demo)$epsg,
  "\n"
)


# Controlli bloccanti.

stopifnot(
  nrow(hex_demo) == nrow(hex),
  n_distinct(hex_demo$hex_id) ==
    nrow(hex_demo),
  all(st_is_valid(hex_demo)),
  st_crs(hex_demo)$epsg == CRS_METRICO
)


# ------------------------------------------------------------
# 15. QC DELLA DENSITÀ E DELLE CELLE DI BORDO
# ------------------------------------------------------------

# Gli esagoni ritagliati lungo il confine hanno superficie
# inferiore rispetto alle celle integre.
#
# Poiché la densità utilizza la superficie effettiva
# dell'esagono come denominatore, controlliamo separatamente
# le celle di bordo per individuare eventuali valori estremi.

cat("\n--- DENSITÀ DI POPOLAZIONE ---\n")

print(
  summary(
    hex_demo$densita_residenti_km2
  )
)


top_densita <- hex_demo %>%
  filter(
    !is.na(densita_residenti_km2)
  ) %>%
  arrange(
    desc(densita_residenti_km2)
  ) %>%
  select(
    hex_id,
    popolazione_residente,
    densita_residenti_km2,
    hex_area_m2,
    quota_area_cella,
    cella_bordo
  ) %>%
  slice_head(n = 15)


cat("\n--- 15 ESAGONI A MAGGIORE DENSITÀ ---\n")

print(
  st_drop_geometry(top_densita)
)


cat(
  "\n--- DENSITÀ: CELLE INTEGRE VS CELLE DI BORDO ---\n"
)

hex_demo %>%
  st_drop_geometry() %>%
  group_by(cella_bordo) %>%
  summarise(
    n = n(),
    
    densita_mediana =
      median(
        densita_residenti_km2,
        na.rm = TRUE
      ),
    
    densita_max =
      max(
        densita_residenti_km2,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  print()


# ------------------------------------------------------------
# 16. SALVATAGGIO DEL LAYER DEMOGRAFICO
# ------------------------------------------------------------

# Manteniamo esattamente gli stessi nomi degli output
# intermedi utilizzati dalla pipeline originale.

saveRDS(
  hex_demo,
  "data/processed/hex_demografia_300m_palermo.rds"
)

st_write(
  hex_demo,
  "data/processed/hex_demografia_300m_palermo.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)


# ------------------------------------------------------------
# 17. PREPARAZIONE DELLA FIGURA DEMOGRAFICA
# ------------------------------------------------------------

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

library(patchwork)
library(scales)


# ------------------------------------------------------------
# CONTORNO COMUNALE
# ------------------------------------------------------------

contorno_palermo <-
  hex_demo %>%
  summarise(
    geometry = sf::st_union(geometry)
  )


# ------------------------------------------------------------
# VARIABILI GRAFICHE
# ------------------------------------------------------------

# Gli esagoni senza dato o con densità nulla restano
# rappresentati dalla griglia territoriale neutra.

hex_demo_plot <-
  hex_demo %>%
  mutate(
    densita_plot =
      if_else(
        !is.na(densita_residenti_km2) &
          densita_residenti_km2 > 0,
        densita_residenti_km2,
        NA_real_
      )
  )


# ------------------------------------------------------------
# KPI
# ------------------------------------------------------------

kpi_popolazione_totale <-
  sum(
    hex_demo$popolazione_residente,
    na.rm = TRUE
  )

kpi_esagoni_popolati <-
  sum(
    !is.na(hex_demo$popolazione_residente) &
      hex_demo$popolazione_residente > 0
  )

kpi_densita_mediana <-
  median(
    hex_demo$densita_residenti_km2[
      !is.na(hex_demo$densita_residenti_km2) &
        hex_demo$densita_residenti_km2 > 0
    ],
    na.rm = TRUE
  )

kpi_densita_massima <-
  max(
    hex_demo$densita_residenti_km2,
    na.rm = TRUE
  )


# ------------------------------------------------------------
# FUNZIONE DI FORMATTAZIONE KPI
# ------------------------------------------------------------

formatta_intero <- function(x) {
  scales::number(
    x,
    accuracy = 1,
    big.mark = ".",
    decimal.mark = ","
  )
}


# ------------------------------------------------------------
# 18. MAPPA TECNICA - POPOLAZIONE RESIDENTE
# ------------------------------------------------------------

# Questa figura viene mantenuta come output tecnico della
# pipeline, ma non costituisce la figura principale della tesi.

mappa_popolazione <-
  ggplot() +
  
  geom_sf(
    data = hex_demo,
    fill = "#FCFCFD",
    color = "#C7CDD2",
    linewidth = 0.16
  ) +
  
  geom_sf(
    data = hex_demo %>%
      mutate(
        popolazione_plot =
          if_else(
            !is.na(popolazione_residente) &
              popolazione_residente > 0,
            popolazione_residente,
            NA_real_
          )
      ),
    aes(
      fill = popolazione_plot
    ),
    color = "#FFFFFF",
    linewidth = 0.05
  ) +
  
  scale_fill_gradientn(
    colours = c(
      "#F6F7F9",
      "#DDE3EA",
      "#B4C0CD",
      "#8496AA",
      "#56697F",
      "#2E3D50"
    ),
    trans = "sqrt",
    labels = scales::label_number(
      accuracy = 1,
      big.mark = ".",
      decimal.mark = ","
    ),
    na.value = NA,
    name = "Residenti\nstimati"
  ) +
  
  geom_sf(
    data = contorno_palermo,
    fill = NA,
    color = "#34414A",
    linewidth = 0.32
  ) +
  
  coord_sf(
    datum = NA,
    expand = FALSE
  ) +
  
  labs(
    title =
      "Distribuzione della popolazione residente",
    
    subtitle =
      "Residenti stimati mediante interpolazione areale"
  ) +
  
  tema_mappa_tesi


path_fig_pop <-
  paste0(
    "outputs/figures/",
    "fig_6_popolazione_residente_hex_300m.jpg"
  )


ggsave(
  filename = path_fig_pop,
  plot = mappa_popolazione,
  device = "jpeg",
  width = FIG_WIDTH,
  height = FIG_HEIGHT,
  units = "in",
  dpi = FIG_DPI,
  bg = COL_BACKGROUND
)


# ------------------------------------------------------------
# 19. FIGURA PRINCIPALE - DENSITÀ DELLA POPOLAZIONE RESIDENTE
# ------------------------------------------------------------


# ------------------------------------------------------------
# 19.1 MAPPA
# ------------------------------------------------------------

fig_mappa_densita <-
  ggplot() +
  
  # Griglia territoriale neutra
  geom_sf(
    data = hex_demo,
    fill = "#FCFCFD",
    color = "#C7CDD2",
    linewidth = 0.16
  ) +
  
  # Densità residente
  geom_sf(
    data = hex_demo_plot,
    aes(
      fill = densita_plot
    ),
    color = "#C7CDD2",
    linewidth = 0.10
  ) +
# ----------------------------------------------------------
# PALETTE DENSITÀ RESIDENTE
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
    "Residenti\nper km²"
) +
  
  # Confine comunale
  geom_sf(
    data = contorno_palermo,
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
# 19.2 PANNELLO KPI
# ------------------------------------------------------------

fig_kpi_densita <-
  ggplot() +
  
  annotate(
    "text",
    x = 0,
    y = 0.92,
    label = formatta_intero(
      kpi_popolazione_totale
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
    label = "residenti complessivi",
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
  
  
  # Esagoni popolati
  
  annotate(
    "text",
    x = 0,
    y = 0.69,
    label = formatta_intero(
      kpi_esagoni_popolati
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
    label = "esagoni popolati",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 1,
    y = 0.56,
    yend = 0.56,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # Densità mediana
  
  annotate(
    "text",
    x = 0,
    y = 0.46,
    label = formatta_intero(
      kpi_densita_mediana
    ),
    hjust = 0,
    size = 9,
    fontface = "bold",
    color = "#17212B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.405,
    label = "densità mediana",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.355,
    label = "negli esagoni popolati",
    hjust = 0,
    size = 3.8,
    color = "#66727C"
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 1,
    y = 0.28,
    yend = 0.28,
    linewidth = 0.35,
    color = "#D9DEE2"
  ) +
  
  
  # Densità massima
  
  annotate(
    "text",
    x = 0,
    y = 0.18,
    label = formatta_intero(
      kpi_densita_massima
    ),
    hjust = 0,
    size = 9,
    fontface = "bold",
    color = "#17212B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.125,
    label = "densità massima",
    hjust = 0,
    size = 4.5,
    color = "#53606B"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.075,
    label = "residenti per km²",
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
  
  theme_void() +
  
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
# 19.3 COMPOSIZIONE PATCHWORK
# ------------------------------------------------------------

fig_densita_finale <-
  fig_mappa_densita +
  fig_kpi_densita +
  
  plot_layout(
    widths = c(
      3.15,
      1
    )
  ) +
  
  plot_annotation(
    
    title =
      "Densità della popolazione residente",
    
    subtitle =
      paste0(
        "Residenti stimati per km² mediante ",
        "interpolazione areale"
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
# 19.4 ESPORTAZIONE
# ------------------------------------------------------------

path_fig_densita <-
  paste0(
    "outputs/figures/",
    "fig_07_densita_residenti_hex_300m.jpg"
  )


ggsave(
  filename = path_fig_densita,
  plot = fig_densita_finale,
  device = "jpeg",
  width = 10,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "#FFFFFF"
)


# ------------------------------------------------------------
# 20. CONTROLLO FINALE DEGLI OUTPUT
# ------------------------------------------------------------

cat("\n--- OUTPUT SCRIPT 06 ---\n")

cat(
  "RDS creato:",
  file.exists(
    "data/processed/hex_demografia_300m_palermo.rds"
  ),
  "\n"
)

cat(
  "GeoJSON creato:",
  file.exists(
    "data/processed/hex_demografia_300m_palermo.geojson"
  ),
  "\n"
)

cat(
  "Mappa tecnica popolazione creata:",
  file.exists(path_fig_pop),
  "\n"
)

cat(
  "Figura densità creata:",
  file.exists(path_fig_densita),
  "\n"
)

cat(
  "Esagoni finali:",
  nrow(hex_demo),
  "\n"
)

cat(
  "Popolazione allocata:",
  round(
    sum(
      hex_demo$popolazione_residente,
      na.rm = TRUE
    ),
    2
  ),
  "\n"
)

cat("\nSCRIPT 06 COMPLETATO.\n")
