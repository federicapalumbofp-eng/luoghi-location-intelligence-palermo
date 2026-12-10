# ============================================================
# PIPELINE FINALE - DIGITAL TWIN PALERMO
# 02 - INTEGRAZIONE DELLA RICETTIVITÀ
# ============================================================
#
# OBIETTIVO
# Integrare nella griglia esagonale di 300 m l'offerta
# ricettiva presente nel Comune di Palermo.
#
# Lo script costruisce due livelli informativi distinti:
#
# 1. RICETTIVITÀ COMPLESSIVA
#    descrive la distribuzione territoriale dell'intera
#    capacità ricettiva disponibile;
#
# 2. RICETTIVITÀ AUTONOMA
#    identifica la componente maggiormente coerente con
#    l'ipotesi di "accommodation gap" rilevante per il servizio
#    Smart Locker.
#
#
# PERCHÉ DISTINGUERE LA RICETTIVITÀ AUTONOMA?
#
# La presenza di posti letto non implica automaticamente lo
# stesso bisogno potenziale di deposito esterno dei bagagli.
#
# In strutture alberghiere tradizionali possono essere presenti
# reception o altri servizi di custodia.
#
# Negli affitti brevi e nelle case/appartamenti per vacanze,
# invece, l'ospitalità è maggiormente autonoma e può essere
# più plausibile una discontinuità tra:
#
# - orario di arrivo e check-in;
# - check-out e orario di partenza;
# - disponibilità dell'alloggio e tempo trascorso in città.
#
# Per questa ragione la ricettività autonoma viene utilizzata
# come proxy territoriale dell'accommodation gap.
#
# ATTENZIONE:
# il dato non misura direttamente la domanda di Smart Locker.
# Identifica una condizione territoriale associata a una
# possibile occasione d'uso del servizio.
#
#
# LOGICA DEL PROCEDIMENTO
#
# 1. Importare l'anagrafica delle strutture ricettive.
#
# 2. Verificare copertura delle coordinate e capacità
#    ricettiva disponibile.
#
# 3. Trasformare le strutture geocodificate in punti sf.
#
# 4. Assegnare ogni struttura all'esagono in cui ricade.
#
# 5. Calcolare per ciascun esagono:
#    - numero di strutture;
#    - posti letto;
#    - camere.
#
# 6. Classificare le strutture in tre gruppi funzionali:
#    - autonoma;
#    - alberghiera;
#    - servizi_variabili.
#
# 7. Calcolare la capacità ricettiva per tipologia.
#
# 8. Per la ricettività autonoma calcolare i posti letto
#    raggiungibili entro 500 m dal punto rappresentativo
#    di ciascun esagono.
#
# 9. Ripetere il calcolo a 300 m e 800 m come analisi
#    di sensibilità della scelta del catchment.
#
#
# SCELTA DEL CATCHMENT
#
# Il valore principale utilizzato nella successiva costruzione
# della dimensione STAY è:
#
#     posti_letto_autonoma_500m
#
# Il catchment di 500 m rappresenta quindi la specificazione
# principale.
#
# Le distanze di 300 m e 800 m NON costituiscono scenari
# alternativi del modello finale: vengono mantenute come
# controllo di sensibilità.
#
#
# INPUT
#
# data/processed/hex_grid_300m_palermo.rds
#
# data/processed/strutture_geocodificate.csv
#
#
# OUTPUT DATI
#
# data/processed/hex_accommodation_300m_palermo.rds
#
# data/processed/hex_accommodation_300m_palermo.geojson
#
#
# OUTPUT FIGURE
#
# outputs/figures/
# fig_6_capacita_ricettiva_per_esagono_palermo.jpg
#
# outputs/figures/
# fig_6_ricettivita_autonoma_per_esagono_palermo.jpg
#
# outputs/figures/
# fig_6_accommodation_gap_500m_palermo.jpg
#
#
# QUESTO SCRIPT NON:
#
# - osserva direttamente la domanda di Smart Locker;
# - costruisce ancora lo score STAY;
# - applica soglie percentile;
# - costruisce ranking;
# - seleziona esagoni candidati;
# - utilizza competitor;
# - utilizza MOVE, VISIT o ACCESS.
#
# Costruisce esclusivamente il layer ricettivo che alimenterà
# successivamente la dimensione STAY.
#
# ============================================================


# ------------------------------------------------------------
# 0. CARTELLA DI LAVORO, PACCHETTI E STILE
# ------------------------------------------------------------

# Cartella di lavoro: la radice del progetto (aprire il file .Rproj in RStudio)

library(readr)
library(dplyr)
library(tidyr)
library(sf)
library(ggplot2)
library(scales)
library(patchwork)

source("pipeline/00_stile_grafici.R")


# ------------------------------------------------------------
# 1. PARAMETRI
# ------------------------------------------------------------

CRS_GEO <- 4326
CRS_METRICO <- 32633

# Catchment principale.
CATCHMENT_MAIN <- 500

# Catchment utilizzati esclusivamente per sensitivity analysis.
CATCHMENT_LOW <- 300
CATCHMENT_HIGH <- 800


# ------------------------------------------------------------
# 2. LETTURA DEGLI INPUT
# ------------------------------------------------------------

path_hex <-
  "data/processed/hex_grid_300m_palermo.rds"

path_ricettivo <-
  "data/processed/strutture_geocodificate.csv"


if (!file.exists(path_hex)) {
  stop(
    "Griglia esagonale non trovata: ",
    path_hex
  )
}

if (!file.exists(path_ricettivo)) {
  stop(
    "Dataset ricettivo non trovato: ",
    path_ricettivo
  )
}


hex_grid <- readRDS(path_hex)

ricettivo <- read_csv(
  path_ricettivo,
  show_col_types = FALSE
)


if (!inherits(hex_grid, "sf")) {
  stop("La griglia esagonale non è un oggetto sf.")
}


# La griglia deve essere nel CRS metrico comune.

hex_grid <- st_transform(
  hex_grid,
  CRS_METRICO
)


cat("\n--- INPUT SCRIPT 02 ---\n")

cat(
  "Esagoni:",
  nrow(hex_grid),
  "\n"
)

cat(
  "Strutture ricettive:",
  nrow(ricettivo),
  "\n"
)


# ------------------------------------------------------------
# 3. AUDIT DELLA BASE RICETTIVA
# ------------------------------------------------------------

# Prima della territorializzazione controlliamo:
#
# - quante strutture sono presenti;
# - quante dispongono di coordinate;
# - quanti posti letto e camere sono disponibili;
# - quante osservazioni conservano un flag di revisione
#   della geocodifica.
#
# Le strutture senza coordinate rimangono nel dato sorgente
# ma non possono essere utilizzate nelle elaborazioni spaziali.

audit_ricettivo <- ricettivo %>%
  summarise(
    
    strutture_totali = n(),
    
    strutture_geocodificate =
      sum(
        !is.na(lat) &
          !is.na(lon)
      ),
    
    strutture_senza_coordinate =
      sum(
        is.na(lat) |
          is.na(lon)
      ),
    
    pct_geocodificate =
      100 *
      strutture_geocodificate /
      strutture_totali,
    
    posti_letto_totali =
      sum(
        `Posti Letto`,
        na.rm = TRUE
      ),
    
    posti_letto_geocodificati =
      sum(
        `Posti Letto`[
          !is.na(lat) &
            !is.na(lon)
        ],
        na.rm = TRUE
      ),
    
    camere_totali =
      sum(
        `Totale Camere`,
        na.rm = TRUE
      ),
    
    record_da_revisionare =
      sum(
        necessita_revisione %in% TRUE,
        na.rm = TRUE
      )
  )


cat("\n--- AUDIT BASE RICETTIVA ---\n")

print(audit_ricettivo)


# ------------------------------------------------------------
# 4. QC DELLA GEOREFERENZIAZIONE
# ------------------------------------------------------------

# Il flag necessita_revisione viene mantenuto come informazione
# di qualità del dato.
#
# Non eliminiamo automaticamente questi record:
# il flag segnala infatti la qualità del processo di geocoding
# e viene conservato separatamente nel layer territoriale.

qc_geocoding <- ricettivo %>%
  filter(
    !is.na(lat),
    !is.na(lon)
  ) %>%
  group_by(
    necessita_revisione
  ) %>%
  summarise(
    
    n_strutture = n(),
    
    posti_letto =
      sum(
        `Posti Letto`,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  mutate(
    
    pct_strutture =
      100 *
      n_strutture /
      sum(n_strutture),
    
    pct_posti_letto =
      100 *
      posti_letto /
      sum(posti_letto)
  )


cat("\n--- QC GEOREFERENZIAZIONE ---\n")

print(qc_geocoding)

# ------------------------------------------------------------
# 5. COSTRUZIONE DEL LAYER PUNTUALE
# ------------------------------------------------------------

# Per le elaborazioni spaziali utilizziamo esclusivamente
# le strutture dotate di coordinate.
#
# Le coordinate originarie sono espresse in WGS84
# (EPSG:4326) e vengono trasformate in UTM 33N
# (EPSG:32633) per lavorare in metri.

ricettivo_sf <- ricettivo %>%
  filter(
    !is.na(lat),
    !is.na(lon)
  ) %>%
  st_as_sf(
    coords = c("lon", "lat"),
    crs = CRS_GEO,
    remove = FALSE
  ) %>%
  st_transform(
    CRS_METRICO
  )


cat("\n--- QC LAYER RICETTIVO ---\n")

cat(
  "Strutture geocodificate:",
  nrow(ricettivo_sf),
  "\n"
)

cat(
  "Geometrie vuote:",
  sum(
    st_is_empty(ricettivo_sf)
  ),
  "\n"
)

cat(
  "Geometrie valide:",
  all(
    st_is_valid(ricettivo_sf)
  ),
  "\n"
)

cat(
  "CRS:",
  st_crs(ricettivo_sf)$epsg,
  "\n"
)


# ------------------------------------------------------------
# 6. ASSEGNAZIONE DELLE STRUTTURE AGLI ESAGONI
# ------------------------------------------------------------

# Ogni struttura viene associata all'esagono entro il quale
# ricade il relativo punto geografico.
#
# Questa prima misura descrive la capacità ricettiva
# DIRETTAMENTE PRESENTE nell'esagono.

ricettivo_hex_join <- st_join(
  ricettivo_sf,
  hex_grid %>%
    select(hex_id),
  join = st_within,
  left = TRUE
)


cat("\n--- ASSEGNAZIONE AGLI ESAGONI ---\n")

cat(
  "Strutture assegnate:",
  sum(
    !is.na(
      ricettivo_hex_join$hex_id
    )
  ),
  "\n"
)

cat(
  "Strutture non assegnate:",
  sum(
    is.na(
      ricettivo_hex_join$hex_id
    )
  ),
  "\n"
)

cat(
  "Posti letto assegnati:",
  sum(
    ricettivo_hex_join$`Posti Letto`[
      !is.na(
        ricettivo_hex_join$hex_id
      )
    ],
    na.rm = TRUE
  ),
  "\n"
)


# ------------------------------------------------------------
# 7. RICETTIVITÀ COMPLESSIVA PER ESAGONO
# ------------------------------------------------------------

# Per ciascun esagono calcoliamo:
#
# - numero di strutture;
# - posti letto;
# - camere.
#
# Conserviamo inoltre due indicatori relativi ai record
# che presentano il flag di revisione della geocodifica.

ricettivo_hex <- ricettivo_hex_join %>%
  st_drop_geometry() %>%
  filter(
    !is.na(hex_id)
  ) %>%
  group_by(hex_id) %>%
  summarise(
    
    n_strutture_ricettive =
      n(),
    
    posti_letto =
      sum(
        `Posti Letto`,
        na.rm = TRUE
      ),
    
    camere =
      sum(
        `Totale Camere`,
        na.rm = TRUE
      ),
    
    n_strutture_qc_revisione =
      sum(
        necessita_revisione %in% TRUE,
        na.rm = TRUE
      ),
    
    posti_letto_qc_revisione =
      sum(
        if_else(
          necessita_revisione %in% TRUE,
          `Posti Letto`,
          0
        ),
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )


# Riportiamo le misure sulla griglia completa.
#
# Gli esagoni senza strutture ricevono valore 0:
# in questo caso l'assenza di strutture è informazione,
# non un dato mancante.

hex_accommodation <- hex_grid %>%
  left_join(
    ricettivo_hex,
    by = "hex_id"
  ) %>%
  mutate(
    
    n_strutture_ricettive =
      coalesce(
        n_strutture_ricettive,
        0L
      ),
    
    posti_letto =
      coalesce(
        posti_letto,
        0
      ),
    
    camere =
      coalesce(
        camere,
        0
      ),
    
    n_strutture_qc_revisione =
      coalesce(
        n_strutture_qc_revisione,
        0L
      ),
    
    posti_letto_qc_revisione =
      coalesce(
        posti_letto_qc_revisione,
        0
      )
  )


# ------------------------------------------------------------
# 8. QC DELLA RICETTIVITÀ COMPLESSIVA
# ------------------------------------------------------------

qc_accommodation <- hex_accommodation %>%
  st_drop_geometry() %>%
  summarise(
    
    n_hex = n(),
    
    hex_con_strutture =
      sum(
        n_strutture_ricettive > 0
      ),
    
    hex_senza_strutture =
      sum(
        n_strutture_ricettive == 0
      ),
    
    strutture_totali =
      sum(
        n_strutture_ricettive
      ),
    
    posti_letto_totali =
      sum(
        posti_letto
      ),
    
    camere_totali =
      sum(
        camere
      ),
    
    max_strutture_hex =
      max(
        n_strutture_ricettive
      ),
    
    max_posti_letto_hex =
      max(
        posti_letto
      )
  )


cat("\n--- QC RICETTIVITÀ COMPLESSIVA ---\n")

print(qc_accommodation)

# ------------------------------------------------------------
# 9. TASSONOMIA FUNZIONALE DELLA RICETTIVITÀ
# ------------------------------------------------------------

# Per il problema decisionale non tutte le strutture
# ricettive vengono considerate equivalenti.
#
# Costruiamo quindi una tassonomia funzionale in tre gruppi.
#
#
# AUTONOMA
#
# - Affitti Brevi
# - Case e Appartamenti per Vacanze
#
# È la componente utilizzata come proxy principale
# dell'accommodation gap.
#
#
# ALBERGHIERA
#
# - Hotel
# - Residenze Turistico Alberghiere
# - Albergo Diffuso
# - Condhotel
#
# Queste strutture possono offrire servizi di reception
# o custodia e vengono quindi mantenute separate.
#
#
# SERVIZI_VARIABILI
#
# Comprende tutte le altre classificazioni.
#
# Non significa che tali strutture non possano generare
# domanda di deposito: significa soltanto che il livello
# di servizio non può essere inferito in modo uniforme
# dalla classificazione disponibile.

ricettivo <- ricettivo %>%
  mutate(
    
    tipo_ricettivita =
      case_when(
        
        grepl(
          paste0(
            "Affitti Brevi|",
            "Case e Appartamenti per Vacanze"
          ),
          Classificazione,
          ignore.case = TRUE
        ) ~ "autonoma",
        
        grepl(
          paste0(
            "Hotel|",
            "Residenze Turistico Alberghiere|",
            "Albergo Diffuso|",
            "Condhotel"
          ),
          Classificazione,
          ignore.case = TRUE
        ) ~ "alberghiera",
        
        TRUE ~ "servizi_variabili"
      )
  )


# Profilo complessivo della tassonomia.

profilo_tipologie <- ricettivo %>%
  group_by(
    tipo_ricettivita
  ) %>%
  summarise(
    
    n_strutture = n(),
    
    posti_letto =
      sum(
        `Posti Letto`,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  mutate(
    
    pct_strutture =
      100 *
      n_strutture /
      sum(n_strutture),
    
    pct_posti_letto =
      100 *
      posti_letto /
      sum(posti_letto)
  )


cat("\n--- TIPOLOGIE FUNZIONALI ---\n")

print(profilo_tipologie)


# ------------------------------------------------------------
# 10. LAYER SPAZIALE CON TIPOLOGIA FUNZIONALE
# ------------------------------------------------------------

# Ricostruiamo il layer puntuale includendo la nuova
# classificazione funzionale.

ricettivo_sf_tipo <- ricettivo %>%
  filter(
    !is.na(lat),
    !is.na(lon)
  ) %>%
  st_as_sf(
    coords = c("lon", "lat"),
    crs = CRS_GEO,
    remove = FALSE
  ) %>%
  st_transform(
    CRS_METRICO
  )


# ------------------------------------------------------------
# 11. RICETTIVITÀ PER TIPOLOGIA ED ESAGONO
# ------------------------------------------------------------

ricettivo_hex_tipo <- st_join(
  ricettivo_sf_tipo,
  hex_grid %>%
    select(hex_id),
  join = st_within,
  left = FALSE
) %>%
  st_drop_geometry() %>%
  group_by(
    hex_id,
    tipo_ricettivita
  ) %>%
  summarise(
    
    n_strutture = n(),
    
    posti_letto =
      sum(
        `Posti Letto`,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )


# Convertiamo il formato long in formato wide:
# una colonna distinta per ciascuna tipologia.

ricettivo_hex_tipo_wide <-
  ricettivo_hex_tipo %>%
  pivot_wider(
    
    names_from =
      tipo_ricettivita,
    
    values_from =
      c(
        n_strutture,
        posti_letto
      ),
    
    values_fill = 0
  )


hex_accommodation <- hex_accommodation %>%
  left_join(
    ricettivo_hex_tipo_wide,
    by = "hex_id"
  ) %>%
  mutate(
    across(
      c(
        n_strutture_alberghiera,
        n_strutture_autonoma,
        n_strutture_servizi_variabili,
        posti_letto_alberghiera,
        posti_letto_autonoma,
        posti_letto_servizi_variabili
      ),
      ~ coalesce(.x, 0)
    )
  )


# ------------------------------------------------------------
# 12. QC DELLA TASSONOMIA
# ------------------------------------------------------------

qc_tipologie_hex <- hex_accommodation %>%
  st_drop_geometry() %>%
  summarise(
    
    PL_alberghiera =
      sum(
        posti_letto_alberghiera
      ),
    
    PL_autonoma =
      sum(
        posti_letto_autonoma
      ),
    
    PL_servizi_variabili =
      sum(
        posti_letto_servizi_variabili
      ),
    
    PL_totale =
      sum(
        posti_letto
      ),
    
    hex_ricettivi =
      sum(
        posti_letto > 0
      ),
    
    hex_autonoma =
      sum(
        posti_letto_autonoma > 0
      ),
    
    hex_alberghiera =
      sum(
        posti_letto_alberghiera > 0
      ),
    
    hex_servizi_variabili =
      sum(
        posti_letto_servizi_variabili > 0
      )
  )


cat("\n--- QC TIPOLOGIE PER ESAGONO ---\n")

print(qc_tipologie_hex)


# ------------------------------------------------------------
# 13. COSTRUZIONE DEL CATCHMENT RICETTIVO
# ------------------------------------------------------------

# La presenza di una struttura esclusivamente all'interno
# dell'esagono è una misura troppo rigida per rappresentare
# l'esposizione locale all'offerta ricettiva.
#
# Un utente può infatti trovarsi vicino a una struttura
# collocata nell'esagono adiacente.
#
# Per questo motivo utilizziamo una misura di prossimità:
# per ogni esagono sommiamo i posti letto della ricettività
# autonoma presenti entro una determinata distanza.
#
# La distanza viene calcolata dal punto rappresentativo
# interno dell'esagono.
#
# st_point_on_surface() viene preferito al semplice centroide
# perché garantisce un punto appartenente alla geometria
# anche per le celle ritagliate lungo il confine.

hex_centri <- hex_accommodation %>%
  st_point_on_surface()


# Selezioniamo soltanto la componente autonoma.

ricettivo_autonomo_sf <-
  ricettivo_sf_tipo %>%
  filter(
    tipo_ricettivita == "autonoma"
  )


cat("\n--- RICETTIVITÀ AUTONOMA GEOREFERENZIATA ---\n")

cat(
  "Strutture:",
  nrow(ricettivo_autonomo_sf),
  "\n"
)

cat(
  "Posti letto:",
  sum(
    ricettivo_autonomo_sf$`Posti Letto`,
    na.rm = TRUE
  ),
  "\n"
)


# ------------------------------------------------------------
# 14. FUNZIONE PER IL CALCOLO DEI CATCHMENT
# ------------------------------------------------------------

# La stessa operazione deve essere ripetuta per 300, 500
# e 800 metri.
#
# La funzione evita di duplicare tre volte lo stesso codice.
#
# Per ogni esagono:
#
# 1. identifica le strutture autonome entro la distanza;
# 2. recupera i relativi posti letto;
# 3. ne calcola la somma.

calcola_posti_letto_catchment <-
  function(distanza_m) {
    
    idx <- st_is_within_distance(
      hex_centri,
      ricettivo_autonomo_sf,
      dist = distanza_m
    )
    
    vapply(
      idx,
      function(i) {
        
        sum(
          ricettivo_autonomo_sf$
            `Posti Letto`[i],
          na.rm = TRUE
        )
        
      },
      numeric(1)
    )
  }


# ------------------------------------------------------------
# 15. CATCHMENT PRINCIPALE - 500 M
# ------------------------------------------------------------

# Questa è la misura che verrà utilizzata successivamente
# nella costruzione della dimensione STAY.

hex_accommodation$
  posti_letto_autonoma_500m <-
  calcola_posti_letto_catchment(
    CATCHMENT_MAIN
  )


cat("\n--- CATCHMENT PRINCIPALE: 500 M ---\n")

cat(
  "Esagoni con ricettività autonoma entro 500 m:",
  sum(
    hex_accommodation$
      posti_letto_autonoma_500m > 0
  ),
  "su",
  nrow(hex_accommodation),
  "\n"
)

cat(
  "Massimo posti letto autonomi entro 500 m:",
  max(
    hex_accommodation$
      posti_letto_autonoma_500m,
    na.rm = TRUE
  ),
  "\n"
)


# ------------------------------------------------------------
# 16. SENSITIVITY ANALYSIS - 300 M E 800 M
# ------------------------------------------------------------

# Verifichiamo quanto cambia la misura di esposizione
# modificando l'ampiezza del catchment.
#
# 300 m = specificazione più restrittiva.
# 500 m = specificazione principale.
# 800 m = specificazione più estesa.
#
# Questi valori servono a verificare la robustezza della
# rappresentazione territoriale e non sostituiscono
# la specificazione principale di 500 m.

hex_accommodation$
  posti_letto_autonoma_300m <-
  calcola_posti_letto_catchment(
    CATCHMENT_LOW
  )

hex_accommodation$
  posti_letto_autonoma_800m <-
  calcola_posti_letto_catchment(
    CATCHMENT_HIGH
  )


qc_catchment <- data.frame(
  
  catchment =
    c(
      "300 m",
      "500 m",
      "800 m"
    ),
  
  hex_con_esposizione =
    c(
      sum(
        hex_accommodation$
          posti_letto_autonoma_300m > 0
      ),
      sum(
        hex_accommodation$
          posti_letto_autonoma_500m > 0
      ),
      sum(
        hex_accommodation$
          posti_letto_autonoma_800m > 0
      )
    ),
  
  mediana =
    c(
      median(
        hex_accommodation$
          posti_letto_autonoma_300m
      ),
      median(
        hex_accommodation$
          posti_letto_autonoma_500m
      ),
      median(
        hex_accommodation$
          posti_letto_autonoma_800m
      )
    ),
  
  media =
    c(
      mean(
        hex_accommodation$
          posti_letto_autonoma_300m
      ),
      mean(
        hex_accommodation$
          posti_letto_autonoma_500m
      ),
      mean(
        hex_accommodation$
          posti_letto_autonoma_800m
      )
    ),
  
  massimo =
    c(
      max(
        hex_accommodation$
          posti_letto_autonoma_300m
      ),
      max(
        hex_accommodation$
          posti_letto_autonoma_500m
      ),
      max(
        hex_accommodation$
          posti_letto_autonoma_800m
      )
    )
)


cat("\n--- SENSITIVITY ANALYSIS CATCHMENT ---\n")

print(qc_catchment)


# ------------------------------------------------------------
# 17. STABILITÀ DELLA MISURA TRA I CATCHMENT
# ------------------------------------------------------------

# La correlazione di Spearman verifica se l'ordinamento
# relativo degli esagoni rimane simile al variare della
# distanza utilizzata.
#
# Un'elevata correlazione indica che la geografia generale
# dell'esposizione ricettiva non dipende esclusivamente
# dalla scelta puntuale dei 500 m.

cor_catchment <- cor(
  hex_accommodation %>%
    st_drop_geometry() %>%
    select(
      posti_letto_autonoma_300m,
      posti_letto_autonoma_500m,
      posti_letto_autonoma_800m
    ),
  method = "spearman"
)


cat("\n--- CORRELAZIONE SPEARMAN CATCHMENT ---\n")

print(cor_catchment)


# ------------------------------------------------------------
# 18. QC FINALE DEL LAYER
# ------------------------------------------------------------

cat("\n--- QC LAYER RICETTIVO FINALE ---\n")

cat(
  "Esagoni:",
  nrow(hex_accommodation),
  "\n"
)

cat(
  "hex_id univoci:",
  n_distinct(
    hex_accommodation$hex_id
  ) ==
    nrow(hex_accommodation),
  "\n"
)

cat(
  "Geometrie valide:",
  all(
    st_is_valid(hex_accommodation)
  ),
  "\n"
)

cat(
  "CRS:",
  st_crs(hex_accommodation)$epsg,
  "\n"
)


stopifnot(
  
  nrow(hex_accommodation) ==
    nrow(hex_grid),
  
  n_distinct(
    hex_accommodation$hex_id
  ) ==
    nrow(hex_accommodation),
  
  all(
    st_is_valid(hex_accommodation)
  ),
  
  st_crs(hex_accommodation)$epsg ==
    CRS_METRICO
)


# ------------------------------------------------------------
# 19. SALVATAGGIO DEL LAYER RICETTIVO
# ------------------------------------------------------------

# Manteniamo esattamente i nomi degli output dati utilizzati
# dalla pipeline originale, per non interrompere le dipendenze
# degli script successivi.

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)


saveRDS(
  hex_accommodation,
  paste0(
    "data/processed/",
    "hex_accommodation_300m_palermo.rds"
  )
)


st_write(
  hex_accommodation,
  paste0(
    "data/processed/",
    "hex_accommodation_300m_palermo.geojson"
  ),
  delete_dsn = TRUE,
  quiet = TRUE
)


# ============================================================
# 20. FIGURE DEL LAYER RICETTIVO
# ============================================================

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# Colore neutro utilizzato per gli esagoni nei quali
# il fenomeno rappresentato è assente.
COL_ZERO_MAP <- "#F2F4F5"

# Palette STAY comune alle due figure.
PALETTE_STAY_MAP <- c(
  "#E6FAF7",
  "#A7EDE3",
  "#4FD8C5",
  "#00C2A8",
  "#00897A",
  "#00574E"
)

# Punti di distribuzione della palette.
SCALE_VALUES_STAY <- c(
  0,
  0.08,
  0.20,
  0.40,
  0.70,
  1
)

# Contorno comunale comune alle due figure.
contorno_palermo <-
  hex_accommodation %>%
  summarise(
    geometry = sf::st_union(geometry)
  )


# ============================================================
# 21. FIGURA 6.2 - DISTRIBUZIONE DELLA RICETTIVITÀ AUTONOMA
# ============================================================

# La figura rappresenta la capacità ricettiva autonoma
# direttamente localizzata all'interno di ciascun esagono.
#
# La componente autonoma comprende:
# - Affitti Brevi;
# - Case e Appartamenti per Vacanze.
#
# È la componente utilizzata come proxy territoriale
# dell'accommodation gap.


# ------------------------------------------------------------
# 21.1 KPI
# ------------------------------------------------------------

kpi_strutture_autonome <-
  sum(
    hex_accommodation$n_strutture_autonoma,
    na.rm = TRUE
  )

kpi_posti_letto_autonomi <-
  sum(
    hex_accommodation$posti_letto_autonoma,
    na.rm = TRUE
  )

kpi_hex_autonoma <-
  sum(
    hex_accommodation$posti_letto_autonoma > 0,
    na.rm = TRUE
  )

kpi_quota_posti_letto <-
  100 *
  kpi_posti_letto_autonomi /
  sum(
    hex_accommodation$posti_letto,
    na.rm = TRUE
  )


# ------------------------------------------------------------
# 21.2 VARIABILE GRAFICA
# ------------------------------------------------------------

# I valori pari a zero diventano NA esclusivamente
# per la rappresentazione grafica.
#
# In questo modo:
# - assenza del fenomeno = grigio neutro;
# - presenza del fenomeno = palette STAY.

hex_accommodation_autonoma_plot <-
  hex_accommodation %>%
  mutate(
    posti_letto_autonoma_plot =
      if_else(
        posti_letto_autonoma > 0,
        posti_letto_autonoma,
        NA_real_
      )
  )


# ------------------------------------------------------------
# 21.3 MAPPA
# ------------------------------------------------------------

fig_mappa_autonoma <-
  ggplot() +
  
  # Territorio neutro
  geom_sf(
    data = hex_accommodation,
    fill = "#FCFCFD",
    color = "#C7CDD2",
    linewidth = 0.16
  ) +
  
  # Ricettività autonoma
  geom_sf(
    data = hex_accommodation_autonoma_plot,
    aes(
      fill = posti_letto_autonoma_plot
    ),
    color = "#FFFFFF",
    linewidth = 0.05
  ) +
  
  # Palette STAY
  scale_fill_gradientn(
    
    colours = PALETTE_STAY_MAP,
    
    values = scales::rescale(
      SCALE_VALUES_STAY
    ),
    
    trans = "sqrt",
    
    labels = scales::label_number(
      accuracy = 1,
      big.mark = ".",
      decimal.mark = ","
    ),
    
    na.value = NA,
    
    name = "Posti letto"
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
        t = 2,
        r = 4,
        b = 2,
        l = 0
      )
  )


# ------------------------------------------------------------
# 21.4 PANNELLO KPI
# ------------------------------------------------------------

fig_kpi_autonoma <-
  ggplot() +
  
  # KPI 1
  annotate(
    "text",
    x = 0,
    y = 0.91,
    label = format(
      kpi_strutture_autonome,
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
    label = "strutture autonome",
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
  
  
  # KPI 2
  annotate(
    "text",
    x = 0,
    y = 0.66,
    label = format(
      kpi_posti_letto_autonomi,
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
    y = 0.59,
    label = "posti letto autonomi",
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
  
  
  # KPI 3
  annotate(
    "text",
    x = 0,
    y = 0.41,
    label = format(
      kpi_hex_autonoma,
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
    label = "esagoni con presenza",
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
  
  
  # KPI 4
  annotate(
    "text",
    x = 0,
    y = 0.16,
    label = paste0(
      format(
        round(
          kpi_quota_posti_letto,
          1
        ),
        decimal.mark = ",",
        nsmall = 1
      ),
      "%"
    ),
    hjust = 0,
    family = FONT_FAMILY,
    fontface = "bold",
    size = 8,
    color = "#00A38D"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.09,
    label = "dei posti letto totali",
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
# 21.5 COMPOSIZIONE FIGURA 6.2
# ------------------------------------------------------------

fig_accommodation_autonoma <-
  
  (
    fig_mappa_autonoma |
      fig_kpi_autonoma
  ) +
  
  patchwork::plot_layout(
    widths = c(
      3.15,
      1
    )
  ) +
  
  patchwork::plot_annotation(
    
    title =
      "Distribuzione della ricettività autonoma",
    
    subtitle =
      paste0(
        "Posti letto in affitti brevi e ",
        "case/appartamenti per vacanze"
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


# ------------------------------------------------------------
# 21.6 ESPORTAZIONE FIGURA 6.2
# ------------------------------------------------------------

path_fig_autonoma <-
  paste0(
    "outputs/figures/",
    "fig_6.2_ricettivita_autonoma_per_esagono_palermo.jpg"
  )


salva_figura_tesi(
  plot = fig_accommodation_autonoma,
  filename = path_fig_autonoma,
  width = FIG_WIDTH,
  height = FIG_HEIGHT
)


# ============================================================
# 22. FIGURA 6.3 - ESPOSIZIONE LOCALE ALLA RICETTIVITÀ AUTONOMA
# ============================================================

# La figura rappresenta la capacità ricettiva autonoma
# accessibile entro 500 m dal punto rappresentativo
# di ciascun esagono.
#
# posti_letto_autonoma_500m costituisce la specificazione
# principale utilizzata successivamente per la dimensione STAY.


# ------------------------------------------------------------
# 22.1 KPI
# ------------------------------------------------------------

kpi_hex_esposti_500m <-
  sum(
    hex_accommodation$posti_letto_autonoma_500m > 0,
    na.rm = TRUE
  )

kpi_quota_hex_esposti_500m <-
  100 *
  kpi_hex_esposti_500m /
  nrow(hex_accommodation)

kpi_mediana_esposti_500m <-
  median(
    hex_accommodation$
      posti_letto_autonoma_500m[
        hex_accommodation$
          posti_letto_autonoma_500m > 0
      ],
    na.rm = TRUE
  )

kpi_massimo_500m <-
  max(
    hex_accommodation$posti_letto_autonoma_500m,
    na.rm = TRUE
  )


# ------------------------------------------------------------
# 22.2 VARIABILE GRAFICA
# ------------------------------------------------------------

hex_accommodation_500m_plot <-
  hex_accommodation %>%
  mutate(
    accommodation_500m_plot =
      if_else(
        posti_letto_autonoma_500m > 0,
        posti_letto_autonoma_500m,
        NA_real_
      )
  )


# ------------------------------------------------------------
# 22.3 MAPPA
# ------------------------------------------------------------

fig_mappa_500m <-
  ggplot() +
  
  # Territorio senza esposizione
  geom_sf(
    data = hex_accommodation,
    fill = "#FCFCFD",
    color = "#C7CDD2",
    linewidth = 0.16
  ) +
  
  # Esagoni con esposizione locale
  geom_sf(
    data = hex_accommodation_500m_plot,
    aes(
      fill = accommodation_500m_plot
    ),
    color = "#FFFFFF",
    linewidth = 0.05
  ) +
  
  # Palette STAY
  scale_fill_gradientn(
    
    colours = PALETTE_STAY_MAP,
    
    values = scales::rescale(
      SCALE_VALUES_STAY
    ),
    
    trans = "sqrt",
    
    labels = scales::label_number(
      accuracy = 1,
      big.mark = ".",
      decimal.mark = ","
    ),
    
    na.value = NA,
    
    name = "Posti letto\nentro 500 m"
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
        t = 2,
        r = 4,
        b = 2,
        l = 0
      )
  )


# ------------------------------------------------------------
# 22.4 PANNELLO KPI
# ------------------------------------------------------------

fig_kpi_500m <-
  ggplot() +
  
  # KPI 1
  annotate(
    "text",
    x = 0,
    y = 0.91,
    label = format(
      kpi_hex_esposti_500m,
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
    label = "esagoni esposti",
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
  
  
  # KPI 2
  annotate(
    "text",
    x = 0,
    y = 0.66,
    label = paste0(
      format(
        round(
          kpi_quota_hex_esposti_500m,
          1
        ),
        decimal.mark = ",",
        nsmall = 1
      ),
      "%"
    ),
    hjust = 0,
    family = FONT_FAMILY,
    fontface = "bold",
    size = 8,
    color = "#00A38D"
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.59,
    label = "della griglia esposta",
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
  
  
  # KPI 3
  annotate(
    "text",
    x = 0,
    y = 0.41,
    label = format(
      round(
        kpi_mediana_esposti_500m,
        0
      ),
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
    label = "mediana negli esagoni esposti",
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
  
  
  # KPI 4
  annotate(
    "text",
    x = 0,
    y = 0.16,
    label = format(
      round(
        kpi_massimo_500m,
        0
      ),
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
    label = "massimo entro 500 m",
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
# 22.5 COMPOSIZIONE FIGURA 6.3
# ------------------------------------------------------------

fig_accommodation_500m <-
  
  (
    fig_mappa_500m |
      fig_kpi_500m
  ) +
  
  patchwork::plot_layout(
    widths = c(
      3.15,
      1
    )
  ) +
  
  patchwork::plot_annotation(
    
    title =
      "Esposizione locale alla ricettività autonoma",
    
    subtitle =
      paste0(
        "Posti letto in affitti brevi e case/appartamenti ",
        "per vacanze entro 500 m"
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


# ------------------------------------------------------------
# 22.6 ESPORTAZIONE FIGURA 6.3
# ------------------------------------------------------------

path_fig_500m <-
  paste0(
    "outputs/figures/",
    "fig_03_accommodation_gap_500m_palermo.jpg"
  )


salva_figura_tesi(
  plot = fig_accommodation_500m,
  filename = path_fig_500m,
  width = FIG_WIDTH,
  height = FIG_HEIGHT
)

# ------------------------------------------------------------
# 24. CONTROLLO FINALE DEGLI OUTPUT
# ------------------------------------------------------------

cat("\n--- OUTPUT SCRIPT 02 ---\n")

cat(
  "RDS creato:",
  file.exists(
    paste0(
      "data/processed/",
      "hex_accommodation_300m_palermo.rds"
    )
  ),
  "\n"
)

cat(
  "GeoJSON creato:",
  file.exists(
    paste0(
      "data/processed/",
      "hex_accommodation_300m_palermo.geojson"
    )
  ),
  "\n"
)


cat(
  "Mappa ricettività autonoma:",
  file.exists(path_fig_autonoma),
  "\n"
)

cat(
  "Mappa accommodation gap 500 m:",
  file.exists(path_fig_500m),
  "\n"
)

cat(
  "Esagoni finali:",
  nrow(hex_accommodation),
  "\n"
)

cat(
  "Posti letto complessivi territorializzati:",
  sum(
    hex_accommodation$posti_letto,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Posti letto autonomi territorializzati:",
  sum(
    hex_accommodation$posti_letto_autonoma,
    na.rm = TRUE
  ),
  "\n"
)

cat("\nSCRIPT 02 COMPLETATO.\n")

