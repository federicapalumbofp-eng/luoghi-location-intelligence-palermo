## ============================================================
## P02_preparazione_censimento_istat.R
##
## Preparazione delle variabili censuarie ISTAT 2023
## per le sezioni di censimento del Comune di Palermo.
##
## INPUT:
##   data/raw/istat/Palermo_2023_sezioni.xlsx
##
## OUTPUT:
##   data/processed/census_features_2023_palermo.rds
##   data/processed/census_features_2023_palermo.csv
##
## Unità di analisi:
##   una riga = una sezione di censimento ISTAT 2021
##
## Anno dei dati:
##   2023
##
## Chiave di collegamento con il master geografico:
##   geo_id_sezione
##
## Nota:
##   il file contiene variabili censuarie osservate e indicatori
##   derivati. Le variabili geografiche e le geometrie sono
##   gestite separatamente nello script P01_preparazione_geografia_istat.R.
## ============================================================


## ------------------------------------------------------------
## 0. PACCHETTI
## ------------------------------------------------------------

library(readxl)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(janitor)


## ------------------------------------------------------------
## 1. PERCORSI
## ------------------------------------------------------------

input_dir <- "data/raw/istat"
output_dir <- "data/processed"

if (!dir.exists(input_dir)) {
  stop(
    paste0(
      "La cartella di input non esiste:\n",
      normalizePath(
        input_dir,
        mustWork = FALSE
      )
    )
  )
}

if (!dir.exists(output_dir)) {
  dir.create(
    output_dir,
    recursive = TRUE
  )
}


## ------------------------------------------------------------
## 3. INDIVIDUAZIONE DEL FILE EXCEL
## ------------------------------------------------------------

file_excel <- list.files(
  path = input_dir,
  pattern = "(?i)(Palermo.*2023.*sezioni|2023.*sezioni.*Palermo).*\\.xlsx$",
  full.names = TRUE
)

if (length(file_excel) == 0) {
  file_excel <- list.files(
    path = input_dir,
    pattern = "(?i)2023.*\\.xlsx$",
    full.names = TRUE
  )
}

if (length(file_excel) == 0) {
  stop(
    paste0(
      "Non è stato trovato il file Excel censuario 2023 in:\n",
      normalizePath(
        input_dir,
        mustWork = FALSE
      ),
      "\n\nInserisci il file nella cartella data/raw/istat."
    )
  )
}

if (length(file_excel) > 1) {
  warning(
    paste0(
      "Sono stati trovati più file Excel compatibili.\n",
      "Verrà utilizzato il primo:\n",
      file_excel[1]
    )
  )
}

path_excel <- file_excel[1]

message(
  "File Excel utilizzato: ",
  path_excel
)


## ------------------------------------------------------------
## 4. LETTURA DEL FOGLIO CENSUARIO
## ------------------------------------------------------------

fogli_excel <- excel_sheets(
  path_excel
)

message(
  "Fogli disponibili: ",
  paste(
    fogli_excel,
    collapse = ", "
  )
)

# Viene letto il primo foglio, che contiene normalmente
# i dati censuari. Il foglio "Tracciato" non deve essere usato.

census_raw <- read_excel(
  path_excel,
  sheet = 1
) %>%
  clean_names()

message(
  "Righe lette: ",
  nrow(census_raw)
)

message(
  "Colonne lette: ",
  ncol(census_raw)
)


## ------------------------------------------------------------
## 5. FUNZIONI DI SUPPORTO
## ------------------------------------------------------------

divisione_sicura <- function(numeratore, denominatore) {

  ifelse(
    is.na(denominatore) |
      denominatore <= 0 |
      is.na(numeratore),
    NA_real_,
    numeratore / denominatore
  )
}


converti_numerico <- function(x) {

  suppressWarnings(
    as.numeric(x)
  )
}


normalizza_id <- function(x) {

  x %>%
    as.character() %>%
    str_remove("\\.0$") %>%
    str_trim()
}


normalizza_codice_comune <- function(x) {

  x %>%
    normalizza_id() %>%
    str_pad(
      width = 6,
      side = "left",
      pad = "0"
    )
}


## ------------------------------------------------------------
## 6. CONTROLLO DELLA CHIAVE
## ------------------------------------------------------------

if (!"sez21_id" %in% names(census_raw)) {
  stop(
    paste0(
      "La colonna sez21_id non è presente nel file.\n\n",
      "Colonne disponibili:\n",
      paste(
        names(census_raw),
        collapse = ", "
      )
    )
  )
}

census <- census_raw %>%
  mutate(
    sez21_id = normalizza_id(
      sez21_id
    )
  )


## ------------------------------------------------------------
## 7. FILTRO DEL COMUNE DI PALERMO
## ------------------------------------------------------------

# Nel tracciato censuario il codice nazionale del Comune
# è normalmente denominato PROCOM.
#
# In alcuni file può essere presente come PRO_COM.
# Entrambi vengono gestiti e normalizzati a sei cifre.

if ("procom" %in% names(census)) {

  census <- census %>%
    mutate(
      procom = normalizza_codice_comune(
        procom
      )
    ) %>%
    filter(
      procom == "082053"
    )

} else if ("pro_com" %in% names(census)) {

  census <- census %>%
    mutate(
      pro_com = normalizza_codice_comune(
        pro_com
      )
    ) %>%
    filter(
      pro_com == "082053"
    )

} else {

  warning(
    paste0(
      "Nel file non è presente né procom né pro_com. ",
      "Il filtro territoriale non è stato applicato. ",
      "Si presume che il file contenga già soltanto Palermo."
    )
  )
}

if (nrow(census) == 0) {
  stop(
    "Dopo il filtro non è rimasta alcuna sezione di Palermo."
  )
}

message(
  "Righe dopo il filtro Palermo: ",
  nrow(census)
)


## ------------------------------------------------------------
## 8. VARIABILI GREZZE NECESSARIE
## ------------------------------------------------------------

variabili_grezze <- c(

  # Popolazione e sesso
  "p1",
  "p2",
  "p3",

  # Classi di età
  "p14",
  "p15",
  "p16",
  "p17",
  "p18",
  "p19",
  "p20",
  "p21",
  "p22",
  "p23",
  "p24",
  "p25",
  "p26",
  "p27",
  "p28",
  "p29",

  # Famiglie
  "pf1",
  "pf3",
  "pf4",
  "pf5",
  "pf6",
  "pf7",
  "pf8",
  "pf9",

  # Istruzione
  "p83",
  "p86",
  "p87",
  "p88",
  "p89",
  "p90",

  # Occupazione
  "p101",
  "p102",
  "p103",

  # Abitazioni e automobili
  "a2",
  "a3",
  "a5",
  "a8",
  "na1",

  # Stranieri
  "st1",
  "st2",
  "st2_b",
  "st3",
  "st4",
  "st5",
  "st16",
  "st19",
  "st22",
  "st23",
  "st24",
  "st31"
)


## ------------------------------------------------------------
## 9. CONTROLLO DELLE VARIABILI GREZZE
## ------------------------------------------------------------

variabili_mancanti <- setdiff(
  variabili_grezze,
  names(census)
)

if (length(variabili_mancanti) > 0) {
  stop(
    paste0(
      "Nel file mancano le seguenti variabili necessarie:\n",
      paste(
        variabili_mancanti,
        collapse = ", "
      )
    )
  )
}


## ------------------------------------------------------------
## 10. CONVERSIONE NUMERICA
## ------------------------------------------------------------

census <- census %>%
  mutate(
    across(
      all_of(variabili_grezze),
      converti_numerico
    )
  )


## ------------------------------------------------------------
## 11. COSTRUZIONE DEL DATASET CENSUARIO PULITO
## ------------------------------------------------------------

census_clean <- census %>%
  transmute(

    ## ========================================================
    ## CHIAVE TERRITORIALE
    ## ========================================================

    geo_id_sezione = sez21_id,


    ## ========================================================
    ## METADATI
    ## ========================================================

    census_fonte = "ISTAT - Censimento permanente",

    census_anno_riferimento = 2023L,

    census_anno_geometria = 2021L,


    ## ========================================================
    ## POPOLAZIONE: VARIABILI OSSERVATE
    ## ========================================================

    demo_popolazione_totale = p1,

    demo_popolazione_maschile = p2,

    demo_popolazione_femminile = p3,


    ## ========================================================
    ## POPOLAZIONE PER CLASSI DI ETÀ
    ## ========================================================

    demo_popolazione_0_14 =
      p14 + p15 + p16,

    demo_popolazione_15_29 =
      p17 + p18 + p19,

    demo_popolazione_30_44 =
      p20 + p21 + p22,

    demo_popolazione_45_64 =
      p23 + p24 + p25 + p26,

    demo_popolazione_65_plus =
      p27 + p28 + p29,

    demo_popolazione_15_64 =
      p17 + p18 + p19 +
      p20 + p21 + p22 +
      p23 + p24 + p25 + p26,


    ## ========================================================
    ## POPOLAZIONE: INDICATORI DERIVATI
    ## ========================================================

    demo_quota_maschile = divisione_sicura(
      p2,
      p1
    ),

    demo_quota_femminile = divisione_sicura(
      p3,
      p1
    ),

    demo_quota_0_14 = divisione_sicura(
      demo_popolazione_0_14,
      p1
    ),

    demo_quota_15_29 = divisione_sicura(
      demo_popolazione_15_29,
      p1
    ),

    demo_quota_30_44 = divisione_sicura(
      demo_popolazione_30_44,
      p1
    ),

    demo_quota_45_64 = divisione_sicura(
      demo_popolazione_45_64,
      p1
    ),

    demo_quota_65_plus = divisione_sicura(
      demo_popolazione_65_plus,
      p1
    ),


    ## ========================================================
    ## FAMIGLIE: VARIABILI OSSERVATE
    ## ========================================================

    fam_famiglie_totali = pf1,

    fam_famiglie_unipersonali = pf3,

    fam_famiglie_2_componenti = pf4,

    fam_famiglie_3_componenti = pf5,

    fam_famiglie_4_componenti = pf6,

    fam_famiglie_5_componenti = pf7,

    fam_famiglie_6_plus_componenti = pf8,

    fam_famiglie_coabitanti = pf9,


    ## ========================================================
    ## FAMIGLIE: INDICATORI DERIVATI
    ## ========================================================

    fam_quota_unipersonali = divisione_sicura(
      pf3,
      pf1
    ),

    fam_quota_2_componenti = divisione_sicura(
      pf4,
      pf1
    ),

    fam_quota_3_4_componenti = divisione_sicura(
      pf5 + pf6,
      pf1
    ),

    fam_quota_5_plus_componenti = divisione_sicura(
      pf7 + pf8,
      pf1
    ),

    # È un indicatore approssimativo perché la popolazione
    # residente può comprendere anche persone non appartenenti
    # a famiglie anagrafiche.

    fam_componenti_medi_stimati = divisione_sicura(
      p1,
      pf1
    ),


    ## ========================================================
    ## ISTRUZIONE: VARIABILI OSSERVATE
    ## ========================================================

    edu_popolazione_9_plus = p83,

    edu_senza_titolo = p86,

    edu_licenza_elementare = p87,

    edu_licenza_media = p88,

    edu_diploma = p89,

    edu_titolo_terziario = p90,


    ## ========================================================
    ## ISTRUZIONE: INDICATORI DERIVATI
    ## ========================================================

    edu_quota_senza_titolo = divisione_sicura(
      p86,
      p83
    ),

    edu_quota_licenza_elementare = divisione_sicura(
      p87,
      p83
    ),

    edu_quota_licenza_media = divisione_sicura(
      p88,
      p83
    ),

    edu_quota_diploma = divisione_sicura(
      p89,
      p83
    ),

    edu_quota_titolo_terziario = divisione_sicura(
      p90,
      p83
    ),

    edu_quota_diploma_o_terziario = divisione_sicura(
      p89 + p90,
      p83
    ),


    ## ========================================================
    ## OCCUPAZIONE
    ## ========================================================

    lav_occupati_15_64 = p101,

    lav_occupati_maschi_15_64 = p102,

    lav_occupate_femmine_15_64 = p103,

    # Questo indicatore rappresenta la quota di occupati
    # sulla popolazione residente di 15-64 anni.
    #
    # Non coincide con il tasso di occupazione ufficiale,
    # perché il denominatore ufficiale può dipendere dalle
    # definizioni statistiche della popolazione di riferimento.

    lav_quota_occupati_su_residenti_15_64 =
      divisione_sicura(
        p101,
        demo_popolazione_15_64
      ),


    ## ========================================================
    ## ABITAZIONI
    ## ========================================================

    house_abitazioni_totali = a8,

    house_abitazioni_occupate_residenti = a2,

    house_abitazioni_vuote_o_non_residenti = a3,

    house_altri_alloggi_occupati = a5,

    house_quota_vuote_o_non_residenti =
      divisione_sicura(
        a3,
        a8
      ),


    ## ========================================================
    ## MOBILITÀ PRIVATA
    ## ========================================================

    mob_automobili_proprieta = na1,

    mob_auto_per_famiglia = divisione_sicura(
      na1,
      pf1
    ),

    mob_auto_per_100_residenti =
      divisione_sicura(
        na1,
        p1
      ) * 100,


    ## ========================================================
    ## STRANIERI E INTERNAZIONALIZZAZIONE
    ## ========================================================

    str_residenti_totali = st1,

    str_residenti_maschi = st2,

    str_residenti_femmine = st2_b,

    str_residenti_0_29 = st3,

    str_residenti_30_54 = st4,

    str_residenti_55_plus = st5,

    str_residenti_ue = st16,

    str_residenti_extra_ue = st19,

    str_residenti_0_14 = st22,

    str_residenti_15_64 = st23,

    str_residenti_65_plus = st24,

    str_occupati_15_64 = st31,

    str_quota_su_popolazione = divisione_sicura(
      st1,
      p1
    ),

    str_quota_0_29 = divisione_sicura(
      st3,
      st1
    ),

    str_quota_30_54 = divisione_sicura(
      st4,
      st1
    ),

    str_quota_55_plus = divisione_sicura(
      st5,
      st1
    ),

    str_quota_ue = divisione_sicura(
      st16,
      st1
    ),

    str_quota_extra_ue = divisione_sicura(
      st19,
      st1
    ),

    str_quota_occupati_su_stranieri_15_64 =
      divisione_sicura(
        st31,
        st23
      )
  ) %>%
  arrange(
    geo_id_sezione
  )


## ------------------------------------------------------------
## 12. CONTROLLO DELLA CHIAVE
## ------------------------------------------------------------

id_mancanti <- census_clean %>%
  filter(
    is.na(geo_id_sezione) |
      trimws(geo_id_sezione) == ""
  )

duplicati <- census_clean %>%
  count(
    geo_id_sezione,
    name = "n"
  ) %>%
  filter(
    n > 1
  )

if (nrow(id_mancanti) > 0) {
  stop(
    paste0(
      "Sono presenti ",
      nrow(id_mancanti),
      " righe prive di geo_id_sezione."
    )
  )
}

if (nrow(duplicati) > 0) {

  print(
    duplicati
  )

  stop(
    paste0(
      "La chiave geo_id_sezione non è univoca. ",
      "Sono presenti ",
      nrow(duplicati),
      " identificativi duplicati."
    )
  )
}

message(
  "Controllo chiave completato: geo_id_sezione è univoca."
)


## ------------------------------------------------------------
## 13. CONTROLLI DI COERENZA INTERNA
## ------------------------------------------------------------

controlli_coerenza <- census_clean %>%
  transmute(

    geo_id_sezione,

    controllo_sesso =
      demo_popolazione_maschile +
      demo_popolazione_femminile -
      demo_popolazione_totale,

    controllo_eta =
      demo_popolazione_0_14 +
      demo_popolazione_15_29 +
      demo_popolazione_30_44 +
      demo_popolazione_45_64 +
      demo_popolazione_65_plus -
      demo_popolazione_totale,

    controllo_famiglie =
      fam_famiglie_unipersonali +
      fam_famiglie_2_componenti +
      fam_famiglie_3_componenti +
      fam_famiglie_4_componenti +
      fam_famiglie_5_componenti +
      fam_famiglie_6_plus_componenti -
      fam_famiglie_totali,

    controllo_istruzione =
      edu_senza_titolo +
      edu_licenza_elementare +
      edu_licenza_media +
      edu_diploma +
      edu_titolo_terziario -
      edu_popolazione_9_plus,

    controllo_abitazioni =
      house_abitazioni_occupate_residenti +
      house_abitazioni_vuote_o_non_residenti -
      house_abitazioni_totali
  )


n_errori_sesso <- sum(
  controlli_coerenza$controllo_sesso != 0,
  na.rm = TRUE
)

n_errori_eta <- sum(
  controlli_coerenza$controllo_eta != 0,
  na.rm = TRUE
)

n_errori_famiglie <- sum(
  controlli_coerenza$controllo_famiglie != 0,
  na.rm = TRUE
)

n_errori_istruzione <- sum(
  controlli_coerenza$controllo_istruzione != 0,
  na.rm = TRUE
)

n_errori_abitazioni <- sum(
  controlli_coerenza$controllo_abitazioni != 0,
  na.rm = TRUE
)

message(
  "Sezioni incoerenti per sesso: ",
  n_errori_sesso
)

message(
  "Sezioni incoerenti per classi di età: ",
  n_errori_eta
)

message(
  "Sezioni incoerenti per famiglie: ",
  n_errori_famiglie
)

message(
  "Sezioni incoerenti per istruzione: ",
  n_errori_istruzione
)

message(
  "Sezioni incoerenti per abitazioni: ",
  n_errori_abitazioni
)


## ------------------------------------------------------------
## 14. CONTROLLO DELLE QUOTE
## ------------------------------------------------------------

variabili_quota <- names(census_clean)[
  str_detect(
    names(census_clean),
    "_quota_"
  )
]

quote_fuori_intervallo <- census_clean %>%
  summarise(
    across(
      all_of(variabili_quota),
      ~ sum(
        .x < 0 | .x > 1,
        na.rm = TRUE
      )
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variabile",
    values_to = "numero_valori_fuori_intervallo"
  ) %>%
  filter(
    numero_valori_fuori_intervallo > 0
  )

if (nrow(quote_fuori_intervallo) > 0) {

  print(
    quote_fuori_intervallo
  )

  warning(
    "Alcune quote presentano valori esterni all'intervallo 0-1."
  )
}


## ------------------------------------------------------------
## 15. RIEPILOGO DESCRITTIVO
## ------------------------------------------------------------

popolazione_totale_palermo <- sum(
  census_clean$demo_popolazione_totale,
  na.rm = TRUE
)

famiglie_totali_palermo <- sum(
  census_clean$fam_famiglie_totali,
  na.rm = TRUE
)

abitazioni_totali_palermo <- sum(
  census_clean$house_abitazioni_totali,
  na.rm = TRUE
)

riepilogo_censimento <- census_clean %>%
  summarise(

    numero_sezioni = n(),

    popolazione_totale =
      sum(
        demo_popolazione_totale,
        na.rm = TRUE
      ),

    famiglie_totali =
      sum(
        fam_famiglie_totali,
        na.rm = TRUE
      ),

    abitazioni_totali =
      sum(
        house_abitazioni_totali,
        na.rm = TRUE
      ),

    quota_femminile_complessiva =
      divisione_sicura(
        sum(
          demo_popolazione_femminile,
          na.rm = TRUE
        ),
        sum(
          demo_popolazione_totale,
          na.rm = TRUE
        )
      ),

    quota_65_plus_complessiva =
      divisione_sicura(
        sum(
          demo_popolazione_65_plus,
          na.rm = TRUE
        ),
        sum(
          demo_popolazione_totale,
          na.rm = TRUE
        )
      ),

    quota_diploma_o_terziario_complessiva =
      divisione_sicura(
        sum(
          edu_diploma + edu_titolo_terziario,
          na.rm = TRUE
        ),
        sum(
          edu_popolazione_9_plus,
          na.rm = TRUE
        )
      ),

    quota_stranieri_complessiva =
      divisione_sicura(
        sum(
          str_residenti_totali,
          na.rm = TRUE
        ),
        sum(
          demo_popolazione_totale,
          na.rm = TRUE
        )
      ),

    quota_abitazioni_vuote_o_non_residenti_complessiva =
      divisione_sicura(
        sum(
          house_abitazioni_vuote_o_non_residenti,
          na.rm = TRUE
        ),
        sum(
          house_abitazioni_totali,
          na.rm = TRUE
        )
      ),

    sezioni_con_popolazione_zero =
      sum(
        demo_popolazione_totale == 0,
        na.rm = TRUE
      )
  )


cat(
  "\n",
  "============================================================\n",
  "CENSIMENTO PALERMO 2023 - TABELLA PULITA\n",
  "============================================================\n",
  "Sezioni: ",
  nrow(census_clean),
  "\n",
  "Variabili: ",
  ncol(census_clean),
  "\n",
  "Chiave: geo_id_sezione\n",
  "Anno dati: 2023\n",
  "============================================================\n",
  sep = ""
)

print(
  riepilogo_censimento
)


## ------------------------------------------------------------
## 16. SALVATAGGIO RDS
## ------------------------------------------------------------

path_rds <- file.path(
  output_dir,
  "census_features_2023_palermo.rds"
)

saveRDS(
  census_clean,
  path_rds
)

message(
  "RDS salvato in: ",
  path_rds
)


## ------------------------------------------------------------
## 17. SALVATAGGIO CSV
## ------------------------------------------------------------

path_csv <- file.path(
  output_dir,
  "census_features_2023_palermo.csv"
)

write_csv(
  census_clean,
  path_csv,
  na = ""
)

message(
  "CSV salvato in: ",
  path_csv
)


## ------------------------------------------------------------
## 18. OGGETTO DISPONIBILE IN MEMORIA
## ------------------------------------------------------------

# L'oggetto utilizzabile negli script successivi è:
#
# census_clean
#
# Per ricaricarlo:
#
# census_clean <- readRDS(
#   "data/processed/census_features_2023_palermo.rds"
# )
#
# La chiave per il collegamento con il master geografico è:
#
# geo_id_sezione

message(
  "Preparazione del censimento completata correttamente."
)

