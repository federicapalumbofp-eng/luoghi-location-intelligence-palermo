library(readr)
library(dplyr)
library(sf)

# Percorsi dei file originali dell'Agenzia
file_valori <- "data/raw/omi_quotazioni/QIP_1466570_1_20261_VALORI.csv"
file_zone   <- "data/raw/omi_quotazioni/QIP_1466570_1_20261_ZONE.csv"

# 1. Controllo del semestre: la prima riga del file lo dichiara
intestazione <- read_lines(file_valori, n_max = 1)
print(intestazione)
stopifnot(grepl("Semestre 2026/1", intestazione))

# 2. Lettura dei valori
valori <- read_delim(
  file_valori,
  delim  = ";",
  skip   = 1,
  locale = locale(decimal_mark = ","),
  col_types = cols(
    Compr_min = col_double(), Compr_max = col_double(),
    Loc_min   = col_double(), Loc_max   = col_double(),
    .default  = col_character()
  )
)

# 3. Verifica su una zona nota
valori |>
  filter(Zona == "B20") |>
  select(Descr_Tipologia, Compr_min, Compr_max, Loc_min, Loc_max)

# 4. Controllo: una sola riga "Negozi" per zona?
negozi <- valori |> filter(Descr_Tipologia == "Negozi")

negozi |> count(Stato)                           # stato conservativo delle quotazioni
negozi |> count(Zona) |> filter(n > 1)           # zone con più righe "Negozi"

# 5. Tabella commerciale: una riga per zona
commerciale <- negozi |>
  transmute(
    zona_omi_id               = Zona,
    valore_mq_min_commerciale = Compr_min,
    valore_mq_max_commerciale = Compr_max,
    canone_mq_min_commerciale = Loc_min,
    canone_mq_max_commerciale = Loc_max
  )

nrow(commerciale)
summary(commerciale$canone_mq_max_commerciale)

# 6. Tabella residenziale: civili, oppure economico se le civili mancano
residenziale_scelta <- valori |>
  filter(Descr_Tipologia %in% c("Abitazioni civili", "Abitazioni di tipo economico")) |>
  arrange(Zona, Descr_Tipologia != "Abitazioni civili") |>
  distinct(Zona, .keep_all = TRUE)

residenziale_scelta |> count(Descr_Tipologia)    # quante zone per tipologia

residenziale <- residenziale_scelta |>
  transmute(
    zona_omi_id                = Zona,
    valore_mq_min_residenziale = Compr_min,
    valore_mq_max_residenziale = Compr_max,
    canone_mq_min_residenziale = Loc_min,
    canone_mq_max_residenziale = Loc_max
  )

nrow(residenziale)
stopifnot(!anyDuplicated(residenziale$zona_omi_id))


# 7. Nomi delle zone dal file ZONE
stopifnot(grepl("Semestre 2026/1", read_lines(file_zone, n_max = 1)))

zone <- read_delim(
  file_zone, delim = ";", skip = 1,
  col_types = cols(.default = col_character())
) |>
  transmute(
    zona_omi_id   = Zona,
    nome_zona_omi = gsub("^'|'$", "", Zona_Descr)
  )

# 8. Unione in una tabella unica
omi <- residenziale |>
  left_join(commerciale, by = "zona_omi_id") |>
  left_join(zone,        by = "zona_omi_id") |>
  relocate(nome_zona_omi, .after = zona_omi_id) |>
  arrange(zona_omi_id)

# 9. Controlli
nrow(omi)
sum(is.na(omi$nome_zona_omi))                              # zone senza nome: atteso 0
omi |> filter(is.na(canone_mq_min_commerciale)) |>
  select(zona_omi_id, nome_zona_omi)                       # zone senza negozi
zone |> anti_join(omi, by = "zona_omi_id")                 # zone OMI rimaste fuori

# 10. Controlli bloccanti
stopifnot(
  nrow(omi) == 50,
  sum(!is.na(omi$canone_mq_min_commerciale)) == 49,
  all(omi$canone_mq_min_commerciale  <= omi$canone_mq_max_commerciale,  na.rm = TRUE),
  all(omi$canone_mq_min_residenziale <= omi$canone_mq_max_residenziale, na.rm = TRUE),
  all(omi$canone_mq_max_commerciale < 60, na.rm = TRUE)
)

# 11. Scrittura
write_csv(omi, "data/processed/omi_palermo.csv", na = "NA")

cat("OMI 2026/1:", nrow(omi), "zone,",
    sum(!is.na(omi$canone_mq_min_commerciale)), "con quotazione commerciale\n")


# 12. Geometrie delle zone OMI (KML GEOPOI dell'Agenzia delle Entrate)
file_kml <- "data/raw/omi_quotazioni/G273.kml"

stopifnot(any(grepl("Anno/Semestre 2026/1", read_lines(file_kml, n_max = 10))))

zone_geo <- st_read(file_kml, quiet = TRUE) |>
  st_zm() |>
  mutate(zona_omi_id = sub("^.*Zona OMI ", "", Name)) |>
  select(zona_omi_id)

# 13. Controlli bloccanti sulle geometrie
stopifnot(
  nrow(zone_geo) == 51,
  !anyDuplicated(zone_geo$zona_omi_id),
  all(st_is_valid(zone_geo)),
  all(omi$zona_omi_id %in% zone_geo$zona_omi_id),               # ogni zona con valori ha una geometria
  identical(setdiff(zone_geo$zona_omi_id, omi$zona_omi_id), "R2")  # unica zona senza valori: R2
)

# 14. Scrittura
st_write(zone_geo, "data/processed/zone_omi_palermo.geojson",
         delete_dsn = TRUE, quiet = TRUE)

cat("Zone OMI 2026/1:", nrow(zone_geo), "geometrie\n")
