# Luoghi — Location Intelligence per nuovi servizi urbani (Palermo)

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25059859.svg)](https://doi.org/10.5281/zenodo.25059859)

**Luoghi** è un prototipo di *Spatial Decision Support System* (SDSS) in R Shiny che aiuta a decidere **dove localizzare un nuovo servizio urbano**. Il caso applicativo è una rete di smart locker per il deposito temporaneo di bagagli e oggetti personali a Palermo, un servizio pensato per turisti, city user e persone in transito.

▶ **Demo online:** https://2v2tn7-federica-palumbo.shinyapps.io/palermo-location-intelligence-dss/
Nell'app è disponibile anche una *demo guidata* che ripercorre l'analisi passo per passo.

> *EN — Luoghi is an R Shiny spatial decision support system for siting new urban services. The case study is a luggage-storage locker network in Palermo (Italy), built entirely on open data: a 300 m hexagonal grid, demand dimensions (STAY, MOVE, VISIT, ACCESS), multi-criteria ranking under alternative scenarios, and a distance-constrained greedy network selection.*

---

## In sintesi

| Domanda | Risposta del modello |
|---|---|
| Unità di analisi | Griglia esagonale da 300 m sul Comune di Palermo: **2.254 microaree** |
| Screening | **347 microaree candidate** con profili STAY, MOVE e VISIT |
| Ranking | Analisi multicriterio in 4 scenari decisionali, con le prime 15 microaree stabili nella Top 20 di tutti gli scenari |
| Configurazione di riferimento | Scenario Bilanciato, pool Top 150, **10 nodi**, distanza minima 800 m |
| Confronto con l'offerta | **7 nodi su 10** senza un deposito automatico H24 entro 500 m |
| Copertura dei posti letto autonomi entro 500 m | Depositi H24 esistenti circa 40%, rete proposta circa 40%, insieme **53%** |

La configurazione non è un ottimo economico. È una soluzione esplorativa per confrontare concentrazione e copertura del territorio. Il DSS permette di cambiare scenario, numero di nodi e distanza minima, e di vedere subito l'effetto sulla rete.

## L'idea: cliente giusto, luogo giusto, momento giusto

Il modello parte dalla domanda, non dalla geometria. Le dimensioni territoriali descrivono le situazioni d'uso in cui nasce il bisogno di liberarsi temporaneamente di bagagli e oggetti:

- **STAY**: ricettività e posti letto, per arrivi prima del check-in e partenze dopo il check-out;
- **MOVE**: interfacce di viaggio come stazioni, porto, terminal bus e navette aeroportuali;
- **VISIT**: destinazioni e attrattori turistici e culturali;
- **ACCESS**: accessibilità con il trasporto pubblico, come condizione abilitante.

## Struttura del DSS

`Panoramica → Territorio → Domanda → Screening → Decisione → Sintesi`

- **Territorio**: i layer del gemello digitale, cioè ricettività, trasporto pubblico, attrattori, offerta esistente e contesto.
- **Domanda**: le geografie di STAY, MOVE, VISIT e ACCESS.
- **Screening**: il passaggio da 2.254 microaree a 347 candidate.
- **Decisione**: il ranking per scenario e la rete con numero di nodi e distanza minima modificabili. È possibile cercare un indirizzo e confrontare due microaree.

## Struttura del repository

```
app/            Applicazione Shiny (app.R) con i dati già elaborati che le servono
pipeline/       Script R della pipeline analitica
  P01–P07       preparazione delle fonti (da eseguire solo se cambiano i dati a monte)
  01–09         integrazione dei layer sulla griglia esagonale
  10–11D        master territoriale, modello decisionale, diagnostica
  99, 99B       confronto con la baseline dei risultati della tesi
  13            copia degli output della pipeline nell'app
```

## Come avviare l'app in locale

```r
install.packages(c("shiny", "bslib", "sf", "dplyr", "leaflet", "DT", "htmltools"))
shiny::runApp("app")
```

## Come rieseguire la pipeline

La pipeline usa due tipi di dati:

1. **Dati pubblici**, scaricabili dalle fonti elencate più sotto. Non sono inclusi nel repository per motivi di dimensione e di licenza.
2. **Dati costruiti dall'autrice**, inclusi nella cartella `data/curated/`:

| File | Contenuto |
|---|---|
| `fermate_prestia_comande_coordinate_QC.csv` | Fermate delle navette aeroportuali Prestia e Comandè, georeferenziate e controllate su OpenStreetMap e sulle indicazioni degli operatori, con livello di qualità della coordinata |
| `visit_correzioni_coordinate.csv` | Correzioni manuali delle coordinate di alcune destinazioni VISIT, verificate su OpenStreetMap |
| `competitors_palermo_verifica_supply_4.csv` | Offerta esistente di deposito bagagli a Palermo, verificata sui siti ufficiali degli operatori (settembre 2026) |

Dopo aver scaricato i dati pubblici nella cartella `data/raw/` e copiato lì anche i file di `data/curated/`, si esegue dalla radice del progetto:

```r
source("pipeline/00_run_all.R")
```

Pacchetti principali: `sf`, `dplyr`, `tidyr`, `readr`, `readxl`, `stringr`, `ggplot2`, `patchwork`, `scales`, `tidygeocoder`, `fuzzyjoin`.

## Fonti dati

- © OpenStreetMap contributors (ODbL), per i punti di interesse e gli attrattori
- ISTAT, per le basi territoriali e il censimento della popolazione per sezione
- Regione Siciliana, Osservatorio Turistico, per le strutture ricettive
- Comune di Palermo, per lo stradario e i numeri civici (ANNCSU) e per i dati sul turismo
- AMAT Palermo, per il GTFS del trasporto pubblico
- MEF, per i redditi IRPEF su base subcomunale
- Agenzia delle Entrate, per le quotazioni OMI (dati di contesto)
- Operatori di trasporto e di deposito bagagli, con l'offerta esistente verificata sui siti ufficiali (settembre 2026)

## Origine del lavoro

Il progetto nasce dalla tesi del **Master in Data Science per le Amministrazioni Pubbliche e Private, Università degli Studi di Palermo (a.a. 2025/26)**: *"Location Intelligence e marketing data-driven. Un approccio integrato a supporto delle decisioni di localizzazione di nuovi servizi urbani"*.

Le opinioni espresse e le scelte metodologiche sono personali dell'autrice e non impegnano l'Università degli Studi di Palermo né l'amministrazione di appartenenza.

## Licenza

- **Codice**: MIT (vedi `LICENSE`).
- **Dati elaborati in `app/data/` e dati costruiti in `data/curated/`**: derivano in parte da OpenStreetMap e sono quindi rilasciati con Open Database License (ODbL) 1.0, con attribuzione alle fonti elencate sopra (vedi `DATA_LICENSE.md`).

## Come citare

Palumbo, F. (2026). *Luoghi — Location Intelligence per nuovi servizi urbani (Palermo)*, v1.0 [Software]. Zenodo. https://doi.org/10.5281/zenodo.25059859

## Autrice

**Federica Palumbo**, dottore di ricerca in Management, specializzata in data science per la PA e location intelligence.
