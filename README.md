# OLA 3 – Den bedste forbrugertillidsindikator

PB i Dataanalyse, EK. R-kode til OLA 3.

## Hypotese

Mikrospørgsmål (husholdningens egen økonomi) forklarer forbruget bedre end makrospørgsmål (Danmarks økonomi).

## Data

Alle data hentes fra Danmarks Statistik med pakken `dkstat`:

- **FORV1**: Forbrugerforventningsundersøgelsen, månedlig fra 2000M01 (11 spørgsmål).
- **NKN1**: P.31 Husholdningernes forbrugsudgifter, 2020-priser, kædede værdier, sæsonkorrigeret.
- **DETA212**: Detailomsætningsindeks (kun ekstra tjek i opgave 3).

Opgave 5 henter vinddata fra **DMI's metObs API** (`https://opendataapi.dmi.dk/v2/metObs`, ingen API-nøgle) for Århus Syd (06074) og Anholt (06079).

Periode: 2000K1–2026K2.

## Filer

| Fil | Indhold | Figurer |
|---|---|---|
| `01_opgave1.R` | Pakker, data og opgave 1: kombinationer, R², mikroindikator | 1–6 |
| `02_opgave2.R` | Opgave 2: multipel regression, PCA, PLS, forudsigelse, DI 2016 | 7–13 |
| `03_opgave3.R` | Opgave 3: julehandel med logistisk regression og tidsbaseret test | 14 |
| `04_opgave4.R` | Opgave 4: stabilitet (81 perioder), tidsbaseret og streng test | 15–18 |
| `05_opgave5.R` | Opgave 5: stationsliste fra DMI's API, vindgraf med pile og vindrose for stormene i nov. 2022 og okt. 2023 | 20–23 |

## Sådan kører du koden

1. Installér pakkerne én gang:
   `install.packages(c("dkstat", "tidyr", "pls", "httr", "jsonlite", "ggplot2", "dplyr", "patchwork"))`
2. Sæt arbejdsmappen til denne mappe (i RStudio: Session → Set Working Directory → To Source File Location).
3. Kør den fil, du vil se, med Source with Echo (Ctrl+Shift+Enter). Filerne henter selv de tidligere opgaver med `source()`:
   - `02_opgave2.R` og `03_opgave3.R` kører først `01_opgave1.R`.
   - `04_opgave4.R` kører først `02_opgave2.R` (og dermed også opgave 1).
   - `05_opgave5.R` kører for sig selv.

NB: Opgave 4 kører 165.807 regressioner og tager et par minutter.

NB: Trin 36 i opgave 3 og 2026K4 i opgave 1.4 bygger kun på oktober 2026 (udgivet 22. oktober 2026).
