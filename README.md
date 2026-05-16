# Corruption Risk Patterns in Rail Baltica Procurement
### Insights from EDZL data

**Authors:** Paula Biša & Daniel Navarro
**Course:** DOPP5673 — Public Procurement Corruption and Analytics
**Institution:** Central European University
**Instructor:** Mihaly Fazekas
**Date:** December 2025

[**View the full presentation deck →**](docs/corruption_presentation_rail_baltika.pdf)

---

This repository contains the replication code and data for a CEU course project
analyzing corruption-risk patterns in the public procurement of **Eiropas
Dzelzceļa līnijas (EDZL)**, the Latvian national implementer of the Rail Baltica
high-speed rail project. Using TED-style procurement data for Latvia
(2018–2023), we calculate a Corruption Risk Index (CRI) and compare EDZL's
contracting behavior against the rest of the Latvian market.

## Table of contents

- [1. Problem statement](#1-problem-statement)
- [2. Research question and methodology](#2-research-question-and-methodology)
- [3. Data description](#3-data-description)
- [4. Corruption risk indicators](#4-corruption-risk-indicators)
- [5. Findings](#5-findings)
- [6. Further investigations](#6-further-investigations)
- [7. Replication](#7-replication)
- [8. Repository structure](#8-repository-structure)

---

## 1. Problem statement

Rail Baltica is a flagship cross-border infrastructure project connecting
Helsinki, Tallinn, Pärnu, Riga, Kaunas, Vilnius and Warsaw. As of late 2025 the
project has experienced major budget and schedule overruns:

| | Original plan | Current outlook |
|---|---|---|
| **Total cost** | €5.8 billion | €15.3 billion |
| **Completion** | 2025 | 2030 (Latvia reportedly slipping to 2035) |

Recent press coverage (BNN, RailTech, LETA) points to secret deadlines, rising
costs and €1bn of EU funding at risk for the Latvian segment. Public-procurement
data offers an independent, contract-level lens on whether governance practices
inside the implementing companies are part of the story.

The project's governance involves a central coordinator (RB Rail) and three
national implementers, each reporting to a national ministry:

- **Eiropas Dzelzceļa līnijas (EDZL)** — Latvia, under the Ministry of Transport
- **Rail Baltic Estonia** — Estonia, under the Ministry of Climate
- **LTG Infra** — Lithuania, under the Ministry of Transport and Communication

This project focuses on **EDZL**.

## 2. Research question and methodology

> **To what extent does procurement data from 2018–2023 reveal potential
> corruption risks in the practices of the Latvian Rail Baltica implementer
> (EDZL)?**

The approach is mixed-methods:

- **Quantitative.** R-based procurement analytics on Latvian TED-style data.
  Five contract-level red flags are constructed, each validated via logistic
  regressions controlling for contract value, buyer type, supply type, year,
  market (CPV-2) and buyer location, and then aggregated into a Corruption Risk
  Index (CRI). EDZL contracts are compared against the rest of the Latvian
  market.
- **Qualitative.** Contextual analysis of governance, press reporting and
  market structure to interpret quantitative anomalies.

## 3. Data description

**EDZL contracts, 2018–2023:**

- **77** tenders
- **675** contracts
- **€1.8 billion** total contract value

Spending rises sharply with peaks in 2019, 2020 and 2022 (€474–655M / year).
Most lots are **AWARDED** (655 of 679); only a handful are CANCELLED or
PREAWARDED. Spending by procedure type is dominated by **OPEN** procedures, with
**NEGOTIATED\_WITH\_PUBLICATION** the second largest, and almost no
NEGOTIATED\_WITHOUT\_PUBLICATION or RESTRICTED procedures.

**Market mix.** EDZL's tender count is concentrated in **CPV 70 — Real Estate
Services (60%)**, while its spending is concentrated in
**CPV 71 — Architectural, construction, engineering and inspection services
(39%)**, **CPV 70 (33%)** and **CPV 45 — Construction work (25%)**. The
country-level benchmark is more spread out across the same markets, with **CPV
45** dominating.

**Top suppliers by total contract value (selected):**

| # | Supplier | Total final price (EUR) | # contracts |
|---|---|---:|---:|
| 1 | swietelsky ag | 473,922,300 | 3 |
| 2 | SIA latvijasmernieks.lv | 262,740,000 | 175 |
| 3 | SIA metrum | 217,350,000 | 140 |
| 4 | italferr spa | 141,567,183 | 2 |
| 5 | SIA ventmetrs | 127,945,000 | 84 |
| 6 | ingeniería y economía del transporte SA | 65,416,000 | 8 |
| 7 | SIA ernst & young baltic | 57,239,000 | 7 |

The unusual combination of *very high cumulative value* and *very high number of
contracts* for the two Latvian topography firms (**latvijasmernieks.lv** and
**metrum**) is one of the key signals the analysis flags for follow-up.

## 4. Corruption risk indicators

Five indicators are constructed, validated and combined into the CRI:

1. **Procedure type** — non-open procedures vs. open as reference.
2. **Single-bidder tender** — `lot_bidsCount == 1`.
3. **Submission period** — short windows between call for tender and bid deadline.
4. **Decision period** — short windows between bid deadline and award/contract date.
5. **Spending concentration (bidder share)** — share of a buyer's annual
   spending captured by a single supplier (filtered to buyers with ≥3 contracts/year).

Each indicator goes through the same validation pipeline:

1. **Flagging regression** — regress single-bidding on the indicator
   (categorical / quantile-binned) plus controls.
2. **Risky-category coding** — assign `1` (high risk), `0.5` (medium risk where
   relevant) and `0` (low risk); missing kept as `9` in the regression
   variant and `NA` in the CRI variant.
3. **Validation regression** — confirm the binary/risk-coded variant remains a
   significant predictor of single-bidding controlling for previously-validated
   indicators and the standard control set.
4. **CRI** — average of the five `corr_*_cri` variables per contract; supplier-level
   averages computed for bidders with more than 10 contracts.

## 5. Findings

> **There is no clear indication of EDZL contracts having unusually high
> corruption risk overall.** The implementer behaves mostly within — and in
> places below — the expected boundaries of the Latvian market.

The submission-period and decision-period distributions for EDZL are tight
around 30 days (submission) and ~180 days (decision), consistent with regulated
procedure. CRI scores for EDZL contracts cluster near zero, with a secondary
mode around 0.2 driven mostly by the **submission-period** component, and are
on the whole *lower* density at higher CRI values than the country-wide
distribution.

> **There are slight indications of preferences and over-budgeting on
> topographic services** that warrant follow-up: a small number of Latvian
> topography suppliers receive a large share of EDZL contracts and total
> spending, and one of them has the second-highest mean CRI in the
> contract-frequency-filtered supplier panel.

## 6. Further investigations

1. **Examine the unusually high contract values awarded to the two topography
   companies** (latvijasmernieks.lv, metrum). A combined risk framework
   (SRI / TRI / PCI) can help test whether the prominence reflects legitimate
   market need or potential capture.
2. **Run the same pipeline for Lithuania (LTG Infra) and Estonia (RBE)** to
   compare risk patterns across all three Rail Baltica implementers.
3. **Explain cost overruns and delays through deeper qualitative inquiry** —
   interviews, audit reports, media analysis — to determine whether deviations
   stem from project complexity, governance weaknesses or potential corruption.

## 7. Replication

### Requirements

- R 4.2+ (tested with R 4.3)
- The R packages listed at the top of `R/01_data_exploration_rail_baltica.R`
  (tidyverse, data.table, naniar, statar, lubridate, broom, gridExtra,
  cowplot, scales, huxtable, estimatr, lmtest, sandwich, benford.analysis,
  foreign, readr, stringr).
- ~2 GB free disk if you want to rebuild the country-level data from raw TED
  exports.

### Steps

1. Clone the repo and open `rail_baltika_corruption.Rproj` (or set the working
   directory to the repo root).
2. Open `R/01_data_exploration_rail_baltica.R`.
3. Run the script top-to-bottom. The pre-processed dataset is already shipped
   in `data/processed/market_level_data.RData`, so the analysis runs without
   the raw country data. The data-import block at the top of the script is
   kept (commented-out) for transparency, in case you want to rebuild the
   processed file from the raw LV yearly CSVs.

The script writes figures to:

- `figures/pre-validation_figures/` — descriptive plots & missingness diagnostics
- `figures/mid-validation_figures/` — submission/decision-period histograms by risk bucket
- `figures/post-validation_figures/` — CRI histograms, indicator trends, stacked CRI
- `figures/presentation_figures/` — versions used in the final deck

### Reproducing from raw data (optional)

If you want to rebuild `market_level_data.RData`:

1. Drop the raw TED yearly LV CSVs into `data/raw/` named
   `data-lv-<YEAR>.csv` (covering 2018–2023; the script tolerates 2013–2026).
2. Uncomment the "Loading Data from all years", "Cleaning the Country Data to
   the Markets where EDZL Participates", "Filter the Buyer to EDZL",
   "Duplicated values" and "Deduplicate by key" blocks in **section I — Data
   import**.
3. Re-run from the top.

The raw CSVs are not included here because of size and licensing; obtain them
from the relevant national publication portal.

## 8. Repository structure

```
rail_baltika_corruption/
├── README.md
├── R/
│   ├── 01_data_exploration_rail_baltica.R   # Main pipeline (sections I–VIII)
│   └── utility_functions.R                  # extract_reg_summary, check_id_quality_df, …
├── data/
│   ├── raw/
│   │   └── cri_definitions.csv              # Indicator field reference
│   └── processed/
│       ├── HR_data_RailBaltica_filtered.RData
│       ├── HR_data_RailBaltica_filtered.csv
│       └── market_level_data.RData          # Main analysis dataset
├── figures/
│   ├── pre-validation_figures/
│   ├── mid-validation_figures/
│   ├── post-validation_figures/
│   └── presentation_figures/
├── tables/
└── docs/
    └── corruption_presentation_rail_baltika.pdf   # Final presentation
```

## Acknowledgements

Indicator definitions and validation methodology follow the GTI / Government
Transparency Institute approach taught in the CEU DOPP5673 course (Fazekas et
al.). See `docs/corruption_presentation_rail_baltika.pdf` for the full slide
deck.
