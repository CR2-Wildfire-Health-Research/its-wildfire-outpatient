# Impact of the 2024 Valparaiso region megafire on private outpatient healthcare utilization in central Chile: An Interrupted Time Series analysis

> **Status:** unpublished manuscript. The citation and DOI will be added here upon publication.

Part of [CR2 Wildfire Health Research](https://github.com/CR2-Wildfire-Health-Research) · Study year: 2025

## Authors

Karla Yohannessen<sup>1,2,\*</sup>, Estela Blanco<sup>2,3</sup>, Ismael Bravo<sup>2,3,4,5</sup>, Francisca Vásquez-Estay<sup>1,2</sup>, Valentina Aguayo<sup>2,4,5</sup>, Nimsi Pastén F.<sup>1,2</sup>, Hernán Salgado<sup>6</sup>, Tarik Benmarhnia<sup>7,8</sup>

<sup>1</sup> Escuela de Salud Pública, Facultad de Medicina, Universidad de Chile, Santiago, Chile

<sup>2</sup> Center for Climate and Resilience Research (CR2), Santiago, Chile

<sup>3</sup> College UC y Escuela de Salud Pública, Pontificia Universidad Católica de Chile, Santiago, Chile

<sup>4</sup> Escuela de Gobierno, Pontificia Universidad Católica de Chile, Santiago, Chile

<sup>5</sup> Center for Surveillance, Epidemiology, and New Technologies for Emerging Infectious Threats (SENTINET), ANID, Santiago, Chile

<sup>6</sup> Sostenibilidad, Bupa Chile, Santiago, Chile

<sup>7</sup> Scripps Institution of Oceanography, University of California, San Diego, United States

<sup>8</sup> Inserm, University of Rennes, EHESP, Irset (Institut de Recherche en Santé, Environnement et Travail), UMR-S 1085, Rennes, France

<sup>\*</sup> Corresponding author: Karla Yohannessen (karla.yohannessen@uchile.cl)

## Overview

The February 2024 megafire in the Valparaíso Region (2–5 February) was the most destructive wildland–urban interface fire in Chile's history. This repository contains the R code of an interrupted time series study of its effect on scheduled outpatient medical consultations in a private healthcare network, in two zones:

- **Valparaíso Region (VR), direct impact zone:** one hospital center (VR-HC) and one outpatient medical center (VR-OMC) in the Viña del Mar conurbation.
- **Metropolitan Region (MR), smoke impact zone:** Santiago, about 100 km downwind, with hospital centers (MR-HC), high-complexity outpatient centers (≥ 50% of consultations in medical and surgical specialties) and standard outpatient centers.

**Data:** daily anonymized face-to-face scheduled consultations and their ICD-10 diagnoses, 2 January 2023 to 28 February 2025 (7,834,704 consultations). Telemedicine, imaging, laboratory and non-physician care were excluded.

**Outcomes:** total, adult and pediatric consultations (consultations of adult and pediatric specialties), and consultations with respiratory (ICD-10 chapter X) or circulatory (chapter IX) diagnoses (adult: 15 years or more, pediatric: 0–14 years).

**Model:** negative binomial regression for each series, with a linear trend, day of the week, month, a *pulse* indicator (days 0–6 after the event, acute effect) and a *post* indicator (days 0–30, sub-acute effect), with Newey-West standard errors (lag 7). Effects are reported as percent change and as the cumulative number of consultations against a counterfactual without the event. Structural zeros on non-operational days were filled and the remaining missing days were imputed with a quasi-Poisson GAM.

## Main results

- **Direct impact zone (Valparaíso):** consultations fell. Total consultations at the outpatient center dropped **16.1%** in the first 7 days (95% CI −26.8 to −3.7; about 321 fewer), and at the hospital center **12.9%** over 31 days (95% CI −22.0 to −2.7; about 788 fewer). Cardiovascular diagnoses at the outpatient center fell about **55%** in the first week and remained about **21%** lower over 31 days.
- **Smoke impact zone (Santiago):** outpatient centers had an acute surge. Respiratory diagnoses rose **34.2%** in high-complexity centers (95% CI 16.2 to 54.9) and **12.8%** in standard centers (95% CI 1.2 to 25.7; about 888 more) in the first 7 days, and adult consultations rose 3.6% in standard centers.
- Effects were mostly transient and differed by zone and type of center: physical disruption reduced care near the fire, while transported smoke increased demand downwind.

**Observed daily consultations and expected without the megafire**, by facility group and outcome. Points: observed counts; coloured line: model fit; dark dashed line: counterfactual without the megafire (days 0–30); bands: 95% CI only in the effect period.

<img src="results/figures/08_its/its_F1_consultations_counterfactual.png" width="100%">

**Percent change by term, facility group and outcome.** Filled point: the 95% CI excludes 0.

<img src="results/figures/08_its/its_F3_percent_change.png" width="800">

**Cumulative change over the first 7 and 31 days, by facility group and outcome.** Fitted minus expected counts without the megafire. Filled point: the 95% CI excludes 0.

<img src="results/figures/08_its/its_F4_cumulative_change.png" width="100%">

<details>
<summary><b>Interrupted time series: diagnoses, and one version per region</b></summary>

**Respiratory and cardiovascular diagnoses, all facility groups**

<img src="results/figures/08_its/its_F2_diagnoses_counterfactual.png" width="100%">

**Consultations, Valparaíso Region**

<img src="results/figures/08_its/its_F1_consultations_counterfactual_VR.png" width="800">

**Consultations, Metropolitan Region**

<img src="results/figures/08_its/its_F1_consultations_counterfactual_MR.png" width="100%">

**Diagnoses, Valparaíso Region**

<img src="results/figures/08_its/its_F2_diagnoses_counterfactual_VR.png" width="800">

**Diagnoses, Metropolitan Region**

<img src="results/figures/08_its/its_F2_diagnoses_counterfactual_MR.png" width="100%">

</details>

<details>
<summary><b>Descriptive analysis of the consultations and diagnoses (03)</b></summary>

**Consultations by year**

<img src="results/figures/03_descriptive-cases/cases_F1_year.png" width="800">

**Age and sex pyramid**

<img src="results/figures/03_descriptive-cases/cases_F2_age_sex_pyramid.png" width="800">

**Age distribution**

<img src="results/figures/03_descriptive-cases/cases_F3_age_distribution.png" width="800">

**Specialty groups**

<img src="results/figures/03_descriptive-cases/cases_F4_specialty.png" width="800">

**Health insurance**

<img src="results/figures/03_descriptive-cases/cases_F5_insurance.png" width="800">

**Region of residence**

<img src="results/figures/03_descriptive-cases/cases_F6_residence_region.png" width="800">

**ICD-10 chapters (respiratory and circulatory in red)**

<img src="results/figures/03_descriptive-cases/cases_F7_icd10_chapters.png" width="800">

**ICD-10 chapters by age group**

<img src="results/figures/03_descriptive-cases/cases_F8_icd10_age.png" width="800">

**Diagnoses per consultation**

<img src="results/figures/03_descriptive-cases/cases_F9_diagnoses_per_consultation.png" width="800">

**Respiratory and circulatory diagnoses by specialty**

<img src="results/figures/03_descriptive-cases/cases_F10_resp_circ_specialty.png" width="800">

</details>

<details>
<summary><b>Descriptive analysis of the daily counts (06)</b></summary>

**Daily consultations**

<img src="results/figures/06_descriptive-counts/counts_F1_consultations_daily_series.png" width="100%">

**Daily diagnoses**

<img src="results/figures/06_descriptive-counts/counts_F1_diagnoses_daily_series.png" width="100%">

**Daily consultations around the megafire**

<img src="results/figures/06_descriptive-counts/counts_F2_consultations_daily_series_zoom.png" width="100%">

**Daily diagnoses around the megafire**

<img src="results/figures/06_descriptive-counts/counts_F2_diagnoses_daily_series_zoom.png" width="100%">

**Mean daily consultations by time window**

<img src="results/figures/06_descriptive-counts/counts_F3_consultations_event_windows.png" width="100%">

**Mean daily diagnoses by time window**

<img src="results/figures/06_descriptive-counts/counts_F3_diagnoses_event_windows.png" width="100%">

**Mean daily consultations by day of the week**

<img src="results/figures/06_descriptive-counts/counts_F4_consultations_day_of_week.png" width="100%">

**Mean daily diagnoses by day of the week**

<img src="results/figures/06_descriptive-counts/counts_F4_diagnoses_day_of_week.png" width="100%">

**Mean daily consultations by month**

<img src="results/figures/06_descriptive-counts/counts_F5_consultations_monthly.png" width="100%">

**Mean daily diagnoses by month**

<img src="results/figures/06_descriptive-counts/counts_F5_diagnoses_monthly.png" width="100%">

**Distribution of daily consultations by year**

<img src="results/figures/06_descriptive-counts/counts_F6_yearly_distribution.png" width="100%">

**2023 and 2024 by month**

<img src="results/figures/06_descriptive-counts/counts_F7_month_2023_2024.png" width="100%">

**Consultations by specialty group, monthly**

<img src="results/figures/06_descriptive-counts/counts_F8_specialty_monthly.png" width="100%">

**Diagnoses by age group, monthly**

<img src="results/figures/06_descriptive-counts/counts_F9_diagnoses_age_monthly.png" width="100%">

</details>

## Paper figures

Made by `09_paper-figures-tables.R` (Figure 1 was made in QGIS).

**Figure 1. Study area**

<img src="results/figures/09_paper-figures-tables/Figure_1_study_area.png" width="800">

**Figure 2. Daily PM2.5, January and February 2024**

<img src="results/figures/09_paper-figures-tables/Figure_2.png" width="800">

**Figure 3. Observed and expected total consultations**

<img src="results/figures/09_paper-figures-tables/Figure_3.png" width="100%">

**Figure 4. Relative impacts by type of consultation and diagnosis**

<img src="results/figures/09_paper-figures-tables/Figure_4.png" width="100%">

**Figure S1. Adult and pediatric consultations**

<img src="results/figures/09_paper-figures-tables/Figure_S1.png" width="100%">

**Figure S2. Respiratory and circulatory diagnoses**

<img src="results/figures/09_paper-figures-tables/Figure_S2.png" width="100%">

## Repository structure

The analysis has two stages:

1. **From the patient-level records to the daily counts (01–04):** cleaning, descriptive analysis of the consultations and diagnoses, and construction of the daily counts by facility.
2. **From the daily counts to the ITS (05–08):** series by facility group, descriptive analysis of the daily counts, imputation of missing days and ITS models.
3. **Paper figures and tables (09):** built from the results of 03, 05, 07 and 08, plus the public PM2.5 series.

```text
its-wildfire-outpatient/
├── code/
│   ├── 00_settings.R             packages, folders, event date, labels, table and figure style
│   ├── 01_clean-valpo.R          cleaning of the Valparaíso records
│   ├── 02_clean-stgo.R           cleaning of the Santiago records and facility groups
│   ├── 03_descriptive-cases.R    descriptive tables and figures of the consultations and diagnoses
│   ├── 04_daily-counts.R         rebuilds the daily series of the paper from the cleaned records (check)
│   ├── 05_prepare-series.R       prepares the daily series of the paper: outcomes, facility groups, calendar
│   ├── 06_descriptive-counts.R   descriptive tables and figures of the daily counts
│   ├── 07_imputation.R           structural zeros and GAM imputation
│   ├── 08_its.R                  ITS models, tables and figures
│   ├── 09_paper-figures-tables.R figures and tables of the paper
│   └── functions/                data preparation (data_prep.R) and ITS model (its.R)
├── data/                         not shared, except the public PM2.5 series (see data/README.md)
│   ├── raw/
│   ├── processed/
│   └── output/
└── results/
    ├── tables/NN_<script>/       one folder per script (.csv; .docx are not tracked)
    └── figures/NN_<script>/
```

Each script starts with a header that describes its purpose, the scripts it requires, its inputs and its outputs. Tables and figures follow the style of the other repositories of the project: tables as CSV and Word (title, notes, bold when the 95% CI excludes the null value) and figures as PNG (400 dpi) with title, subtitle and notes, in English.

## Data

The data are records of a private healthcare network and contain confidential patient information, so they are not shared. The daily PM2.5 series of the National Air Quality Information System (SINCA) are public and are included in `data/raw/`. Facility and patient identifiers were anonymized before the analysis. See [`data/README.md`](data/README.md) for the files the code expects.

The study protocol and the secondary use of administrative data were approved by the Ethics Committee of the healthcare network.

## Reproducing the analysis

Install the packages:

```r
install.packages(c("data.table", "dplyr", "ggplot2", "lubridate", "purrr", "readr",
                   "readxl", "scales", "stringr", "tidyr", "tibble", "flextable", "officer", "magrittr",
                   "mgcv", "MASS", "sandwich", "webshot2", "patchwork"))
```

Open the R project at the repository root and run the scripts in order. With the patient-level records the whole pipeline runs; with only the daily count files (`valpo_cont.RData` and `stgo_cont.RData`), it starts at `05_prepare-series.R`. Running each script in its own R session (from a terminal) frees the memory between scripts:

```bash
for s in code/0[0-9]_*.R; do
  [ "$s" = "code/00_settings.R" ] && continue
  echo "=== $(date +%H:%M)  $s"
  Rscript -e "source('$s', encoding = 'UTF-8')" || break
done
```

`05_prepare-series.R` uses the daily series on which the paper was estimated (`data/raw/valpo_cont.RData` and `stgo_cont.RData`). `04_daily-counts.R` rebuilds them from the patient-level records and is used only if those files are missing. The rebuilt series are identical to the paper series except for 10 Santiago diagnoses on 7 days (none in the consultation series; 1 in the cardiovascular series).

## Outputs

| Script | Tables (`results/tables/`) | Figures (`results/figures/`) |
|---|---|---|
| `03_descriptive-cases.R` | `cases_T1_characteristics`: patients and consultations<br>`cases_T2_year`: consultations by year<br>`cases_T3_facilities`: facilities of each group<br>`cases_T4_residence_region`: region of residence by year<br>`cases_T5_residence_district`: districts of residence<br>`cases_T6_icd10_chapters`: diagnoses by ICD-10 chapter<br>`cases_T7_diagnoses_per_consultation`<br>`cases_T8_year_summary`: consultations, diagnoses and patients by year<br>`cases_T9_icd10_patients`: age, sex and patients by chapter | `cases_F1`: year<br>`cases_F2`: age and sex pyramid<br>`cases_F3`: age distribution<br>`cases_F4`: specialty groups<br>`cases_F5`: health insurance<br>`cases_F6`: region of residence<br>`cases_F7`: ICD-10 chapters<br>`cases_F8`: chapters by age group<br>`cases_F9`: diagnoses per consultation<br>`cases_F10`: respiratory and circulatory diagnoses by specialty |
| `06_descriptive-counts.R` | `counts_T1_series_summary`: summary of each series<br>`counts_T2_event_windows`: daily mean by window around the event<br>`counts_T3_day_of_week`: daily mean by day of the week | `counts_F1`: daily series<br>`counts_F2`: zoom around the event<br>`counts_F3`: mean by time window<br>`counts_F4`: day of the week<br>`counts_F5`: monthly mean<br>(F1–F5: one version for consultations and one for diagnoses)<br>`counts_F6`: distribution by year<br>`counts_F7`: 2023 and 2024 by month<br>`counts_F8`: specialty groups<br>`counts_F9`: diagnoses by age group |
| `07_imputation.R` | `missing_T1_missing_days`: structural zeros and GAM imputation by series<br>`imputation_summary.csv`: numeric version | |
| `08_its.R` | `its_T1_percent_change`: % change of the pulse and post terms<br>`its_T2_cumulative_change`: cumulative change over 7 and 31 days<br>`its_T3_model_summary`: days, mean, θ and Ljung-Box test<br>`its_estimates.csv`: all estimates, numeric (paper Tables S3–S5) | `its_F1`: observed and counterfactual, consultations<br>`its_F2`: observed and counterfactual, diagnoses<br>(F1 and F2: all groups, and one version per region, `_VR` and `_MR`)<br>`its_F3`: % change by term<br>`its_F4`: cumulative change over 7 and 31 days |
| `09_paper-figures-tables.R` | `Table_S1`: daily demand by center<br>`Table_S2`: characteristics of the consultations<br>`Table_S3`: impacts on total consultations<br>`Table_S4`: relative impacts by type<br>`Table_S5`: absolute impacts by type<br>`Table_S6`: days filled in the series | `Figure_1_study_area`: study area map (made in QGIS, static file)<br>`Figure_2`: daily PM2.5, January and February 2024<br>`Figure_3`: observed and expected total consultations<br>`Figure_4`: relative impacts by type<br>`Figure_S1`: adult and pediatric consultations<br>`Figure_S2`: respiratory and circulatory diagnoses |

Scripts 03, 06, 07, 08 and 09 also write one Word file with all their tables (`cases_tables.docx`, `counts_tables.docx`, `missing_tables.docx`, `its_tables.docx`, `paper_tables.docx`). Script 03 also saves `data/processed/03_paper_inputs.RData` (consultations by age group and characteristics by center), used by 09.

## Citation

The citation will be added upon publication.

## Funding

This work was supported by the Center for Climate and Resilience Research (CR2), funded by the Chilean Ministry of Education through the Actividades de Interés Nacional (AIN) program. EB acknowledges FONDECYT grant 11240322.

## License

The code is released under the [MIT License](LICENSE).
