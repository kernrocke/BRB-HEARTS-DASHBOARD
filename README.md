# BRB HEARTS DASHBOARD


# HEARTS | Barbados — Hypertension Dashboard

![R](https://img.shields.io/badge/Language-R-blue?logo=r)
![Shiny](https://img.shields.io/badge/Framework-Shiny-brightgreen)
![Status](https://img.shields.io/badge/Status-Completed-success)
![License](https://img.shields.io/badge/License-MOHW%20Restricted-red)

A programme-level analytics dashboard built in R Shiny, styled after the WHO **HEARTS in the Americas** initiative, for monitoring hypertension control across polyclinics in Barbados. Developed in collaboration with the Barbados National Registry (BNR) and the Ministry of Health and Wellness (MOHW).

---

## Overview

This dashboard provides public health officials, clinicians, and programme managers with a dynamic, filterable view of hypertension programme performance across Barbados. Data is pre-loaded from routinely collected clinical records (Jan 2023 – Dec 2025) sourced from polyclinics via **MedData** (Health Medical Record Information Tool) and processed by the BNR.

---

## Repository Structure

```
brb_hearts_dashboard/
├── app.R
├── data/
│   ├── BRB_HTN_2023-2025.csv
│   └── Barbados_Parish.shp    (+ .dbf, .prj, .shx, etc.)
└── www/
    ├── flag_Barbados.svg
    ├── moh_logo.png
    ├── bnr_logo.png
    └── paho_logo.png
```

---

## Dashboard Tabs

| Tab | Description |
|-----|-------------|
| **Overview** | KPI summary cards, monthly encounter & BP trends, hypertension treatment cascade, and HEARTS performance gauge |
| **Coverage & Control** | Monthly control rate trend, control status breakdown, BP distributions (systolic & diastolic), and control rates by age group and gender |
| **Polyclinic Performance** | Facility-level scorecard (control rate + volume) and monthly control trends per polyclinic |
| **Parish View** | Control rate bar chart, interactive Leaflet choropleth map of patient volume by parish, and parish summary table |
| **Demographics** | Age-sex pyramid (5-year bands), age distribution violin plots (controlled vs uncontrolled), and clinic-type utilisation |
| **Patient Register** | Searchable, filterable row-level patient table with BP readings |

---

## Key Metrics

- **Unique patients** registered in the selected period
- **Total encounters** across all polyclinics
- **BP recording rate** — percentage of encounters with a valid BP reading
- **HTN control rate** — percentage of patients with BP < 140/90 mmHg

---

## Sidebar Filters

All tabs update dynamically based on:

- **Year** — All, 2023, 2024, or 2025
- **Month range** — slider covering months present in the data
- **Polyclinic** — filter to a specific facility
- **Parish** — filter by patient parish of residence
- **Gender** — All, Female, or Male

---

## Clinical Definitions

| Term | Definition |
|------|-----------|
| Hypertension | Systolic BP ≥ 140 mmHg **and** Diastolic BP ≥ 90 mmHg |
| Controlled Hypertension | Diagnosed hypertensive with BP < 140/90 mmHg |
| Uncontrolled Hypertension | Diagnosed hypertensive with systolic BP ≥ 140 **or** diastolic BP ≥ 90 |
| Isolated Systolic Hypertension | Systolic BP ≥ 140 **and** Diastolic BP < 90 |
| Isolated Diastolic Hypertension | Systolic BP < 140 **and** Diastolic BP ≥ 90 |

---

## Requirements

### R Packages

```r
install.packages(c("shiny", "shinydashboard", "shinyWidgets",
                   "dplyr", "ggplot2", "lubridate", "scales",
                   "DT", "tidyr", "readr", "sf", "leaflet", "viridis"))
```

> **Note:** The `sf` package requires system-level geospatial libraries.
> - **Ubuntu/Debian:** `sudo apt-get install libgdal-dev libgeos-dev libproj-dev`
> - **macOS (Homebrew):** `brew install gdal`

---

## Running Locally

1. **Clone the repository:**
   ```bash
   git clone https://github.com/<your-org>/<repo-name>.git
   cd <repo-name>/brb_hearts_dashboard
   ```

2. **Ensure data files are in place** inside the `data/` folder:
   - `BRB_HTN_2023-2025.csv`
   - `Barbados_Parish.shp` (plus all associated shapefile components)

3. **Launch the app:**
   ```r
   shiny::runApp("app.R")
   ```

---

## Input Data Format

The dashboard reads `data/BRB_HTN_2023-2025.csv` on startup. The file must contain the following columns:

| Column | Type | Description |
|--------|------|-------------|
| `patient_id` | character | Unique patient identifier |
| `encounter_id` | character | Unique encounter identifier |
| `nrn` | character | National Registration Number |
| `visit_month` | date | Visit date — supports `YYYY-MM-DD` or `DD/MM/YYYY` |
| `times_seen` | integer | Number of times patient was seen |
| `gender` | character | `"Male"` or `"Female"` |
| `birth_date` | date | Patient date of birth |
| `parish` | character | Parish of residence |
| `last_visited_polyclinic` | character | Most recent polyclinic visited |
| `last_visited_date` | date | Date of last polyclinic visit |
| `clinic_name` | character | Name of clinic |
| `visit_reason` | character | Reason for visit |
| `bp_encounter_id` | character | BP encounter identifier |
| `most_recent_bp_date` | date | Date of most recent BP reading |
| `most_recent_systoic` | double | Most recent systolic BP (mmHg); valid range: 70–300 |
| `most_recent_diasystoic` | double | Most recent diastolic BP (mmHg); valid range: 40–140 |
| `htn_controlled` | integer | Hypertension control flag (0 = No, 1 = Yes) |
| `diasystoic_controlled` | integer | Diastolic control flag (0/1) |
| `systolic_controlled` | integer | Systolic control flag (0/1) |

Both `YYYY-MM-DD` and `DD/MM/YYYY` date formats are supported and handled automatically. Out-of-range BP values are set to `NA` on load.

---

## Static Assets

Place the following image files in the `www/` folder:

| File | Usage |
|------|-------|
| `flag_Barbados.svg` | Dashboard header flag |
| `moh_logo.png` | Ministry of Health & Wellness — partner logo bar |
| `bnr_logo.png` | Barbados National Registry — partner logo bar |
| `paho_logo.png` | PAHO/WHO — partner logo bar |

---

## Authors

**Analyst:** Kern Rocke  
**Project:** Barbados National Registry (BNR)  
**Date Last Modified:** 06 March 2026

---

## Collaborators

- Ministry of Health and Wellness, Barbados
- Barbados National Registry
- Pan American Health Organization (PAHO) / WHO
- The George Alleyne Chronic Disease Research Centre
- The University of the West Indies, Cave Hill Campus, Barbados

---

## Citation

> Barbados Hypertension Dashboard. Barbados: Ministry of Health and Wellness, 2025. Available online: https://bnr-cdrc.shinyapps.io/BRBHTNDashboard/

---

## License & Permissions

© The Barbados Ministry of Health and Wellness 2025. All rights reserved.

Permission from MOHW is required for use of this dashboard. The MOHW and BNR logos may not be used in connection with any external use. For inquiries, contact:

- 📧 [info@health.gov.bb](mailto:info@health.gov.bb)
- 📧 [bnr@uwi.edu](mailto:bnr@uwi.edu)
