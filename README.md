# STAT 50001 Final Project

## Setup

### Data directory (`.Renviron`)

The script reads the data location from the `DATA_DIR` environment variable. Before you run `project.R`, create a file named `.Renviron` in the project root that contains:

```
DATA_DIR=/path/to/mimic-iv
```

`.Renviron` is listed in `.gitignore` because each person's path is different. Do not commit it.

### Data layout

`DATA_DIR` must point to the root of the MIMIC-IV download, the folder that contains the `hosp/` and `icu/` module folders. Keep the folder structure as it comes from PhysioNet; do not move the files into a single folder. The script uses these files:

```
DATA_DIR/
├── hosp/
│   └── patients.csv
└── icu/
    ├── chartevents.csv
    ├── d_items.csv
    ├── icustays.csv
    └── ingredientevents.csv
```

### BigQuery (`R/derived-features.R`)

`R/derived-features.R` queries MIMIC-IV on BigQuery instead of reading the local CSVs. To set up access, follow the [MIMIC BigQuery instructions](https://mimic.mit.edu/docs/gettingstarted/cloud/bigquery.html). Then:

1. Install the packages: `install.packages(c("bigrquery", "readr"))`
2. Add your Google Cloud project ID to `.Renviron`. Queries are billed to this project.

   ```
   GCP_BILLING_PROJECT=my-project-id
   ```

3. On the first run, a browser window opens so you can sign in. Use the Google account that has PhysioNet access.

The query result is cached in `tmp/first-icu-stays.csv`. Delete that file to run the query again.

## TODO

This is where tasks we need to do will be added.

- Finish models
    - Look for highly correlated values (`cor` or `corplot`)
    - Stepwise regression (`step(direction="both")`)
- Create PPT

## Appendix

### Severity scores

These scores come from the MIMIC-IV derived tables on BigQuery (see `sql/first-icu-stays.sql`). Each one is calculated from data recorded during the first 24 hours of the ICU stay.

- **SOFA (Sequential Organ Failure Assessment):** rates the failure of six organ systems. Each system is scored from 0 (normal) to 4 (most severe): respiration, coagulation, liver, cardiovascular, central nervous system (based on the Glasgow Coma Scale, GCS) and renal. The data includes each system's score as its own column (`sofa_resp` … `sofa_renal`). When the inputs for a system were not measured, its score is 0.
- **SAPS II (Simplified Acute Physiology Score II):** a single score built from 17 variables: vital signs, lab values, GCS, chronic diseases, admission type and age. Higher scores mean a higher predicted risk of death in hospital.
- **OASIS (Oxford Acute Severity of Illness Score):** a simpler severity score built from 10 variables that do not need lab tests, such as vital signs, GCS, ventilation, urine output and age.
- **Charlson Comorbidity Index:** measures the burden of chronic disease from diagnosis codes. Unlike the others, it is calculated for the whole hospital admission, not the first ICU day.

Columns ending in `_no_age` have the score's age points removed, because age is already a separate predictor (`admission_age`).

### Notes on overlapping variables

- **`sofa_liver_missing`:** overlaps with `sofa_liver`. A missing liver score is recorded as 0, so every row flagged as missing also has `sofa_liver = 0`. The same applies to `sofa_resp_missing` and `sofa_resp`.
- **`sapsii_full` and `sapsii_no_age`:** nearly the same variable (they differ only by SAPS II's age points), so the models leave out `sapsii_full`. GCS is part of SAPS II and is also counted in OASIS and in SOFA's nervous system score (`sofa_cns`), so the same information appears in more than one score.