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