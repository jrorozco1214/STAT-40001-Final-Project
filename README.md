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

## TODO

This is where tasks we need to do will be added.

- Log model results for future reference
- Finish models
    - Detect constant features (features where every obseration has the same value)
    - Look for highly correlated values (`cor` or `corplot`)
    - Stepwise regression (`step(direction="both")`)
- Create PPT