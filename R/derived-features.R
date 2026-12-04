# Fetch the first-ICU-stay cohort from BigQuery and save it as a CSV.
#
# Requires: install.packages(c("bigrquery", "readr"))
# The billing project is your own GCP project (queries against
# physionet-data are billed to it). Set it in .Renviron, e.g.
#   GCP_BILLING_PROJECT=my-project-id

library(bigrquery)
library(readr)

source('R/utils.R')

QUERY_FILE  <- "sql/first-icu-stays.sql"
OUTPUT_FILE <- "tmp/first-icu-stays.csv"

fetch_bq_data = function(query_filename, cache_filename) {
  billing_project <- Sys.getenv("GCP_BILLING_PROJECT")
  if (billing_project == "") {
    stop("Set GCP_BILLING_PROJECT to your Google Cloud project ID.")
  }

  # Opens a browser to sign in the first time; the token is cached afterwards.
  # Use the same Google account that has PhysioNet access.
  bq_auth()

  sql <- read_file(query_filename)

  job_table <- bq_project_query(billing_project, sql)
  cohort    <- bq_table_download(job_table)

  dir.create(dirname(cache_filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(cohort, cache_filename)

  cohort
}

if(!file.exists(OUTPUT_FILE)) {
  df = fetch_bq_data(QUERY_FILE, OUTPUT_FILE)
} else {
  df = read_csv(OUTPUT_FILE)
}

colnames(df)

model_30 = glm(
  mort_30d ~ . - mort_90d - mort_365d - subject_id - stay_id,
  data=df,
  family=binomial('logit')
)

model_90 = glm(
  mort_90d ~ . - mort_30d - mort_365d - subject_id - stay_id,
  data=df,
  family=binomial('logit')
)

model_365 = glm(
  mort_365d ~ . - mort_30d - mort_90d - subject_id - stay_id,
  data=df,
  family=binomial('logit')
)

eval_model(model_30, 'Died30')
eval_model(model_90, 'Died90')
eval_model(model_365, 'Died365')
