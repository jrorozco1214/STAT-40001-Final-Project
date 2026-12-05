read_data = function(file, module = c("icu", "hosp")) {
  module = match.arg(module)

  data_dir = Sys.getenv("DATA_DIR")
  if (data_dir == "") stop("DATA_DIR is not set. Add it to .Renviron and restart R.")

  path <- file.path(data_dir, module, paste0(file, ".csv"))
  if (!file.exists(path)) stop("File not found: ", path)

  read.csv(path)
}

library(caret)
library(DescTools)

eval_model = function(model, name, test_data = NULL, cutoff = 0.5) {
  summary(model) |> print()

  # Evaluate on test data if given, otherwise on the training data
  if (is.null(test_data)) {
  p = predict(model, type = "response")
    y = model$y
  } else {
    p = predict(model, newdata = test_data, type = "response")
    y = test_data[[name]]
  }

  yhat = ifelse(p > 0.5, 1, 0)

  model |> print()
  summary(p) |> print()
  range(p) |> print()

  cm = confusionMatrix(
    factor(yhat, levels = c(0, 1)),
    factor(model$y, levels = c(0, 1)),
    positive = "1",
    mode = "everything"
  )

  print(cm)

  range(p) |> print()

  PseudoR2(model) |> print()

  MODEL_PERFORMANCE_FILENAME = './tmp/model-performance.csv'

  write.table(
    cbind(
      data.frame(
        name = name,
        time = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "America/Chicago")
      ),
      t(cm$overall)
    ),
    MODEL_PERFORMANCE_FILENAME,
    sep       = ",",
    append    = TRUE,
    row.names = FALSE,
    col.names = !file.exists(MODEL_PERFORMANCE_FILENAME)
  )

  table(p > cutoff)
}

# Fetch the data from BigQuery and save it as a CSV.
#
# Requires: install.packages(c("bigrquery", "readr"))
# The billing project is your own GCP project (queries against
# physionet-data are billed to it). Set it in .Renviron, e.g.
#   GCP_BILLING_PROJECT=my-project-id
library(bigrquery)
library(readr)

fetch_bq_data = function(query_filename, cache_filename) {
  if(file.exists(OUTPUT_FILE)) {
    cohort = read_csv(OUTPUT_FILE)
    return(cohort)
  }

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