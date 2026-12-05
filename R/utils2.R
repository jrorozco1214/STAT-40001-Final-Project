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
library(pROC)

# Evaluate any binary classifier from its predicted probabilities and the
# true 0/1 labels. Works for glm, knn, xgboost, etc.
eval_predictions = function(p, y, name, data_label = "test", cutoff = 0.5) {
  yhat = ifelse(p > cutoff, 1, 0)

  summary(p) |> print()
  range(p) |> print()

  # AUROC with 95% CI (cutoff-free)
  roc_obj = roc(y, p, quiet = TRUE)
  auc_ci  = ci.auc(roc_obj)
  cat(sprintf("AUROC: %.3f (95%% CI %.3f-%.3f)\n", auc_ci[2], auc_ci[1], auc_ci[3]))

  cm = confusionMatrix(
    factor(yhat, levels = c(0, 1)),
    factor(y, levels = c(0, 1)),
    positive = "1",
    mode = "everything"
  )

  print(cm)

  MODEL_PERFORMANCE_FILENAME = './tmp/model-performance.csv'

  write.table(
    cbind(
      data.frame(
        name = name,
        time = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "America/Chicago"),
        data = data_label,
        cutoff = cutoff,
        AUROC = auc_ci[2],
        AUROC_lower = auc_ci[1],
        AUROC_upper = auc_ci[3]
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

# glm wrapper: prints the glm-specific output, then runs the shared evaluation.
# The outcome column is read from the model's formula, so `name` can be any label.
eval_model = function(model, name, test_data = NULL, cutoff = 0.5) {
  summary(model) |> print()
  PseudoR2(model) |> print()

  # Evaluate on test data if given, otherwise on the training data
  if (is.null(test_data)) {
    p = predict(model, type = "response")
    y = model$y
  } else {
    p = predict(model, newdata = test_data, type = "response")
    y = test_data[[all.vars(formula(model))[1]]]
  }

  eval_predictions(
    p, y, name,
    data_label = if (is.null(test_data)) "train" else "test",
    cutoff = cutoff
  )
}

# Fetch the data from BigQuery and save it as a CSV.
#
# Requires: install.packages(c("bigrquery", "readr"))
# The billing project is your own GCP project (queries against
# physionet-data are billed to it). Set it in .Renviron, e.g.
#   GCP_BILLING_PROJECT=my-project-id
#
# The cached CSV is only reused if it is NEWER than the .sql file.
# Editing the query automatically triggers a fresh download.
# Use refresh = TRUE to force a re-run regardless.
library(bigrquery)
library(readr)

fetch_bq_data = function(query_filename, cache_filename, refresh = FALSE) {
  cache_ok <- file.exists(cache_filename) &&
    file.mtime(cache_filename) > file.mtime(query_filename)

  if (cache_ok && !refresh) {
    return(read_csv(cache_filename, show_col_types = FALSE))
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
