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
eval_predictions = function(p, y, name, data_label = "test", cutoff = 0.5,
                            time = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "America/Chicago")) {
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
        time = time,
        data = data_label,
        cutoff = cutoff,
        AUROC = auc_ci[2],
        AUROC_lower = auc_ci[1],
        AUROC_upper = auc_ci[3]
      ),
      t(cm$overall),
      t(cm$byClass)   # Sensitivity, Specificity, etc.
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
# Append one row of model coefficients to a CSV: identifying columns first,
# then one column per predictor holding its beta. Models with different
# predictors are merged into the same file; a predictor a model doesn't use
# is left blank (NA) in that model's row.
record_model_params = function(model, name, data_label, time,
                               filename = './tmp/model-params.csv') {
  fam = family(model)
  new_row = cbind(
    data.frame(
      name     = name,
      time     = time,
      data     = data_label,
      type     = sprintf("%s(%s)", fam$family, fam$link),
      response = all.vars(formula(model))[1],
      n_obs    = nobs(model),
      AIC      = AIC(model),
      check.names = FALSE
    ),
    as.data.frame(t(coef(model)), check.names = FALSE)
  )

  if (file.exists(filename)) {
    existing = read.csv(filename, check.names = FALSE)
    # Line up the columns of the old rows and the new row, filling gaps with NA
    for (col in setdiff(names(new_row), names(existing))) existing[[col]] = NA
    for (col in setdiff(names(existing), names(new_row))) new_row[[col]] = NA
    out = rbind(existing, new_row[names(existing)])
  } else {
    out = new_row
  }

  write.csv(out, filename, row.names = FALSE, na = "")
  invisible(new_row)
}

eval_model = function(model, name, test_data = NULL, cutoff = 0.5) {
  summary(model) |> print()
  PseudoR2(model) |> print()

  time = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "America/Chicago")
  data_label = if (is.null(test_data)) "train" else "test"

  record_model_params(model, name, data_label, time)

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
    data_label = data_label,
    cutoff = cutoff,
    time = time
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

consolidate_rare_first_careunits = function(df) {
  counts <- table(df$first_careunit)
  rare   <- names(counts[counts < 100])
  df$first_careunit[df$first_careunit %in% rare] <- "Other"
  df$first_careunit = factor(df$first_careunit)
  df
}

factorize_demographics_columns = function(df) {
  df$insurance[is.na(df$insurance)] = 'Missing'
  df$insurance[df$insurance == 'No charge'] = 'Other'
  df$marital_status[is.na(df$marital_status)] = 'Missing'
  df$gender[is.na(df$gender)] = 'Missing'

  df$insurance = factor(df$insurance)
  df$marital_status = factor(df$marital_status)
  df$gender = factor(df$gender)

  df
}

split_data = function(df, train_fraction = 0.7, group_col = NULL, seed = 314159) {
  set.seed(seed)

  if(is.null(group_col)) {
    train_count = round(train_fraction * nrow(df))
    train_ids = sample(nrow(df), train_count)
    in_train = seq_len(nrow(df)) %in% train_ids
  } else {
    ids = unique(df[[group_col]])
    train_count = round(train_fraction * length(ids))
    train_ids = sample(ids, train_count)
    in_train = df[[group_col]] %in% train_ids
  }

  train_data = df[in_train,]
  test_data = df[!in_train,]
  
  list(
    train = train_data,
    test = test_data
  )
}

library(caret)

find_correlated <- function(
  df,
  threshold = 0.70,
  exclude   = c("stay_id", "subject_id", "hadm_id",
                "first_careunit", "last_careunit",
                "intime", "outtime", "intime_hour", "dod",
                "gender", "los", "days_survived"),
  outcomes  = c("Died30", "Died90", "Died365"),
  plot      = FALSE,
  top_n     = 10
) {
  # 1. Predictors only (numeric)
  X <- as.data.frame(df)
  X <- X[, !(names(X) %in% c(exclude, outcomes)), drop = FALSE]
  X <- X[, sapply(X, is.numeric), drop = FALSE]

  # 2. Alarm columns are NA when a stay had no alarm rows, so make them 0
  alarm_cols <- grep("Alarm", names(X), value = TRUE)
  X[alarm_cols][is.na(X[alarm_cols])] <- 0

  # 3. Drop constant columns
  X <- X[, sapply(X, function(x) sd(x, na.rm = TRUE) > 0), drop = FALSE]

  # 4. Correlation matrix
  cor_mat <- cor(X, use = "pairwise.complete.obs")

  # 5. Highly correlated pairs
  idx <- which(abs(cor_mat) > threshold & upper.tri(cor_mat), arr.ind = TRUE)
  pairs <- data.frame(
    var1 = rownames(cor_mat)[idx[, 1]],
    var2 = colnames(cor_mat)[idx[, 2]],
    r    = round(cor_mat[idx], 3)
  )
  pairs <- pairs[order(-abs(pairs$r)), ]
  rownames(pairs) <- NULL

  # 6. Columns caret suggests removing
  drop_names <- colnames(cor_mat)[findCorrelation(cor_mat, cutoff = threshold)]

  # 7. Correlation of each predictor with each outcome
  outcome_cor <- lapply(
    setNames(outcomes[outcomes %in% names(df)], outcomes[outcomes %in% names(df)]),
    function(o) {
      r <- sapply(X, function(x) cor(x, df[[o]], use = "pairwise.complete.obs"))
      r[order(-abs(r))]
    }
  )

  # 8. Print a summary
  cat("Predictors checked:", ncol(X), "\n")
  cat("Pairs with |r| >", threshold, ":", nrow(pairs), "\n\n")
  if (nrow(pairs) > 0) print(pairs)
  cat("\nSuggested columns to drop:\n")
  print(drop_names)
  for (o in names(outcome_cor)) {
    cat("\nTop", top_n, "correlations with", o, "\n")
    print(round(head(outcome_cor[[o]], top_n), 3))
  }

  # 9. Optional heatmap
  if (plot && nrow(pairs) > 0) {
    library(corrplot)
    keep <- unique(c(pairs$var1, pairs$var2))
    corrplot(cor_mat[keep, keep], method = "color", type = "upper",
             tl.cex = 0.6, tl.col = "black")
  }

  invisible(list(
    pairs       = pairs,
    drop        = drop_names,
    outcome_cor = outcome_cor,
    cor_mat     = cor_mat,
    reduced     = X[, !(names(X) %in% drop_names), drop = FALSE]
  ))
}

#Here is the stepwise function for regression
fit_step <- function(outcome, data) {
  full <- glm(reformulate(preds, response = outcome),
              data = data, family = binomial("logit"))
  step(full, direction = "both", trace = 0)
}

dark_png = function(filename, chart_codeblock) {
  path = file.path('tmp/', paste0(filename, '.png'))
  png(path, width = 10, height = 6, units = "in", res = 300, type = "cairo", bg="black")
  on.exit(dev.off())
  par(bg = "black",        # background of the whole figure
      col.axis = "white",  # numbers on the axes
      col.lab  = "white",  # axis labels
      col.main = "white",  # title
      col.sub  = "white",  # subtitle
      fg = "white",        # box, axis lines and tick marks
      cex.main = 2,        # title
      cex.lab  = 1.6,      # axis labels ("Year", y label)
      cex.axis = 1.4,      # tick labels (years, numbers)
      mar = c(5, 7, 4, 2) # more room on the left for larger y labels
  )
  chart_codeblock
  invisible(paste0('tmp/', filename))
}


#pie chart
makePieChart = function(df) {

  diedCount = sum(
  rowSums(df[, c("mort_30d", "mort_90d", "mort_365d")] == "1", na.rm = TRUE)
  )
  diedCount

  dim(df)

  survived = nrow(df) - diedCount
  survived

  piChartData = data.frame(
    category = c("PT's who passed", "PT's who survived"),
    value = c(diedCount, survived)
  )

  par(
    bg = "#000000",
    fg = "#FFFFFF",
    col = "#FFFFFF",
    col.main = "#FFFFFF",
    col.lab = "#FFFFFF",
    col.axis = "#FFFFFF",
    family = "sans",
    cex.main = 1.3,
    mar = c(2, 2, 4, 2)
  )

  pie(
    piChartData$value,
    labels = paste0(
      piChartData$category,
      " (",
      piChartData$value,
      ")"
    ),
    radius = 0.85,
    cex = 1.1,
    main = "Patient Mortality Distribution",
    col = c("#E83E8C", "#39D353"),
    border = "#151515",
    lwd = 2
  )

  # Restore default settings
  par(bg = "white", fg = "black", col = "black")
}

#Stack barplot
stackBarPlotSAPSScoresBuck = function(df) {

  # Get male patients
  males = subset(df, gender == "M")
  females = subset(df, gender == "F")

  # Age group labels
  ageLabels = c(
    "18-29", "30-39", "40-49", "50-59",
    "60-69", "70-79", "80-89", "90+"
  )

  # SAPS II score categories
  scoreLabels = c(
    "0-9", "10-19", "20-29",
    "30-39", "40-49", "50+"
  )

  # Convert columns to numeric
  males$admission_age = as.numeric(as.character(males$admission_age))
  males$sapsii_no_age = as.numeric(as.character(males$sapsii_no_age))

  females$admission_age = as.numeric(as.character(females$admission_age))
  females$sapsii_no_age = as.numeric(as.character(females$sapsii_no_age))

  # Group patients by age
  males$ageGroup = cut(
    males$admission_age,
    breaks = c(18, 30, 40, 50, 60, 70, 80, 90, Inf),
    labels = ageLabels,
    right = FALSE
  )

  females$ageGroup = cut(
    females$admission_age,
    breaks = c(18, 30, 40, 50, 60, 70, 80, 90, Inf),
    labels = ageLabels,
    right = FALSE
  )

  # Group SAPS II scores into ranges
  males$scoreGroup = cut(
    males$sapsii_no_age,
    breaks = c(-Inf, 10, 20, 30, 40, 50, Inf),
    labels = scoreLabels,
    right = FALSE
  )

  females$scoreGroup = cut(
    females$sapsii_no_age,
    breaks = c(-Inf, 10, 20, 30, 40, 50, Inf),
    labels = scoreLabels,
    right = FALSE
  )

  # Create frequency table
  frequencyTableMales = table(
    factor(males$ageGroup, levels = ageLabels),
    factor(males$scoreGroup, levels = scoreLabels)
  )

  frequencyTableFemales = table(
    factor(females$ageGroup, levels = ageLabels),
    factor(females$scoreGroup, levels = scoreLabels)
  )

  # Identify most frequent score range per age group
  prominentScoresMales = apply(
    frequencyTableMales,
    1,
    function(x) {
      if (sum(x) == 0) {
        return("No data")
      }
      scoreLabels[which.max(x)]
    }
  )

  prominentScoresFemales = apply(
    frequencyTableFemales,
    1,
    function(x) {
      if (sum(x) == 0) {
        return("No data")
      }
      scoreLabels[which.max(x)]
    }
  )

  # print(data.frame(
  #   AgeGroup = ageLabels,
  #   MostFrequentScoreRange = prominentScores
  # ))

  # Pure black background and white text

  # Create stacked bar plot
  maleStackedPlot = barPositions = barplot(
    t(frequencyTableMales),
    main = "SAPS II Score Distribution by Age Group (Males)",
    xlab = "Age Group",
    ylab = "Number of Patients",
    names.arg = ageLabels,
    col = rainbow(6),
    border = "#000000",
    legend.text = scoreLabels,
    args.legend = list(
      x = "topleft",
      title = "SAPS II Score Range",
      text.col = "#FFFFFF",
      title.col = "#FFFFFF",
      bg = "#000000",
      box.col = "#FFFFFF",
      cex = 0.8
    ),
    las = 1
  )

  femaleStackedPlot = barPositions = barplot(
    t(frequencyTableFemales),
    main = "SAPS II Score Distribution by Age Group (Females)",
    xlab = "Age Group",
    ylab = "Number of Patients",
    names.arg = ageLabels,
    col = rainbow(6),
    border = "#000000",
    legend.text = scoreLabels,
    args.legend = list(
      x = "topleft",
      title = "SAPS II Score Range",
      text.col = "#FFFFFF",
      title.col = "#FFFFFF",
      bg = "#000000",
      box.col = "#FFFFFF",
      cex = 0.8
    ),
    las = 1
  )
  dark_png("Male Stacked Plot", maleStackedPlot)
  dark_png("Female Stacked Plot", femaleStackedPlot)
}

#boxplot
genderSAPSBoxPlot = function(df) {
  # Separate male and female patients
  males = subset(df, gender == "M")
  females = subset(df, gender == "F")

  # Age group labels
  ageLabels = c(
    "18-29", "30-39", "40-49", "50-59",
    "60-69", "70-79", "80-89", "90+"
  )

  # Convert columns to numeric
  males$admission_age = as.numeric(as.character(males$admission_age))
  females$admission_age = as.numeric(as.character(females$admission_age))

  males$sapsii_no_age = as.numeric(as.character(males$sapsii_no_age))
  females$sapsii_no_age = as.numeric(as.character(females$sapsii_no_age))

  # Group males by age
  males$ageGroup = cut(
    males$admission_age,
    breaks = c(18, 30, 40, 50, 60, 70, 80, 90, Inf),
    labels = ageLabels,
    right = FALSE
  )

  # Group females by age
  females$ageGroup = cut(
    females$admission_age,
    breaks = c(18, 30, 40, 50, 60, 70, 80, 90, Inf),
    labels = ageLabels,
    right = FALSE
  )

  # Remove missing values
  males = subset(males, !is.na(ageGroup) & !is.na(sapsii_no_age))
  females = subset(females, !is.na(ageGroup) & !is.na(sapsii_no_age))



  # Male boxplot
  maleBoxPlot = boxplot(
    sapsii_no_age ~ ageGroup,
    data = males,
    main = "SAPS II Score Distribution by Age Group (Males)",
    xlab = "Age Group",
    ylab = "SAPS II Score",
    col = rainbow(8),
    outline = TRUE,
    las = 1,
    ylim = range(c(males$sapsii_no_age, females$sapsii_no_age), na.rm = TRUE)
  )

  # Female boxplot
  femaleBoxPlot = boxplot(
    sapsii_no_age ~ ageGroup,
    data = females,
    main = "SAPS II Score Distribution by Age Group (Females)",
    xlab = "Age Group",
    ylab = "SAPS II Score",
    col = rainbow(8),
    outline = TRUE,
    las = 1,
    ylim = range(c(males$sapsii_no_age, females$sapsii_no_age), na.rm = TRUE)
  )

  dark_png("Male Box Plot", maleBoxPlot)
  dark_png("Female Box Plot", femaleBoxPlot)
}

#making base line regression 
