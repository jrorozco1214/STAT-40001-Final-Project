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

eval_model = function(model, name) {
  summary(model)

  p = predict(model, type = "response")

  yhat = ifelse(p > 0.5, 1, 0)

  model |> print()
  summary(p) |> print()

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

  table(p > 0.5)
}