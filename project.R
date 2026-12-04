source('./R/utils.R')
source('./R/dataPreprocessing.R')

library(caret)
library(DescTools)

#--------------------------------------------------
# 0. Helper Functions ####
#--------------------------------------------------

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

#--------------------------------------------------
# 1. Load Data ####
#--------------------------------------------------

first = getFirstStays()


#--------------------------------------------------
# 2. Logistic Regression ####
#--------------------------------------------------

lr_model = function(response, data) {
  exclude = c(
    "stay_id", "subject_id", "hadm_id", "gender",
    "first_careunit", "last_careunit", "dod",
    "intime", "outtime","los", "intime_hour", 
    "days_survived", "Died30", "Died90", "Died365"
  )
  predictors = setdiff(names(data), exclude)

  f = reformulate(paste0("`", predictors, "`"), response = response)

  model = glm(
    f,
    data = data,
    family = binomial("logit")
  )

  eval_model(model, response)

  model
}

lr_model("Died30", first)
lr_model("Died90", first)
lr_model("Died365", first)

# male = subset(first, gender == "M")
# female = subset(first, gender == "F")

# lr_model("Died30", male)
# lr_model("Died90", male)
# lr_model("Died365", male)

# lr_model("Died30", female)
# lr_model("Died90", female)
# lr_model("Died365", female)