source('./R/utils.R')
source('./R/dataPreprocessing.R')

#--------------------------------------------------
# 1. Load Data ####
#--------------------------------------------------

first = getFirstStays()

head(first)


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