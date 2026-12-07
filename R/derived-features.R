source('R/utils.R')

library(class)

QUERY_FILE  <- "sql/first-icu-stays.sql"
OUTPUT_FILE <- "tmp/first-icu-stays.csv"

df = fetch_bq_data(QUERY_FILE, OUTPUT_FILE)
df = factorize_demographics_columns(df)

# Conslidate rare first careunits ####
# Somestimes very rare first care units only appear in the train or test
# splits, so we consolidate those into an 'Other' cagegory to prevent 
# this issue.
df = consolidate_rare_first_careunits(df)
table(df$first_careunit)

# Create train/test split based on subject_id ####
split = split_data(df, group_col = 'subject_id')
train = split$train
test = split$test

# Build the base models ####
model_30 = glm(
  mort_30d ~ . - mort_90d - mort_365d - subject_id - stay_id - sapsii_full,
  data=train,
  family=binomial('logit')
)

model_90 = glm(
  mort_90d ~ . - mort_30d - mort_365d - subject_id - stay_id - sapsii_full,
  data=train,
  family=binomial('logit')
)

model_365 = glm(
  mort_365d ~ . - mort_30d - mort_90d - subject_id - stay_id - sapsii_full,
  data=train,
  family=binomial('logit')
)

## Baseline models (SAPS II) ####
model_30_sapsii_baseline = glm(
  mort_30d ~ sapsii_full,
  data=train,
  family=binomial('logit')
)

model_90_sapsii_baseline = glm(
  mort_90d ~ sapsii_full,
  data=train,
  family=binomial('logit')
)

model_365_sapsii_baseline = glm(
  mort_365d ~ sapsii_full,
  data=train,
  family=binomial('logit')
)

# Evaluate the models ####
eval_model(model_30, 'Died30')
eval_model(model_30, 'Died30', test_data=test)
eval_model(model_90, 'Died90')
eval_model(model_90, 'Died90', test_data=test)
eval_model(model_365, 'Died365')
eval_model(model_365, 'Died365', test_data=test)

## Evaluate the baseline models ####
eval_model(model_30_sapsii_baseline, 'Died30 SAPS II Baseline', test_data=test)
eval_model(model_90_sapsii_baseline, 'Died90 SAPS II Baseline', test_data=test)
eval_model(model_365_sapsii_baseline, 'Died365 SAPS II Baseline', test_data=test)

# Stepwise regression ####
model_30_step = step(model_30, direction="both", trace=0)
model_90_step = step(model_90, direction="both", trace=0)
model_365_step = step(model_365, direction="both", trace=0)

# Features selected by stepwise AIC ####
formula(model_30_step)
formula(model_90_step)
formula(model_365_step)

# Stepwise ANOVA
model_30_step$anova #here will show the steps in which predictors were removed
model_365_step$anova
model_90_step$anova

# Evaluate the stepwise-optimized models ####
eval_model(model_30_step, "Died30_step")
eval_model(model_30_step, "Died30_step", test_data=test)
eval_model(model_90_step, "Died90_step")
eval_model(model_90_step, "Died90_step", test_data=test)
eval_model(model_365_step, "Died365_step")
eval_model(model_365_step, "Died365_step", test_data=test)

# K-nearest neighbors ####
num_features = c(
  'admission_age',
  'sapsii_no_age',
  'oasis_no_age',
  'sofa_resp',
  'sofa_coag',
  'sofa_liver',
  'sofa_cv',
  'sofa_cns',
  'sofa_renal',
  'sofa_resp_missing',
  'sofa_liver_missing',
  'charlson_no_age'
)

features = c(
  num_features,
  'first_careunit'
)

## Scale numeric features ####
pp = preProcess(train[num_features], method = c("center", "scale"))
train_x = predict(pp, train[num_features])
test_x = predict(pp, test[num_features])

## One-hot encode care units ####
dv = dummyVars(~ first_careunit, data = train, fullRank = TRUE)
train_x = cbind(train_x, predict(dv, train))
test_x = cbind(test_x,  predict(dv, test))

knn_mort = function(train_x, test_x, response, name) {
  cl_pred = knn(
    train=train_x,
    test=test_x,
    cl=train[[response]],
    k = 51,
    prob=TRUE
  )

  vote_share = attr(cl_pred, "prob")
  p_knn = ifelse(cl_pred == "1", vote_share, 1 - vote_share)

  eval_predictions(p_knn, test[[response]], name)
}

knn_mort(train_x, test_x, 'mort_30d', 'Died30 KNN')
knn_mort(train_x, test_x, 'mort_90d', 'Died90 KNN')
knn_mort(train_x, test_x, 'mort_365d', 'Died365 KNN')

# draw_baseline_model_chart(train, 'mort_30d', '30-day')
# draw_baseline_model_chart(train, 'mort_90d', '90-day')
# draw_baseline_model_chart(train, 'mort_365d', '365-day')
