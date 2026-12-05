source('R/utils.R')

QUERY_FILE  <- "sql/first-icu-stays.sql"
OUTPUT_FILE <- "tmp/first-icu-stays.csv"

df = fetch_bq_data(QUERY_FILE, OUTPUT_FILE)

colnames(df)

model_30 = glm(
  mort_30d ~ . - mort_90d - mort_365d - subject_id - stay_id - sapsii_full,
  data=df,
  family=binomial('logit')
)

model_90 = glm(
  mort_90d ~ . - mort_30d - mort_365d - subject_id - stay_id - sapsii_full,
  data=df,
  family=binomial('logit')
)

model_365 = glm(
  mort_365d ~ . - mort_30d - mort_90d - subject_id - stay_id - sapsii_full,
  data=df,
  family=binomial('logit')
)

eval_model(model_30, 'Died30')
eval_model(model_90, 'Died90')
eval_model(model_365, 'Died365')
