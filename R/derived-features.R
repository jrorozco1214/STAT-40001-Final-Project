source('R/utils2.R')

library(bigrquery)

QUERY_FILE  <- "sql/first-icu-stays.sql"
OUTPUT_FILE <- "tmp/first-icu-stays.csv"

df = fetch_bq_data("sql/first-icu-stays-all-.sql", "tmp/first-icu-stays-all.csv")

df2 = fetch_bq_data(QUERY_FILE, OUTPUT_FILE)

colnames(df)

colnames(df2)

res = find_correlated(df)
find_correlated(df2)

head(df)

model_30 = glm(
  mort_30d ~ . - mort_90d - mort_365d - subject_id - stay_id - sapsii_full,
  data=df2,
  family=binomial('logit')
)

model_90 = glm(
  mort_90d ~ . - mort_30d - mort_365d - subject_id - stay_id - sapsii_full,
  data=df2,
  family=binomial('logit')
)

model_365 = glm(
  mort_365d ~ . - mort_30d - mort_90d - subject_id - stay_id - sapsii_full,
  data=df2,
  family=binomial('logit')
)

eval_model(model_30, 'Died30')
eval_model(model_90, 'Died90')
eval_model(model_365, 'Died365')

#SOFA Sequential organ failure assement
#SAPS Simplifed Acute Physiology Score
#OASIS Oxford acute severity of illness score
#sofa living missing overlap
#sapsii full and sapsii no age are nearly the same variables and GCS is already included in it

model_30_new_correlations = glm(
  Died30 ~ sapsii_no_age + oasis_no_age + sofa_renal + sofa_cv + 
    sofa_liver + sofa_liver_missing + anchor_age,
  data = df,
  family = binomial('logit')
)

model_90_new_correlations = glm(
  Died90~sapsii_full + oasis_no_age + anchor_age + cu_Cardiac_Vascular_Intensive_Care_Unit_CVICU +
    `Minute Volume Alarm - High` + `Minute Volume Alarm - Low`,
  data = df,
  family = binomial('logit')
)

model_365_new_correlations = glm(
  Died90~sapsii_no_age + oasis_no_age + anchor_age + sofa_renal + sofa_cv + sofa_liver_missing + sofa_liver + `cu_Cardiac_Vascular_Intensive_Care_Unit_CVICU` +
    `cu_Medical_Intensive_Care_Unit_MICU`,
  data = df,
  family = binomial('logit')
)

eval_model(model_30_new_correlations, 'Died 30 New Correlations')
eval_model(model_90_new_correlations, 'Died 90 New Correlations')
