source('R/utils.R')

library(bigrquery)

QUERY_FILE  <- "sql/first-icu-stays.sql"
OUTPUT_FILE <- "tmp/first-icu-stays.csv"

df = fetch_bq_data(QUERY_FILE, OUTPUT_FILE)

colnames(df)

colnames(df)

#this is where you would do the train test split
#eval_model 

head(df)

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

#SOFA Sequential organ failure assement
#SAPS Simplifed Acute Physiology Score
#OASIS Oxford acute severity of illness score
#sofa living missing overlap
#sapsii full and sapsii no age are nearly the same variables and GCS is already included in it

#stepwise regression
drop_cols <- c("mort_30d", "mort_90d", "mort_365d", "subject_id", "stay_id", "sapsii_full")
preds <- setdiff(names(df), drop_cols)
preds

# complete cases so step() sees the same rows throughout
df_cc <- na.omit(df[, c("mort_30d", "mort_90d", "mort_365d", preds)])

model_30_step = fit_step("mort_30d", df_cc)
formula(model_30_step) #this will tell you teh final model formula and the predictors that survived the slection
model_30_step$anova #here will show the steps in which features were removed

eval_model(model_30_step, "Died30_step")

