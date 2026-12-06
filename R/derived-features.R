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

#stepwise regression ###
drop_cols <- c("mort_30d", "mort_90d", "mort_365d", "subject_id", "stay_id", "sapsii_full")
preds <- setdiff(names(df), drop_cols)
preds

# complete cases so step() sees the same rows throughout
# did this just in case some were missing probably was not needed but it's fine
df_cc <- na.omit(df[, c("mort_30d", "mort_90d", "mort_365d", preds)]) 

#the mort_30d is the column
model_30_step = fit_step("mort_30d", df_cc)
model_90_step  <- fit_step("mort_90d",  df_cc)
model_365_step <- fit_step("mort_365d", df_cc)

#Model evalution ###
formula(model_30_step) #this will tell you teh final model formula and the predictors that survived the selection
model_30_step$anova #here will show the steps in which predictors were removed
eval_model(model_30_step, "Died30_step")

formula(model_90_step)
model_90_step$anova
eval_model(model_90_step, "Died90_step")

formula(model_365_step)
model_365_step$anova
eval_model(model_365_step, "Died365_step")

#train test split ###
#stuck wtih df_cc to just incase their were missing values
#since our model didnt really improve with teh step wise i will just do the regular evlation

#had an error and it told me do this before doing the split
counts <- table(df_cc$first_careunit)
rare   <- names(counts[counts < 100])   # adjust the threshold after looking at the table
df_cc$first_careunit[df_cc$first_careunit %in% rare] <- "Other"
table(df_cc$first_careunit)

#30 day mortiality
set.seed(42)
idx   <- createDataPartition(df_cc$mort_30d, p = 0.8, list = FALSE)
train <- df_cc[idx, ]
test  <- df_cc[-idx, ]

model_30_With_Split  <- glm(reformulate(preds, response = "mort_30d"),
                            data = train, family = binomial("logit"))
#90 day mortiality

model_90_With_Split  <- glm(reformulate(preds, response = "mort_90d"),
                            data = train, family = binomial("logit"))


#365 day mortiality
model_365_With_Split <- glm(reformulate(preds, response = "mort_365d"),
                            data = train, family = binomial("logit"))

#evaluating the model training performance
eval_model(model_30_With_Split,  "Died30 Training")
eval_model(model_90_With_Split,  "Died90 Training")
eval_model(model_365_With_Split, "Died365 Training")

#evaluting the model testing performance
eval_model(model_30_With_Split,  "Died30 Testing",  test_data = test)
eval_model(model_90_With_Split,  "Died90 Testing",  test_data = test)
eval_model(model_365_With_Split, "Died365 Testing", test_data = test)

