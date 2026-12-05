source('R/utils.R')

# Load Data ####
QUERY_FILE  <- "sql/icu-stays-los.sql"
OUTPUT_FILE <- "tmp/icu-stays-los.csv"

df = fetch_bq_data(QUERY_FILE, OUTPUT_FILE)

# Group care units with fewer than 200 stays into "Other", then make the factor
counts = table(df$first_careunit)
rare   = names(counts[counts < 200])
df$first_careunit[df$first_careunit %in% rare] = "Other"
df$first_careunit = factor(df$first_careunit)

# Set Seed ####
set.seed(314159)

# Split data (by subject) ####
subject_ids = unique(df$subject_id)
subject_count = length(subject_ids)

train_size = round(subject_count * .7)
test_size = subject_count - train_size

train_ids = sample(subject_ids, train_size)

train_data = subset(df, subject_id %in% train_ids)
test_data = subset(df, !subject_id %in% train_ids)

# Scale feature columns ####
num_features = c(
  'n_prior_icu_stays',
  'sapsii_no_age',
  'oasis_no_age',
  'sofa_resp',
  'sofa_coag',
  'sofa_liver',
  'sofa_cv',
  'sofa_cns',
  'sofa_renal',
  'charlson_no_age',
  'admission_age'
)

features = c(
  num_features,
  'first_careunit'
)

# Scale numeric features ####
pp = preProcess(train_data[num_features], method = c("center", "scale"))
train_x = predict(pp, train_data[num_features])
test_x = predict(pp, test_data[num_features])

# One-hot encode care units ####
dv      <- dummyVars(~ first_careunit, data = train_data, fullRank = TRUE)
train_x <- cbind(train_x, predict(dv, train_data))
test_x  <- cbind(test_x,  predict(dv, test_data))

# Response variables ####
responses = c(
  'los_icu',
  'los_gt_7d'
)

# KNN regression model for LOS ####
train_y = train_data[[responses[1]]]
test_y = test_data[[responses[1]]]

reg_model = knnreg(x = train_x, y = log(train_data[[responses[1]]]), k = 25)
pred_days <- exp(predict(reg_model, test_x))
mae <- mean(abs(pred_days - test_data[[responses[1]]]))
mae

# Baseline for MAE: predict the training median for everyone
baseline_mae <- mean(abs(median(train_y) - test_y))
baseline_mae

# KNN regression model for LOS ####
library(class)
cl_pred = knn(
  train=train_x,
  test=test_x,
  cl=train_data[[responses[2]]],
  k = 51,
  prob=TRUE
)

vote_share = attr(cl_pred, "prob")
p_knn = ifelse(cl_pred == "1", vote_share, 1 - vote_share)

eval_predictions(p_knn, test_data[[responses[2]]], "los_gt_7d_knn")

colSums(is.na(train_x))[colSums(is.na(train_x)) > 0]
colSums(is.na(train_data[c(num_features, "first_careunit")]))

colSums(is.na(test_x))[colSums(is.na(test_x)) > 0]

f = reformulate(features, responses[[2]])

model = glm(
  f,
  data=train_data,
  family=binomial('logit')
)

eval_model(
  model,
  responses[[2]],
  test_data = test_data
)

summary(model)