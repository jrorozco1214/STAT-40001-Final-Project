source('./R/utils.R')
source('./R/dataPreprocessing.R')

library(caret)

eval_model = function(model, data) {
  summary(model)

  p <- predict(model, type = "response")

  yhat <- ifelse(p > 0.5, 1, 0)

  model |> print()
  summary(p) |> print()

  confusionMatrix(
    factor(yhat, levels = c(0, 1)),
    factor(data, levels = c(0, 1)),
    positive = "1",
    mode = "everything"
  ) |> print()

  range(p) |> print()

  table(p > 0.5)
}

#------------------JEREMY CODE--------------------

#this is creating the table based on first
first = getFirstStays()

idGenderDodDaysSurvivedSurviaGroup = subset(first, select = c(subject_id, stay_id, gender, anchor_age, dod, days_survived, survival_group))

head(idGenderDodDaysSurvivedSurviaGroup)

idGenderDodDaysSurvivedSurviaGroup$survival_group = as.character(idGenderDodDaysSurvivedSurviaGroup$survival_group)

idGenderDodDaysSurvivedSurviaGroup$days_survived


#reading in ingredientsevents
library(data.table)

ingredientEvents = fread(
  paste0(
    Sys.getenv('DATA_DIR'),
    '\\icu\\ingredientevents.csv'
  ),
  select = c("subject_id", "stay_id", "itemid")
)

head(ingredientEvents)

allItems = table(ingredientEvents$itemid)

result = sort(table(ingredientEvents$itemid), decreasing = TRUE) 

View(as.data.frame(result))
sort(allItems, decreasing = TRUE) #here is where i found the top 5 ingredients that were given out at the hospital

#add the item_ids
ingredIds = c(220490, 220363, 220364, 220454, 220395)

#function that will create a column of the top ingredIds and cross reference with the stay id and see if the patient took that specific thing or not as 1 or 0
assignPatientIngredients <- function(ingredIds, genderDaysSurvived) {
  genderDaysSurvived[ingredIds |> as.character()] <- 0
  
  for (id in unique(ingredIds)) {
    genderDaysSurvived[[as.character(id)]] <- 0
    
    genderDaysSurvived[[as.character(id)]][
      genderDaysSurvived$stay_id %in% ingredientEvents$stay_id[
        ingredientEvents$itemid == id
      ]
    ] <- 1
  }
  
  return(genderDaysSurvived)
}

#function call 
idGenderDodDaysSurvivedSurviaGroup = assignPatientIngredients(ingredIds, idGenderDodDaysSurvivedSurviaGroup)

head(idGenderDodDaysSurvivedSurviaGroup)

#made copy for each based on the master set
genderGreater30 = idGenderDodDaysSurvivedSurviaGroup
genderGreater90 = idGenderDodDaysSurvivedSurviaGroup
genderGreater365 = idGenderDodDaysSurvivedSurviaGroup

#adding a column of pt survived to have all ones that did or did not
genderGreater30["PT_survived"] = ifelse(genderGreater30$days_survived >= 30 | is.na(genderGreater30$days_survived), 1, 0)
head(genderGreater30)

genderGreater90["PT_survived"] = ifelse(genderGreater90$days_survived >= 90 | is.na(genderGreater90$days_survived), 1, 0)

genderGreater365["PT_survived"] = ifelse(genderGreater365$days_survived >= 365 | is.na(genderGreater365$days_survived), 1, 0)

#function that will change the item id's to what they are oringally
changeIngredIdsToNames <- function(dataSet) {
  
  colnames(dataSet)[colnames(dataSet) == "220490"] <- "water"
  colnames(dataSet)[colnames(dataSet) == "220363"] <- "calcium"
  colnames(dataSet)[colnames(dataSet) == "220364"] <- "carbohydrates"
  colnames(dataSet)[colnames(dataSet) == "220454"] <- "protein"
  colnames(dataSet)[colnames(dataSet) == "220395"] <- "glucose"
  
  return(dataSet)
}

genderGreater30 = changeIngredIdsToNames(genderGreater30)
genderGreater90 = changeIngredIdsToNames(genderGreater90)
genderGreater365 = changeIngredIdsToNames(genderGreater365)

table(genderGreater30$glucose)


#function to assign 365 to the NA's
assigned365ToNAS <- function(dataset) {
  
  dataset$days_survived[is.na(dataset$days_survived)] <- 365
  
  return(dataset)
}

#all the final datasets for genders that have survived the specific range of days
genderGreater30 = assigned365ToNAS(genderGreater30)
genderGreater90 = assigned365ToNAS(genderGreater90)
genderGreater365 = assigned365ToNAS(genderGreater365)

head(genderGreater30)

#fitting the model for overall of each 
#get the average age we have to split the genders if needed
greater30Model = glm(PT_survived~gender+anchor_age+water+calcium+carbohydrates+protein,data = genderGreater30, family = "binomial")
greater30Model
summary(greater30Model)


(exp(coef(greater30Model)["genderM"]) - 1) * 100
cat("Males have a 6% chance of surviviing past 30 days if everything is held constant
    Females have a 94% change of surviving past 30 days if everything is held constant")

greater90Model = glm(PT_survived~gender+anchor_age+water+calcium+carbohydrates+protein,data = genderGreater90, family = "binomial")
summary(greater90Model)

greater365Model = glm(PT_survived~gender+anchor_age+water+calcium+carbohydrates+protein,data = genderGreater365, family = "binomial")
summary(greater365Model)

regularModel = glm(PT_survived~gender+anchor_age, data = genderGreater30, family = "binomial")

library(DescTools)
PseudoR2(greater30Model)

PseudoR2(greater30Model, which = "all")

PseudoR2(regularModel)

#0.07 7% small improvement in explaining survival outcomes
#A pseudo-\(R^2\) of 0.07 suggests that the selected independent variables have limited explanatory power for predicting patient survival.

head(genderGreater30)

#exp(coef(greater30Model)["genderM"])
#For example, an odds ratio of 1.25 means males have 25% higher estimated odds of survival than females, holding the other predictors constant.

#splitting the genders for each one
maleGreater30 = genderGreater30[genderGreater30$gender == "M", ]
head(maleGreater30)

femaleGreater30 = genderGreater30[genderGreater30$gender == "F", ]
head(femaleGreater30)

maleGreater90 = genderGreater90[genderGreater90$gender == "M", ]
head(maleGreater90)

femaleGreater90 = genderGreater90[genderGreater90$gender == "F", ]
head(femaleGreater90)

maleGreater365 = genderGreater365[genderGreater365$gender == "M", ]
head(maleGreater365)

femaleGreater365 = genderGreater365[genderGreater365$gender == "F", ]
head(femaleGreater365)

#running the model for each one
#30
maleGreater30M = glm(PT_survived~anchor_age+water+calcium+carbohydrates+protein,data = maleGreater30, family = "binomial")
summary(maleGreater30M)
femaleGreater30M = glm(PT_survived~anchor_age+water+calcium+carbohydrates+protein,data = femaleGreater30, family = "binomial")
summary(femaleGreater30M)

#90
maleGreater90 = glm(PT_survived~anchor_age+water+calcium+carbohydrates+protein,data = maleGreater90, family = "binomial")
summary(maleGreater90)

femaleGreater90 = glm(PT_survived~anchor_age+water+calcium+carbohydrates+protein,data = femaleGreater90, family = "binomial")
summary(femaleGreater90)

#365
maleGreater365 = glm(PT_survived~anchor_age+water+calcium+carbohydrates+protein,data = maleGreater365, family = "binomial")
summary(maleGreater365)

femaleGreater365 = glm(PT_survived~anchor_age+water+calcium+carbohydrates+protein,data = femaleGreater365, family = "binomial")
summary(femaleGreater365)

#predicts with all the combinations
allCombinations <- expand.grid(
  water = c(0, 1),
  calcium = c(0, 1),
  carbohydrates = c(0, 1),
  protein = c(0, 1)
)
allCombinations$anchor_age = round(mean(genderGreater30$anchor_age))
allCombinations$gender = "M"

allCombinations$predictedSurvival <- predict(
  greater30Model,
  newdata = allCombinations,
  type = "response"
)

allCombinations <- allCombinations[
  order(allCombinations$predictedSurvival, decreasing = TRUE),
]

allCombinations

allCombinations$anchor_age = round(mean(genderGreater30$anchor_age))
allCombinations$gender = "F"

allCombinations$predictedSurvival <- predict(
  greater30Model,
  newdata = allCombinations,
  type = "response"
)

allCombinations <- allCombinations[
  order(allCombinations$predictedSurvival, decreasing = TRUE),
]

allCombinations

#there was a correlation with glucose and carbohydrates 

#------------------------------------------------------------------------



#-------new logistic regression model----------- only accounts for 17%

#--------------------------------------------------
# 1. Prepare the patient datasets
#--------------------------------------------------

groupData1Test <- subset(
  first,
  select = c(
    subject_id,
    stay_id,
    gender,
    anchor_age,
    dod,
    days_survived,
    survival_group
  )
)

groupData2Test <- subset(genderGreater30)


#--------------------------------------------------
# 2. Read the first 10 million rows of chartevents
#--------------------------------------------------

#--------------------Here is where the updates start-----------------------
library(arrow)
library(dplyr)
CHARTEVENTS_FILENAME = './tmp/chartevents.csv'

if(!file.exists(CHARTEVENTS_FILENAME)) {
  ds <- open_dataset(paste0(Sys.getenv('DATA_DIR'), "/icu/chartevents.csv"), format = "csv")   # arrow

  chartEvents = ds |>
    filter(itemid %in% allAlarmItems$itemid) |>
    filter(stay_id %in% first$stay_id) |>
    select(-subject_id, -hadm_id, -caregiver_id, -storetime) |>
    collect() |>
    group_by(stay_id, itemid) |>
    slice_min(charttime, n = 1, with_ties = FALSE) |>
    ungroup()

  write.csv(chartEvents, CHARTEVENTS_FILENAME, row.names=FALSE)
} else {
  chartEvents = read.csv(CHARTEVENTS_FILENAME)
}

counts <- table(
  stay_id = factor(chartEvents$stay_id),
  factor(
    chartEvents$itemid,
    levels=allAlarmItems$itemid,
    labels=allAlarmItems$label
  )
) |> 
  as.data.frame.matrix() |>
  tibble::rownames_to_column("stay_id")

df = merge(
  idGenderDodDaysSurvivedSurviaGroup,
  counts,
  by = 'stay_id'
)

table(df$survival_group)

head(df)

df[,'Died30'] = as.numeric(df$survival_group == "<30")
df[,'Died90'] = as.numeric(df$survival_group == "<90")
df[,'Died365'] = as.numeric(df$survival_group == "<365")

df[is.na(df$days_survived),'days_survived'] = 366



model = glm(
  Died30 ~ . - subject_id - gender - dod - days_survived - survival_group,
  data=df,
  family=binomial('logit')
)

eval_model(model, df$Died30)


#--------------------------------------------------
# 3. Create the patient mortality outcome
#--------------------------------------------------

groupDataset130Days <- idGenderDodDaysSurvivedSurviaGroup

groupDataset130Days$PT_Died <- ifelse(
  groupDataset130Days$days_survived >= 30 |
    is.na(groupDataset130Days$days_survived),
  0, 1
)

head(groupDataset130Days)


#--------------------------------------------------
# 4. Load the item dictionary
#--------------------------------------------------

d_items <- read_data('d_items')


#--------------------------------------------------
# 5. Identify the alarm item IDs
#--------------------------------------------------

#here is where we decide to pick out specific things that we would like to look at


allAlarmItems <- d_items[
  grepl(
    "alarm | gcs",
    d_items$label,
    ignore.case = TRUE
  ),
  c("itemid", "label", "category")
]

#this will get all alarms and gcs
allAlarmNGCSItems <- d_items[
  grepl(
    "alarm|GCS",
    d_items$label,
    ignore.case = TRUE
  ),
  c("itemid", "label", "category")
]

chartEventsOfInterest = d_items[
  grepl(
    "alarm|GCS|",
    d_items$label,
    ignore.case = TRUE
  ),
  c("itemid", "label", "category")
]



allAlarmItems <- allAlarmItems[order(allAlarmItems$label), ]
allAlarmNGCSItems <- allAlarmNGCSItems[order(allAlarmNGCSItems$label), ]
allGCS <- allGCS[order(allGCS), ]

allAlarmNGCSItems
allGCS

nrow(allAlarmItems)
head(allAlarmItems)


#------------------------------------------------

#--------------------------------------------------
# 6. Extract alarm events from chartevents
#--------------------------------------------------

alarmEvents <- firstMillion[
  firstMillion$itemid %in% allAlarmItems$itemid,
  c("stay_id", "itemid")
]

alarmEvents <- unique(alarmEvents)

alarmEvents[, recorded := 1L]


#--------------------------------------------------
# 7. Convert alarm events into a wide dataset
#--------------------------------------------------

alarmWide <- dcast(
  alarmEvents,
  stay_id ~ itemid,
  value.var = "recorded",
  fill = 0
)


#--------------------------------------------------
# 8. Merge alarm data with the patient dataset
#--------------------------------------------------

groupData1Test <- merge(
  groupData1Test,
  alarmWide,
  by = "stay_id",
  all.x = TRUE
)


#--------------------------------------------------
# 9. Create the alarm dataset
#--------------------------------------------------

alarmDataOnly <- groupData1Test


#--------------------------------------------------
# 10. Replace missing alarm indicators with zero
#--------------------------------------------------

alarmItemIDs <- c(
  "220046", "220047", "220056", "220058",
  "223751", "223752", "227537", "227538"
)

alarmDataOnly[, alarmItemIDs] <- lapply(
  alarmDataOnly[, alarmItemIDs, drop = FALSE],
  function(x) {
    x[is.na(x)] <- 0
    x
  }
)


#--------------------------------------------------
# 11. Rename alarm columns using their labels
#--------------------------------------------------

alarmLabels <- setNames(
  as.character(allAlarmItems$label),
  as.character(allAlarmItems$itemid)
)

names(alarmDataOnly) <- ifelse(
  names(alarmDataOnly) %in% names(alarmLabels),
  alarmLabels[names(alarmDataOnly)],
  names(alarmDataOnly)
)


#--------------------------------------------------
# 12. Identify the alarm columns
#--------------------------------------------------

alarmColumns <- names(alarmDataOnly)[
  grepl("Alarm", names(alarmDataOnly), ignore.case = TRUE)
]


#--------------------------------------------------
# 13. Attach the mortality outcome
#--------------------------------------------------

alarmDataOnly$PT_Died <- groupDataset130Days$PT_Died[
  match(
    paste(alarmDataOnly$stay_id, alarmDataOnly$subject_id),
    paste(groupDataset130Days$stay_id, groupDataset130Days$subject_id)
  )
]


#--------------------------------------------------
# 14. Check the final dataset
#--------------------------------------------------

# View the first few rows
head(alarmDataOnly)

# Check the dataset dimensions
dim(alarmDataOnly)

# Check the alarm columns
alarmColumns

# Count recorded alarms for each item
colSums(
  alarmDataOnly[, alarmColumns, drop = FALSE],
  na.rm = TRUE
)

# Count patients with no recorded alarms
sum(
  rowSums(
    alarmDataOnly[, alarmColumns, drop = FALSE],
    na.rm = TRUE
  ) == 0
)

# Check mortality outcome counts
table(alarmDataOnly$PT_Died, useNA = "ifany")

# Check for missing mortality outcomes
sum(is.na(alarmDataOnly$PT_Died))



#---------Logistic Regression----------

names(alarmDataOnly)

colSums(is.na(alarmDataOnly[, c(
  "Arterial Blood Pressure Alarm - Low",
  "Heart Rate Alarm - Low",
  "Non-Invasive Blood Pressure Alarm - High"
)]))

head(alarmDataOnly)

alarmDataOnlyModel <- glm(
  PT_Died ~ gender +
    anchor_age +
    `Heart rate Alarm - High` +
    `Arterial Blood Pressure Alarm - High` +
    `Arterial Blood Pressure Alarm - Low` +
    `Non-Invasive Blood Pressure Alarm - Low` +
    `ART Blood Pressure Alarm - Low` +
    `ART Blood Pressure Alarm - High`,
  data = alarmDataOnly,
  family = binomial
)

alarmDataOnlyModel

table(alarmDataOnly$PT_survived)

eval_model(alarmDataOnlyModel, alarmDataOnly$PT_Died)

alarmDataOnly$PT_Died


lapply(
  alarmDataOnly[, alarmColumns, drop = FALSE],
  table
)


alarmDataOnly$`Heart rate Alarm - High` ==
  alarmDataOnly$`Heart Rate Alarm - Low`

alarmDataOnly$`Non-Invasive Blood Pressure Alarm - High` ==
  alarmDataOnly$`Non-Invasive Blood Pressure Alarm - Low`

# Count how many rows match in each pair

sum(
  alarmDataOnly$`Heart rate Alarm - High` ==
    alarmDataOnly$`Heart Rate Alarm - Low`
)

sum(
  alarmDataOnly$`Non-Invasive Blood Pressure Alarm - High` ==
    alarmDataOnly$`Non-Invasive Blood Pressure Alarm - Low`
)

for (col in alarmColumns) {
  cat("\nAlarm:", col, "\n")
  
  print(
    table(
      alarmDataOnly[[col]],
      alarmDataOnly$PT_Died
    )
  )
}

# Check the number of unique values in each alarm column
sapply(
  alarmDataOnly[, alarmColumns, drop = FALSE],
  function(x) length(unique(x))
)

# Check whether the alarm pairs are identical
all(
  alarmDataOnly$`Heart rate Alarm - High` ==
    alarmDataOnly$`Heart Rate Alarm - Low`
)

all(
  alarmDataOnly$`Non-Invasive Blood Pressure Alarm - High` ==
    alarmDataOnly$`Non-Invasive Blood Pressure Alarm - Low`
)


#the accuary from the confusion matrix tells you 85% of the patients survived at least 30 days

#---------------------------------------------