# Health care costs are on the rise and advancements in medicine mean more people are surviving conditions that previously would have been fatal, resulting in increasing health care costs, especially for survivors of ICU stays. Length of stay (LOS) is one of the indicators of the cost of a trip to the ICU. Below is an exploration of the MIMIC IV (v3.1) data set that aims to uncover associations between LOS and demographic information of patients, care unit, time of admission, diagnoses, etc. It also explores 30-day, 90-day, and 1-year mortality rates for patients from the time of their first visit to the ICU

#pce = read.csv("./pce.csv", header=TRUE)
#head(pce)

#pce$date = paste(pce$date, "01", sep="-")

#head(pce)

#pce$date = as.Date(
  #pce$date,
  #format="%Y-%m-%d"
#)

#head(pce)

#plot(
  #pce$date,
  #pce$health_care_pce / pce$total_pce,
  #type="l",
  #main="Health Care Share of Personal Consumption Expenditures, 1959-2026",
  #ylab="Health Care Share of Personal Consumption Expenditures",
  #xlab="Time",
  #col="darkgreen"
#)

# load and measure data ####
df = read.csv("C:\\Users\\jerem\\Desktop\\icustays (1).csv")

mean(df$los, na.rm=T)

shapiro.test(sample(df$los, 5000))

dim(df)
colnames(df)
summary(df$los)

# remove data missing LOS ####
df_clean = df[!is.na(df$los),]
length(df$los) - length(df_clean$los)

# ICU Traffic ####
## intime by time of day ####
df$intime_hour = df$intime |>
  strsplit(" ") |>
  sapply(`[`, 2) |>
  strsplit(":") |>
  sapply(`[`, 1)

intime_hour_table = table(df$intime_hour)

{
  barplot(
    intime_hour_table,
    main="ICU Admissions by Hour of Day",
    xlab="Hour of Day",
    ylab="Frequency",
    col=c("lightblue")
  )
  box()
}

intime_hour_table

chisq.test(intime_hour_table)

## Outtime by time of day ####
df$outtime_hour = df$outtime |>
  strsplit(' ') |>
  sapply(`[`, 2) |>
  strsplit(':') |>
  sapply(`[`, 1)

outtime_hour_table = table(df$outtime_hour)
  
{
  barplot(
    outtime_hour_table,
    main="ICU outtime by Hour of Day",
    xlab="Hour of Day",
    ylab="Frequency",
    col="lightblue",
  )
  box()
}

outtime_hour_table

chisq.test(outtime_hour_table)

## ICU Traffic by Time of Day ####
{
  barplot(
    rbind(intime_hour_table, outtime_hour_table),
    main="ICU Traffic by Hour of Day",
    xlab="Hour of Day",
    ylab="Frequency",
    legend=c("intime", "outtime"),
    beside=T,
    col=c("purple", "orange")
  )
  box()
}

# Distribution of length of stay over the first 24 hours ####
{
  hist(
    df$los[df$los <= 24],
    main="Histogram of Lenght of Stay for First 24 Hours",
    xlab="Length of Stay (hours)",
    breaks=c(0:24),
    col=c("lightblue")
  )
  box()
}

# Full days in ICU ####
table(floor(df$los[df$los <= 30]))

hist(floor(df$los[df$los <= 30]), breaks=c(0:30))

# Load patient data ####
patients = read.csv("C:\\Users\\jerem\\Desktop\\patients.csv")

# head(patients)
colnames(patients)
dim(patients)

# Length of stay by gender ####
df = merge(
  df,
  patients[,c("subject_id", "gender", "anchor_age", "dod")],
  by="subject_id"
)

boxplot(
  df$los~df$gender,
  main="Length of Stay by Gender",
  xlab="Gender",
  ylab="Length of Stay",
  names=c("Female", "Male"),
  col=c("pink", "lightblue"),
  outline=FALSE
)

# A p-value (0.005546) less than 0.05 shows that the average length of stay for women is more than 3 hours shorter than that of men
t.test(
  df$los~df$gender,
  alt="less",
  mu=-0.125 # 1/8th of a day or 3 hours
)

# Length of stay by care unit ####
counts = table(df$first_careunit)
keepers = names(counts[counts >= 100])

releveant_care_units <- df |>
  subset(first_careunit %in% keepers)


medians <- releveant_care_units$los |>
  tapply(
    releveant_care_units$first_careunit, 
    median, 
    na.rm=TRUE
  ) |>
  sort(decreasing=T)

barplot(
  medians,
  main="Median Length of Stay by First Care Unit",
  sub="(Care Units with < 100 admissions excluded)",
  ylab="Median Lenght of Stay",
  xlab="First Care Unit",
  legend=names(medians),
  col=rainbow(20),
  names.arg=rep("", length(medians))
)

# Survival Rates ####
# 30-day, 90-day, and 1-year survival rates from first ICU admission

# get icu records for earliest admissions chronologically for each patient
first = df |>
  sort_by(~ subject_id + intime) |>
  subset(!duplicated(subject_id))

colnames(first)

cat("Discarding", nrow(df) - nrow(first), "repeat visits")

# Calculate the days survived
dim(first)
first$dod[0]
length(as.Date(first$dod))
length(as.numeric(as.Date(first$dod) - as.Date(first$intime)))
first$days_survived = as.numeric(as.Date(first$dod) - as.Date(first$intime))

# Drop all negative values
first = subset(first, days_survived >= 0 | is.na(days_survived))

# Create survival groups
first$survival_group = cut(
  ifelse(is.na(first$days_survived), 366, first$days_survived),
  breaks=c(0, 30, 90, 365, Inf),
  labels=c("<30", "<90", "<365", ">=365"),
  right = FALSE
)
sum(is.na(first$days_survived))

head(first)

#this is creating the table based on first
idGenderDodDaysSurvivedSurviaGroup = subset(first, select = c(subject_id, stay_id, gender, anchor_age, dod, days_survived, survival_group))

head(idGenderDodDaysSurvivedSurviaGroup)

idGenderDodDaysSurvivedSurviaGroup$survival_group = as.character(idGenderDodDaysSurvivedSurviaGroup$survival_group)

#this is a function for each of the cases the x == specificies which one to do 
determineRanges = function(dataset, x) {
  filterData = NULL
  if(x == 0) {
    
    filterData = subset(dataset, dataset$days_survived >= 30 | survival_group == "<90" | survival_group == "<365" | 
                            survival_group == ">=365")
  }else if(x == 1){
    
    filterData = subset(dataset, dataset$days_survived >= 90 | survival_group == "<365" | 
                            survival_group == ">=365")
  } else {
    
    filterData = subset(dataset, dataset$days_survived >= 365 |  
                            survival_group == ">=365")
  }
  
  return(filterData)
}


#typeof(genderGreater30$survival_group)

#all the patients that survied Greater30 days
genderGreater30 = determineRanges(idGenderDodDaysSurvivedSurviaGroup, 0)
head(genderGreater30)

#all the patients that survived Greater then 60 days
genderGreater90 = determineRanges(idGenderDodDaysSurvivedSurviaGroup, 1)

head(genderGreater90)
#all the patients that survived Greater then 365 days
genderGreater365 = determineRanges(idGenderDodDaysSurvivedSurviaGroup, 2)

#reading in the drugs
d_items = read.csv("C:\\Users\\jerem\\Desktop\\d_items.csv")
head(d_items)

#have to verify stay id to to get item id and mark the item that was used
#reading in the drugs
typeof(d_items$linksto)
medications = subset(d_items, linksto == "inputevents", select = c(itemid, label, linksto))
head(medications)


head(genderGreater30)

drugIds = d_items$itemid
head(drugIds)
stayIds = genderGreater30$stay_id

#created a table to to tick off what specific drugs each patient is taking
drugNStayIdsGreater30 = matrix(
  
  data = 0,
  nrow = length(drugIds),
  ncol = length(stayIds),
  dimnames = list(item_id = drugIds, stayIds)
)




#reading in ingredientsevents
library(data.table)
ingredientEvents = fread("C:\\Users\\jerem\\Desktop\\ingredientevents.csv", select = c("subject_id", "stay_id", "itemid")) 

head(ingredientEvents)

#table(ingredientEvents)

allItems = table(ingredientEvents$itemid)

result = sort(table(ingredientEvents$itemid), decreasing = TRUE) 

View(as.data.frame(result))
sort(allItems, decreasing = TRUE) #here is where i found the top 5 ingredients that were given out at the hospital

#add the item_ids and making them all 0
ingredIds = c(220490, 220363, 220364, 220454, 220395)
genderGreater30[ingredIds |> as.character()] <- 0

head(genderGreater30)

#this is only thing that I used AI for as this checks if the item id in the greater30 and stay id are in the ingredientevents to and assign 0 or 1 if their is a match
for (id in unique(ingredIds)) {
  genderGreater30[[as.character(id)]] <- 0
  
  genderGreater30[[as.character(id)]][
    genderGreater30$stay_id %in% ingredientEvents$stay_id[
      ingredientEvents$itemid == id
    ]
  ] <- 1
}

head(genderGreater30)

#adding a column of pt survived to have all ones
genderGreater30["PT_survived"] <- 1
head(genderGreater30)

#changing the column names to match with the item id
colnames(genderGreater30)[colnames(genderGreater30) == "220490"] <- "water"
colnames(genderGreater30)[colnames(genderGreater30) == "220363"] <- "calcium"
colnames(genderGreater30)[colnames(genderGreater30) == "220364"] <- "carbohydrates"
colnames(genderGreater30)[colnames(genderGreater30) == "220454"] <- "protein"
colnames(genderGreater30)[colnames(genderGreater30) == "220395"] <- "glucose"

head(genderGreater30)

copyOfGreater30 = genderGreater30

copyOfGreater30$days_survived[is.na(copyOfGreater30$days_survived)] <- 30

copyOfGreater30

head(first)

#finally logistic
greater30Model = glm(PT_survived~gender+anchor_age+water+calcium+carbohydrates+protein+glucose,data = genderGreater30, family = "binomial")
greater30Model
summary(greater30Model)
greater30Model = glm(PT_survived~gender+anchor_age,data = genderGreater30, family = "binomial")
summary(greater30Model)


get_survival_rates = function (g) {
  d = subset(first, gender == g)$days_survived
  lte30 = sum(!is.na(d) & d <= 30)
  lte30 / nrow(first)
  lte90 = sum(!is.na(d) & d <= 90)
  lte90 / nrow(first)
  lte365 = sum(!is.na(d) & d <= 365)
  lte365 / nrow(first)
  gt365 = sum(is.na(d) | d > 365)
  gt365 / nrow(first)
  
  head(lte30)
  return(c(lte30, lte90, lte365, gt365) * (100 / length(d)))
}

get_survival_rates = function () {
  d = subset(first)$days_survived
  lte30 = sum(!is.na(d) & d <= 30)
  lte30 / nrow(first)
  lte90 = sum(!is.na(d) & d <= 90)
  lte90 / nrow(first)
  lte365 = sum(!is.na(d) & d <= 365)
  lte365 / nrow(first)
  gt365 = sum(is.na(d) | d > 365)
  gt365 / nrow(first)
  head(lte30)
  return(c(lte30, lte90, lte365, gt365) * (100 / length(d)))
}

get_survival_rates()

f = get_survival_rates("F")
m = get_survival_rates("M")
{
  barplot(
    rbind(
      f,
      m
    ),
    main="N Day Survival Rates",
    xlab="Days (not mutually excusive)",
    ylab="Rate (%)",
    names=c("<=30", "<=90", "<=365", ">365"),
    col=c("pink", "lightblue"),
    beside=T,
    legend=c("Female", "Male")
  )
  box()
}

m = subset(first, gender == "M")
f = subset(first, gender == "F")

gender_prop_test = function(d) {
  f_count = nrow(f)
  m_count = nrow(m)
  
  prop.test(
    c(
      sum(f$days_survived <= d, na.rm=TRUE),
      sum(m$days_survived <= d, na.rm=TRUE)
    ), 
    c(f_count, m_count), 
    alt="greater"
  )
}

breaks = c(30, 90, 365) 

for(x in breaks) print(gender_prop_test(x))


# References ####
# Su, H., Fuentes, A. L., Chen, H., Malhotra, A., Gallo, L. C., Song, Y., Moore, R. C., & Kamdar, B. B. (2025). The Financial Impact of Post Intensive Care Syndrome. Critical care clinics, 41(1), 103–119. https://doi.org/10.1016/j.ccc.2024.08.003

# Bruyneel, A., Larcin, L., Martins, D., Van Den Bulcke, J., Leclercq, P., & Pirson, M. (2023). Cost comparisons and factors related to cost per stay in intensive care units in Belgium. BMC health services research, 23(1), 986. https://doi.org/10.1186/s12913-023-09926-2
