source('./R/utils.R')
getFirstStays = function() {
  FIRSTSTAYS_FILENAME = './tmp/firststays.csv'

  if(file.exists(FIRSTSTAYS_FILENAME)) {
    return(read.csv(FIRSTSTAYS_FILENAME))
  }

  # Load ICU Stays data ####
  df = read_data('icustays')
  df = df[!is.na(df$los),]
  # Load d_items data ####
  d_items = read_data('d_items')
  # Load patients data ####
  patients = read_data('patients', 'hosp')

  # Get Intime Hours ####
  df$intime_hour = df$intime |>
    strsplit(" ") |>
    sapply(`[`, 2) |>
    strsplit(":") |>
    sapply(`[`, 1)

  # Merge with patients demographics info ####
  df = merge(
    df,
    patients[,c("subject_id", "gender", "anchor_age", "dod")],
    by="subject_id"
  )

  # Limit to first ICU stay ####
  df = df |>
    sort_by(~ subject_id + intime) |>
    subset(!duplicated(subject_id))

  df$days_survived = as.numeric(as.Date(df$dod) - as.Date(df$intime))

  df = subset(df, days_survived >= 0 | is.na(days_survived))

  # Account for NA values in days_survived
  df[is.na(df$days_survived),'days_survived'] = 366

  # Add survival groups ####
  df[,'Died30'] = as.numeric(df$days_survived < 30)
  df[,'Died90'] = as.numeric(df$days_survived < 90)
  df[,'Died365'] = as.numeric(df$days_survived < 365)

  # Chart Events ####
  library(arrow)
  library(dplyr)

  CHARTEVENTS_FILENAME = './tmp/chartevents.csv'

  # Items of Interest ####
  ## Alarm Items ####
  allAlarmItems <- d_items[
    grepl(
      "alarm",
      d_items$label,
      ignore.case = TRUE
    ),
    c("itemid", "label", "category")
  ]

  ## GCS Items ####
  allGCSItems <- d_items[
    grepl(
      "gcs",
      d_items$label,
      ignore.case = TRUE
    ),
    c("itemid", "label", "category")
  ]
  
  # Jeremey WIP
  # allAlarmItems <- allAlarmItems[order(allAlarmItems$label), ]
  # allAlarmNGCSItems <- allAlarmNGCSItems[order(allAlarmNGCSItems$label), ]
  # allGCS <- allGCS[order(allGCS), ]

  # allAlarmNGCSItems
  # allGCS

  # nrow(allAlarmItems)
  # head(allAlarmItems)

  ## All Items of Interest ####
  itemsOfInterest = rbind(
    allAlarmItems,
    allGCSItems
  )

  ## Load data ####
  if(!file.exists(CHARTEVENTS_FILENAME)) {
    ds <- open_dataset(paste0(Sys.getenv('DATA_DIR'), "/icu/chartevents.csv"), format = "csv")   # arrow

    chartEvents = ds |>
      filter(itemid %in% itemsOfInterest$itemid) |>
      filter(stay_id %in% df$stay_id) |>
      select(-subject_id, -hadm_id, -caregiver_id, -storetime) |>
      collect() |>
      group_by(stay_id, itemid) |>
      slice_min(charttime, n = 1, with_ties = FALSE) |>
      ungroup()

    write.csv(chartEvents, CHARTEVENTS_FILENAME, row.names=FALSE)
  } else {
    chartEvents = read.csv(CHARTEVENTS_FILENAME)
  }

  ## Add Feature Columns ####
  counts <- table(
    stay_id = factor(chartEvents$stay_id),
    factor(
      chartEvents$itemid,
      levels=itemsOfInterest$itemid,
      labels=itemsOfInterest$label
    )
  ) |> 
    as.data.frame.matrix() |>
    tibble::rownames_to_column("stay_id")

  df = merge(
    df,
    counts,
    by = 'stay_id'
  )

  # Ingredient Events ####
  INGREDIENTEVENTS_FILENAME = './tmp/ingredientevents.csv'

  if(!file.exists(INGREDIENTEVENTS_FILENAME)) {
    ds <- open_dataset(paste0(Sys.getenv('DATA_DIR'), "/icu/ingredientevents.csv"), format = "csv")
    
    ## Get top Items ####
    topItems = ds |>
      filter(stay_id %in% df$stay_id) |>
      distinct(stay_id, itemid) |>
      count(itemid, name = "n_stays") |>
      arrange(desc(n_stays)) |>
      head(10) |>
      collect() |>
      arrange(desc(n_stays))

    ## Load data ####
    ingredientEvents <- ds |>
      filter(stay_id %in% df$stay_id) |>
      filter(itemid %in% topItems$itemid) |>
      select(subject_id, stay_id, itemid, starttime) |>
      collect() |>
      left_join(d_items[, c("itemid", "label")], by = "itemid") |>
      group_by(stay_id, itemid) |>
      slice_min(starttime, n = 1, with_ties = FALSE) |>
      ungroup()

    write.csv(ingredientEvents, INGREDIENTEVENTS_FILENAME, row.names=FALSE)
  } else {
    ingredientEvents = read.csv(INGREDIENTEVENTS_FILENAME)
  }

  ## Add Feature Columns ####
  counts <- table(
    stay_id = factor(ingredientEvents$stay_id),
    factor(
      ingredientEvents$itemid,
      levels=ingredientEvents$itemid,
      labels=ingredientEvents$label
    )
  ) |> 
    as.data.frame.matrix() |>
    tibble::rownames_to_column("stay_id")

  df = merge(
    df,
    counts,
    by = 'stay_id'
  )
  
  write.csv(df, FIRSTSTAYS_FILENAME, row.names=FALSE)

  df
}
