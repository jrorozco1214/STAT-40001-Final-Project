source('./R/utils.R')

getFirstStays = function() {
  df = read_data('icustays')

  df_clean = df[!is.na(df$los),]

  df$intime_hour = df$intime |>
    strsplit(" ") |>
    sapply(`[`, 2) |>
    strsplit(":") |>
    sapply(`[`, 1)

  patients = read_data('patients', 'hosp')

  df = merge(
    df,
    patients[,c("subject_id", "gender", "anchor_age", "dod")],
    by="subject_id"
  )

  first = df |>
    sort_by(~ subject_id + intime) |>
    subset(!duplicated(subject_id))

  first$days_survived = as.numeric(as.Date(first$dod) - as.Date(first$intime))

  first = subset(first, days_survived >= 0 | is.na(days_survived))

  first$survival_group = cut(
    ifelse(is.na(first$days_survived), 366, first$days_survived),
    breaks=c(0, 30, 90, 365, Inf),
    labels=c("<30", "<90", "<365", ">=365"),
    right = FALSE
  )

  first
}