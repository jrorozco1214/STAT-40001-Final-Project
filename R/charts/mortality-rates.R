source('R/utils.R')

QUERY_FILE  <- "sql/first-icu-stays.sql"
OUTPUT_FILE <- "tmp/first-icu-stays.csv"

df = fetch_bq_data(QUERY_FILE, OUTPUT_FILE)

f = subset(df, gender == 'F')
m = subset(df, gender == 'M')

sum(f$mort_30d)

table(df$gender)

responses = c('mort_30d', 'mort_90d', 'mort_365d')

mr = rbind(
  f = colMeans(f[responses]) * 100,
  m = colMeans(m[responses]) * 100
)
colnames(mr) = c('<30', '<90', '<365')
mr = cbind(
  mr,
  "Survived 1 Year" = 100 - mr[,"<365"]
)
round(mr, 1)

dark_png(
  'mortality-rates-by-gender',
  {
    barplot(
      mr,
      main="N-day Mortality Rates",
      xlab="Days (not mutually exclusive)",
      ylab="Mortality Rate (%)",
      names=colnames(mr),
      col=c("red", "blue"),
      beside=T,
      legend=c("Female", "Male"),
      args.legend= list(x = "topleft")
    )
  }
)