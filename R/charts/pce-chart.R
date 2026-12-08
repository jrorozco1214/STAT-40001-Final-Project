source('R/utils.R')

draw_pce_chart = function() {
  df = read.csv('data/pce2.csv', skip=4, na.string="---",header=TRUE)
  df = head(df, 134)
  df[[2]] = trimws(df[[2]])
  rownames(df) = df[[2]]
  df = df[-(1:2)]
  df = as.data.frame(t(df))
  rownames(df) = seq(1:nrow(df))
  df$year = 1929:2025

  x = df$year
  y = df$Hospitals12 / df$`Personal consumption expenditures`

  dark_png(
    'pce-chart',
    {
      plot(x, y, type = "n", axes = FALSE, xlab = "Year", ylab = "Health Care Share of PCE", main="Health Care Share of PCE, 1929-2026")
      lines(x, y, lwd = 3, col="green")
      axis(1, at = seq(1930, 2025, by = 5), lwd = 0, lwd.ticks = 1)
      axis(2, lwd = 0, lwd.ticks=1)
      box(bty = "l", lwd = 1)  
    }
  )
}

draw_pce_chart()
