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

  png("tmp/health_share.png", width = 10, height = 6, units = "in", res = 300, type = "cairo")
  par(bg = "black",        # background of the whole figure
      col.axis = "white",  # numbers on the axes
      col.lab  = "white",  # axis labels
      col.main = "white",  # title
      col.sub  = "white",  # subtitle
      fg = "white",        # box, axis lines and tick marks
      cex.main = 2,        # title
      cex.lab  = 1.6,      # axis labels ("Year", y label)
      cex.axis = 1.4,      # tick labels (years, numbers)
      mar = c(5, 7, 4, 2) # more room on the left for larger y labels
  )
  plot(x, y, type = "n", axes = FALSE, xlab = "Year", ylab = "Health Care Share of PCE", main="Health Care Share of PCE, 1959-2026")
  lines(x, y, lwd = 3, col="green")
  axis.Date(1, at = seq(as.Date("1960-01-01"), as.Date("2025-01-01"), by = "5 years"),
            format = "%Y", lwd = 0, lwd.ticks = 1)
  axis(2, lwd = 0, lwd.ticks=1)
  box(bty = "l", lwd = 1)  
  dev.off()
  return()
}

draw_pce_chart()
