source('R/utils.R')

# Read and process data ####
df = read.csv('tmp/model-performance.csv')

timeframes = c(30, 90, 365)
types = c('Logistic Regression', 'SAPSII Baseline', 'Stepwise Regression', 'K-nearest Neighbors')

df = subset(df, data == 'test')
df$timeframe = rep(timeframes, times=4)
df$type = rep(types, each=3)

df = subset(df, type != 'Stepwise Regression')
types = types[types != 'Stepwise Regression']

# Write chart to file ####
dark_png(
  'model-performance',
  {
    cols <- c("#39FF14",   # neon green
              "#FF10F0",   # hot pink
              "#FFE600")   # neon yellow
    par(mar = c(4.5, 4.5, 2.5, 0.5), mgp = c(2.5, 0.7, 0), tcl = -0.3)

    plot(NA, xlim = range(timeframes), ylim = range(df$AUROC) + c(-0.02, 0.02),
        axes = FALSE, xlab = "Days after ICU admission", ylab = "AUROC",
        main = "Model Performance by Prediction Window")

    abline(h = pretty(df$AUROC), col = "grey90")             # faint gridlines

    for (i in seq_along(types)) {
      d <- df[df$type == types[i], ]
      d <- d[order(d$timeframe), ]
      lines(d$timeframe, d$AUROC, col = cols[i], lwd = 3, type = "o", pch = 19)
    }

    axis(1, at = timeframes, lwd = 0, lwd.ticks = 1)
    axis(2, at = pretty(df$AUROC), las = 0, lwd = 0, lwd.ticks = 1)
    box(bty = "l")

    legend("bottomleft", legend = types, col = cols, lwd = 3, pch = 19, bty = "n")
  }
)