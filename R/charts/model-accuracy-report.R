source('R/utils.R')

# Read and process data ####
df = read.csv('tmp/model-performance.csv')

timeframes = c(30, 90, 365)
types = c('Logistic Regression', 'SAPSII Baseline', 'Stepwise Regression', 'K-nearest Neighbors')

df = subset(df, data == 'test')
# Latest run of each model (eval_predictions appends, so older runs stay)
df = df[order(df$time), ]
df = df[!duplicated(df$name, fromLast = TRUE), ]
df$timeframe = rep(timeframes, times=4)
df$type = rep(types, each=3)

df = subset(df, type != 'Stepwise Regression')
types = types[types != 'Stepwise Regression']

# Chart one metric column of df by prediction window ####
plot_metric = function(metric, filename, ylab, main, legend_pos = "bottomleft") {
  dark_png(
    filename,
    {
      cols <- c("#39FF14",   # neon green
                "#FF10F0",   # hot pink
                "#FFE600")   # neon yellow
      par(mar = c(4.5, 4.5, 2.5, 0.5), mgp = c(2.5, 0.7, 0), tcl = -0.3)

      plot(NA, xlim = range(timeframes), ylim = range(df[[metric]]) + c(-0.02, 0.02),
          axes = FALSE, xlab = "Days after ICU admission", ylab = ylab,
          main = main)

      abline(h = pretty(df[[metric]]), col = "grey90")             # faint gridlines

      for (i in seq_along(types)) {
        d <- df[df$type == types[i], ]
        d <- d[order(d$timeframe), ]
        lines(d$timeframe, d[[metric]], col = cols[i], lwd = 3, type = "o", pch = 19)
      }

      axis(1, at = timeframes, lwd = 0, lwd.ticks = 1)
      axis(2, at = pretty(df[[metric]]), las = 0, lwd = 0, lwd.ticks = 1)
      box(bty = "l")

      legend(legend_pos, legend = types, col = cols, lwd = 3, pch = 19, bty = "n")
    }
  )
}

# Overall accuracy
plot_accuracy = function() {
  plot_metric('Accuracy', 'model-accuracy', 'Accuracy',
              'Model Accuracy by Prediction Window')
}

# Accuracy on the positive cases (patients who died) = sensitivity
plot_positive_accuracy = function() {
  plot_metric('Sensitivity', 'model-accuracy-positive', 'Sensitivity',
              'Accuracy on Deaths by Prediction Window', "topleft")
}

# Accuracy on the negative cases (patients who survived) = specificity
plot_negative_accuracy = function() {
  plot_metric('Specificity', 'model-accuracy-negative', 'Specificity',
              'Accuracy on Survivors by Prediction Window')
}

# Write charts to file ####
plot_accuracy()
plot_positive_accuracy()
plot_negative_accuracy()
