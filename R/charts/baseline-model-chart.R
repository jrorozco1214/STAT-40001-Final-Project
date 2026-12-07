source('R/utils.R')
library(popbio)

draw_baseline_model_chart = function(train, response, timeframe) {
  dark_png(
    paste0('sapsii-', timeframe),
    {
      logi.hist.plot(
        main=paste0(timeframe, ' Mortaility by SAPS II Score'),
        xlab="SAPS II Score", 
        train$sapsii_full,
        train[[response]],
        boxp=FALSE,
        type="hist",
        col="#FFE600"
      )
    }
  )
}