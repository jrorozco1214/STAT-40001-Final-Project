# Trim tmp/model-params.csv down to the stepwise and SAPS II baseline models
# (test rows, latest run of each) and write tmp/model-params-subset.csv.
# Drops the time/data/type/response/n_obs/AIC columns and any parameter no kept model uses.

params = read.csv('tmp/model-params.csv', check.names = FALSE)

keep_models = c('Died30_step', 'Died90_step', 'Died365_step',
                'Died30 SAPS II Baseline', 'Died90 SAPS II Baseline',
                'Died365 SAPS II Baseline')

params = subset(params, data == 'test' & name %in% keep_models)
# eval_model appends, so keep only the latest run of each model
params = params[order(params$time), ]
params = params[!duplicated(params$name, fromLast = TRUE), ]
params = params[match(keep_models, params$name), ]

params = params[, setdiff(names(params), c('time', 'data', 'type', 'response', 'n_obs', 'AIC'))]
params = params[, colSums(!is.na(params)) > 0]

# Transpose so predictors are rows and models are columns (fits a slide better),
# rounded to 4 significant digits
coefs = signif(t(as.matrix(params[, -1])), 4)
out = data.frame(predictor = rownames(coefs), coefs, check.names = FALSE)
names(out) = c('predictor', params$name)

write.csv(out, 'tmp/model-params-subset.csv', row.names = FALSE, na = '')
