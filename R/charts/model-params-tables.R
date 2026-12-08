# Turn tmp/model-params.csv into two slide-ready tables, one column per model:
#   tmp/model-params-meta.csv  identifying info (type, response, n, AIC, time)
#   tmp/model-params-or.csv    odds ratios e^beta, one row per predictor
#
# The output is TAB-separated and unquoted, so you can open it in a text
# editor (or Excel), copy everything and paste it straight into a
# PowerPoint table: each tab goes to a new cell, each line to a new row.

params = read.csv('tmp/model-params.csv', check.names = FALSE)

# Only the rows evaluated on the test data, and only the latest run of each
# model (eval_model appends, so older runs of the same model stay in the file)
params = subset(params, data == 'test')
params = params[order(params$time), ]
params = params[!duplicated(params$name, fromLast = TRUE), ]

meta_cols  = c('name', 'time', 'data', 'type', 'response', 'n_obs', 'AIC')
coef_cols  = setdiff(names(params), meta_cols)
# Drop predictors that only older runs used (blank in every remaining model)
coef_cols  = coef_cols[colSums(!is.na(params[coef_cols])) > 0]

write_ppt_table = function(df, filename) {
  write.table(df, filename, sep = '\t', quote = FALSE,
              row.names = FALSE, na = '')
}

# Meta table ####
meta = params[, c('type', 'response', 'n_obs', 'AIC', 'time')]
meta$AIC = round(meta$AIC, 1)
meta_t = data.frame(field = names(meta), t(meta), check.names = FALSE)
names(meta_t) = c('field', params$name)
write_ppt_table(meta_t, 'tmp/model-params-meta.csv')

# Odds ratio table ####
or = signif(exp(as.matrix(params[, coef_cols])), 4)
or_t = data.frame(predictor = coef_cols, t(or), check.names = FALSE)
names(or_t) = c('predictor', params$name)
write_ppt_table(or_t, 'tmp/model-params-or.csv')
