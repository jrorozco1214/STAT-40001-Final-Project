source('R/utils.R')

# Odds-ratio dot plot for the full logistic regression models ####
# One row per predictor, one dot per prediction window (30/90/365 days),
# on a log scale with a reference line at OR = 1.
# Reads tmp/model-params.csv (written by eval_model) and writes
# tmp/odds-ratio-plot.png.
#
# Point estimates only: model-params.csv stores beta but not its standard
# error, so no confidence intervals are drawn.

params = read.csv('tmp/model-params.csv', check.names = FALSE)

models  = c('Died30', 'Died90', 'Died365')
windows = c('30 days', '90 days', '365 days')

# Latest test-data run of each model (eval_model appends, so older runs stay)
params = subset(params, data == 'test' & name %in% models)
params = params[order(params$time), ]
params = params[!duplicated(params$name, fromLast = TRUE), ]
params = params[match(models, params$name), ]

meta_cols = c('name', 'time', 'data', 'type', 'response', 'n_obs', 'AIC')
coef_cols = setdiff(names(params), c(meta_cols, '(Intercept)'))

# Predictors (rows) x models (columns); drop predictors none of these use
or = t(exp(as.matrix(params[, coef_cols])))
colnames(or) = models
or = or[rowSums(!is.na(or)) > 0, , drop = FALSE]

# Readable labels ####
# Reference levels (first alphabetically): care unit = CVICU,
# marital status = Divorced, insurance = Medicaid, gender = female.
pretty_label = function(x) {
  abbrev = function(s) ifelse(grepl('\\(', s), sub('.*\\((.*)\\).*', '\\1', s), s)
  title  = function(s) paste0(substr(s, 1, 1), tolower(substring(s, 2)))

  fixed = c(
    admission_age      = 'Age (per year)',
    genderM            = 'Male',
    sapsii_no_age      = 'SAPS II excl. age (per pt)',
    oasis_no_age       = 'OASIS excl. age (per pt)',
    charlson_no_age    = 'Charlson excl. age (per pt)',
    sofa_resp          = 'SOFA respiratory (per pt)',
    sofa_coag          = 'SOFA coagulation (per pt)',
    sofa_liver         = 'SOFA liver (per pt)',
    sofa_cv            = 'SOFA cardiovascular (per pt)',
    sofa_cns           = 'SOFA CNS (per pt)',
    sofa_renal         = 'SOFA renal (per pt)',
    sofa_resp_missing  = 'SOFA respiratory missing',
    sofa_liver_missing = 'SOFA liver missing'
  )

  out = ifelse(x %in% names(fixed), fixed[x], x)
  cu  = startsWith(x, 'first_careunit')
  ms  = startsWith(x, 'marital_status')
  ins = startsWith(x, 'insurance')
  out[cu]  = paste('Care unit:', abbrev(sub('^first_careunit', '', x[cu])))
  out[ms]  = paste('Marital:',   title(sub('^marital_status', '', x[ms])))
  out[ins] = paste('Insurance:', sub('^insurance', '', x[ins]))
  unname(out)
}

# Sort by 30-day odds ratio, largest effect at the top ####
or = or[order(or[, 'Died30']), , drop = FALSE]
labels = pretty_label(rownames(or))
y = seq_len(nrow(or))

# Write chart to file ####
dark_png(
  'odds-ratio-plot',
  {
    cols = c("#39FF14",   # neon green  - 30 days
             "#FF10F0",   # hot pink    - 90 days
             "#FFE600")   # neon yellow - 365 days
    pchs = c(19, 17, 15)  # circle / triangle / square: identity isn't color-only

    par(mar = c(4, 19, 3.5, 1), mgp = c(2.3, 0.6, 0), tcl = -0.3)

    xlim = range(or, na.rm = TRUE) * c(0.9, 1.1)
    ticks = c(0.5, 0.75, 1, 1.5, 2, 3, 5, 10, 15)
    ticks = ticks[ticks >= xlim[1] & ticks <= xlim[2]]

    plot(NA, xlim = xlim, ylim = c(0.5, nrow(or) + 0.5), log = 'x',
         axes = FALSE, xlab = 'Odds ratio (log scale)', ylab = '',
         main = 'Odds Ratios by Prediction Window', cex.main = 1.6, cex.lab = 1.1)

    abline(v = ticks, col = 'grey25')                       # faint gridlines
    abline(v = 1, col = 'grey70', lwd = 1.5, lty = 2)       # no-effect line

    # Thin connector showing how each effect moves across windows
    segments(apply(or, 1, min, na.rm = TRUE), y,
             apply(or, 1, max, na.rm = TRUE), y, col = 'grey45', lwd = 1)

    for (j in seq_along(models)) {
      points(or[, j], y, col = cols[j], pch = pchs[j], cex = 1.1)
    }

    axis(1, at = ticks, labels = ticks, lwd = 0, lwd.ticks = 1, cex.axis = 0.9)
    axis(2, at = y, labels = labels, las = 1, lwd = 0, cex.axis = 0.95)

    legend('bottomright', legend = windows, col = cols, pch = pchs,
           pt.cex = 1.2, bty = 'n', text.col = 'white', cex = 0.9,
           title = 'Prediction window', title.col = 'white')

    mtext('Reference levels: care unit = CVICU, marital = Divorced, insurance = Medicaid, sex = female',
          side = 3, line = 0.2, cex = 0.75, col = 'grey70')
  }
)
