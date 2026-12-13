# Stage 03: check the fitted runs created or loaded by 02_fit.R.
# Uses hb_runs, hb_predictors, hb_main_settings, and Data_hb_train.
# It does not estimate a new model.
# Modern R-hat/ESS checks are additions to the supplied lecture example.
# References: https://mc-stan.org/posterior/reference/rhat.html
# https://mc-stan.org/posterior/reference/draws_summary.html

if (!requireNamespace("posterior", quietly = TRUE)) {
  stop("Install posterior first: install.packages('posterior')")
}

n_chains <- length(hb_runs)
n_predictors <- length(hb_predictors)
respondent_ids <- names(Data_hb_train$lgtdata)
n_respondents <- length(Data_hb_train$lgtdata)
price_index <- match("price100", hb_predictors)
if (n_chains < 2L || n_predictors < 1L || is.na(price_index) ||
    length(respondent_ids) != n_respondents || anyDuplicated(respondent_ids)) {
  stop("Check the run list, predictor names, and respondent ID mapping.")
}

model_dimensions <- lapply(hb_runs, function(fit) dim(fit$betadraw))
if (!all(vapply(model_dimensions, function(d) {
  identical(d, model_dimensions[[1]]) &&
    length(d) == 3L && d[1] == n_respondents && d[2] == n_predictors
}, logical(1)))) {
  stop("The three coefficient arrays must have matching dimensions.")
}

n_stored <- model_dimensions[[1]][3]
stored_iterations <- seq_len(n_stored) * hb_main_settings$keep
initial_cutoff <- 6000L
retained_index <- which(stored_iterations > initial_cutoff)
if (length(retained_index) < 20L) {
  stop("Too few draws remain after the current initial cutoff.")
}

# Diagnostic scope:
# - all population-mean coefficients (normal hierarchy, ncomp = 1, no Z);
# - each sampled respondent's price coefficient;
# - the sample SD of price coefficients at each draw;
# - training log-likelihood.
# Other individual feature coefficients and all covariance entries are not
# exhaustively screened by this script. Passing these checks does not prove
# model validity, predictive accuracy, or convergence of every parameter.

diagnostic_names <- c(
  paste0("population_mean__", hb_predictors),
  paste0("individual_price__", respondent_ids),
  "sample_price_sd", "training_log_likelihood"
)
diagnostic_array <- array(
  NA_real_,
  dim = c(length(retained_index), n_chains, length(diagnostic_names)),
  dimnames = list(NULL, NULL, diagnostic_names)
)

for (j in seq_len(n_chains)) {
  cat("Reading stored draws from run", j, "of", n_chains, "\n")
  fit <- hb_runs[[j]]
  if (!is.null(fit$SignRes) && any(fit$SignRes != 0)) {
    stop("This script expects the current unrestricted model, without sign restrictions.")
  }
  if (length(fit$nmix$compdraw) != n_stored ||
      length(fit$loglike) != n_stored) {
    stop("A run's stored draws and log-likelihood have different lengths.")
  }
  if (!all(vapply(fit$nmix$compdraw[retained_index], function(comp) {
    length(comp) == 1L && length(comp[[1]]$mu) == n_predictors
  }, logical(1)))) {
    stop("This check expects the professor's ncomp = 1 specification.")
  }

  population_means <- t(vapply(
    fit$nmix$compdraw[retained_index],
    function(comp) as.numeric(comp[[1]]$mu),
    numeric(n_predictors)
  ))
  individual_prices <- t(matrix(
    fit$betadraw[, price_index, retained_index, drop = FALSE],
    nrow = n_respondents,
    ncol = length(retained_index)
  ))
  diagnostic_array[, j, ] <- cbind(
    population_means,
    individual_prices,
    apply(individual_prices, 1, stats::sd),
    as.numeric(fit$loglike)[retained_index]
  )
}
if (any(!is.finite(diagnostic_array))) {
  stop("Non-finite stored values were found; inspect the saved model draws.")
}

cat("Computing summaries and convergence diagnostics from existing draws...\n")
diagnostic_draws <- posterior::as_draws_array(diagnostic_array)
hb_diagnostics <- as.data.frame(posterior::summarise_draws(
  diagnostic_draws,
  mean = base::mean,
  sd = stats::sd,
  q025 = function(x) unname(stats::quantile(x, 0.025)),
  q975 = function(x) unname(stats::quantile(x, 0.975)),
  rhat = posterior::rhat,
  ess_bulk = posterior::ess_bulk,
  ess_tail = posterior::ess_tail,
  mcse_mean = posterior::mcse_mean,
  .cores = 1
))


# Screening guidelines, rather than a guarantee of inference quality.
# Bulk ESS guidance is > 100 times the number of chains: > 300 here.
# Use the same threshold for tail ESS as an initial screening rule.
ess_target <- 100L * n_chains
hb_diagnostics$rhat_flag <-
  !is.finite(hb_diagnostics$rhat) | hb_diagnostics$rhat >= 1.01
hb_diagnostics$ess_flag <-
  !is.finite(hb_diagnostics$ess_bulk) |
  !is.finite(hb_diagnostics$ess_tail) |
  hb_diagnostics$ess_bulk <= ess_target |
  hb_diagnostics$ess_tail <= ess_target

hb_diagnostic_overview <- data.frame(
  chains = n_chains,
  retained_per_chain = length(retained_index),
  quantities_checked = nrow(hb_diagnostics),
  max_rhat = max(hb_diagnostics$rhat, na.rm = TRUE),
  min_bulk_ess = min(hb_diagnostics$ess_bulk, na.rm = TRUE),
  min_tail_ess = min(hb_diagnostics$ess_tail, na.rm = TRUE),
  rhat_flags = sum(hb_diagnostics$rhat_flag),
  ess_flags = sum(hb_diagnostics$ess_flag)
)
hb_population_summary <- hb_diagnostics[
  startsWith(hb_diagnostics$variable, "population_mean__"), , drop = FALSE
]
hb_price_summary <- hb_diagnostics[
  startsWith(hb_diagnostics$variable, "individual_price__"), , drop = FALSE
]
hb_price_summary$respondent_id <- respondent_ids
hb_price_summary$probability_negative <- vapply(
  seq_len(n_respondents),
  function(i) mean(diagnostic_array[, , n_predictors + i] < 0),
  numeric(1)
)

write.csv(hb_diagnostics, "CSCC_HB_Diagnostics.csv", row.names = FALSE)
write.csv(hb_diagnostic_overview, "CSCC_HB_Diagnostics_Overview.csv", row.names = FALSE)
write.csv(hb_population_summary, "CSCC_HB_Population_Preferences.csv", row.names = FALSE)
write.csv(hb_price_summary, "CSCC_HB_Individual_Price_Summary.csv", row.names = FALSE)

cat("\nOUTPUT 1: diagnostic overview\n")
print(hb_diagnostic_overview, row.names = FALSE, digits = 5)

cat("\nOUTPUT 2: ten quantities with the highest Rhat\n")
worst_order <- order(hb_diagnostics$rhat, decreasing = TRUE, na.last = FALSE)
print(hb_diagnostics[
  head(worst_order, 10),
  c("variable", "rhat", "ess_bulk", "ess_tail")
], row.names = FALSE, digits = 5)

cat("\nOUTPUT 3: population mean price coefficient\n")
print(hb_population_summary[
  hb_population_summary$variable == "population_mean__price100",
  c("variable", "mean", "q025", "q975", "rhat", "ess_bulk", "ess_tail", "mcse_mean")
], row.names = FALSE, digits = 5)

cat("\nSummary CSVs saved in:", getwd(), "\n")
cat("Review flagged quantities before interpreting the estimates.\n")
cat("The preference summaries remain provisional until these checks are reviewed.\n")
cat("Passing these checks does not measure held-out predictive performance.\n")

# Release the extra diagnostic array; completed model runs remain available.
rm(diagnostic_array, diagnostic_draws)

# Define the labels used when presenting these diagnostic results in stage 05.
cscc_screen_status <- function(d) {
  bad <- !is.finite(d$rhat) | d$rhat >= 1.01 |
    !is.finite(d$ess_bulk) | d$ess_bulk <= 300 |
    !is.finite(d$ess_tail) | d$ess_tail <= 300
  ifelse(bad, "Review", "Pass screen")
}
