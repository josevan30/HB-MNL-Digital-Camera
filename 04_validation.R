# Stage 04: predict held-out choices using the fitted runs from stage 02.
# The training/test split was created in stage 01.
# This assesses new questions for IDs represented in training, not new people.
# Matching-ID linkage and constant preferences across contexts are assumptions.

train_data <- Data_hb_train$lgtdata
test_data <- Data_hb_test$lgtdata
respondent_ids <- names(train_data)
n_ids <- length(train_data)
n_predictors <- length(hb_predictors)
n_chains <- length(hb_runs)
if (Data_hb_train$p != 3 || Data_hb_test$p != 3 || n_chains < 2L ||
    length(respondent_ids) != n_ids ||
    !identical(names(test_data), respondent_ids)) {
  stop("Check the alternative count and matching train/test respondent order.")
}

# Retain the same later portion of the runs used for diagnostics.
initial_cutoff <- 6000L
prediction_draws_per_chain <- 500L
n_stored <- dim(hb_runs[[1]]$betadraw)[3]
stored_iterations <- seq_len(n_stored) * hb_main_settings$keep
retained_index <- which(stored_iterations > initial_cutoff)
if (length(retained_index) < 20L) stop("Too few later draws are available.")
prediction_index <- retained_index[unique(round(seq(
  1L, length(retained_index),
  length.out = min(prediction_draws_per_chain, length(retained_index))
)))]
n_prediction_draws <- length(prediction_index)

# Recover one row of identifying information per held-out screen.
test_maps <- lapply(seq_len(n_ids), function(i) {
  map <- validation_split[
    as.character(validation_split$respondent_id) == respondent_ids[i] &
      validation_split$sample == "test",
    c("respondent_id", "scenario", "task", "choice_set"),
    drop = FALSE
  ]
  map <- map[order(map$scenario, map$task), , drop = FALSE]
  person <- test_data[[i]]
  stopifnot(
    nrow(map) == length(person$y),
    nrow(person$X) == 3L * length(person$y),
    ncol(person$X) == n_predictors,
    identical(colnames(person$X), hb_predictors),
    all(person$y %in% 1:3)
  )
  map
})
test_manifest <- do.call(rbind, test_maps)
row.names(test_manifest) <- NULL
truth <- as.integer(unlist(lapply(test_data, function(x) x$y), use.names = FALSE))
n_test <- length(truth)
stopifnot(nrow(test_manifest) == n_test, !anyDuplicated(test_manifest$choice_set))

# Average choice probabilities across posterior draws, rather than computing
# probabilities from average coefficients. Normalize separately within each
# three-alternative screen and each draw, with stable exponentiation.
probabilities_by_run <- array(NA_real_, dim = c(n_test, 3L, n_chains))
for (j in seq_len(n_chains)) {
  fit <- hb_runs[[j]]
  stopifnot(identical(dim(fit$betadraw), c(n_ids, n_predictors, n_stored)))
  cat("Predicting held-out choices: run", j, "of", n_chains, "\n")
  offset <- 0L
  for (i in seq_len(n_ids)) {
    person <- test_data[[i]]
    n_tasks <- length(person$y)
    beta <- matrix(
      fit$betadraw[i, , prediction_index, drop = FALSE],
      nrow = n_predictors, ncol = n_prediction_draws
    )
    utilities <- person$X %*% beta
    u1 <- utilities[seq(1L, 3L * n_tasks, by = 3L), , drop = FALSE]
    u2 <- utilities[seq(2L, 3L * n_tasks, by = 3L), , drop = FALSE]
    u3 <- utilities[seq(3L, 3L * n_tasks, by = 3L), , drop = FALSE]
    u_max <- pmax(u1, u2, u3)
    e1 <- exp(u1 - u_max)
    e2 <- exp(u2 - u_max)
    e3 <- exp(u3 - u_max)
    denominator <- e1 + e2 + e3
    probabilities_by_run[offset + seq_len(n_tasks), , j] <- cbind(
      rowMeans(e1 / denominator),
      rowMeans(e2 / denominator),
      rowMeans(e3 / denominator)
    )
    offset <- offset + n_tasks
  }
  stopifnot(offset == n_test)
}
stopifnot(
  all(is.finite(probabilities_by_run)),
  all(probabilities_by_run >= 0),
  max(abs(apply(probabilities_by_run, c(1L, 3L), sum) - 1)) < 1e-10
)

# Pool the runs equally. Predictions remain exploratory while diagnostics
# or model assumptions are unresolved.
pooled_probability <- apply(probabilities_by_run, c(1L, 2L), mean)
training_choices <- as.integer(unlist(lapply(train_data, function(x) x$y), use.names = FALSE))
training_frequency <- tabulate(training_choices, nbins = 3L) / length(training_choices)
frequency_probability <- matrix(rep(training_frequency, each = n_test), nrow = n_test)
uniform_probability <- matrix(1 / 3, nrow = n_test, ncol = 3L)

score_probabilities <- function(probability, outcomes, label) {
  n <- length(outcomes)
  chosen <- probability[cbind(seq_len(n), outcomes)]
  observed <- outer(outcomes, 1:3, "==") + 0
  tied_maximum <- probability == apply(probability, 1L, max)
  # For exact ties, report expected accuracy under random tie-breaking.
  expected_correct <- tied_maximum[cbind(seq_len(n), outcomes)] /
    rowSums(tied_maximum)
  data.frame(
    model = label,
    screens = n,
    accuracy_percent = 100 * mean(expected_correct),
    mean_log_loss = -mean(log(pmax(chosen, .Machine$double.xmin))),
    multiclass_brier = mean(rowSums((probability - observed)^2))
  )
}

score_rows <- list(
  score_probabilities(uniform_probability, truth, "Uniform baseline"),
  score_probabilities(frequency_probability, truth, "Training-frequency baseline")
)
for (j in seq_len(n_chains)) {
  score_rows[[length(score_rows) + 1L]] <- score_probabilities(
    probabilities_by_run[, , j], truth, paste("HB run", j)
  )
}
score_rows[[length(score_rows) + 1L]] <- score_probabilities(
  pooled_probability, truth, "HB pooled (exploratory)"
)
hb_validation_scores <- do.call(rbind, score_rows)

hb_validation_by_usage <- do.call(rbind, lapply(
  unique(as.character(test_manifest$scenario)), function(usage) {
    mask <- as.character(test_manifest$scenario) == usage
    scores <- rbind(
      score_probabilities(uniform_probability[mask, , drop = FALSE], truth[mask], "Uniform baseline"),
      score_probabilities(frequency_probability[mask, , drop = FALSE], truth[mask], "Training-frequency baseline"),
      score_probabilities(pooled_probability[mask, , drop = FALSE], truth[mask], "HB pooled (exploratory)")
    )
    cbind(scenario = usage, scores)
  }
))

run_pairs <- utils::combn(seq_len(n_chains), 2L)
hb_prediction_agreement <- do.call(rbind, lapply(seq_len(ncol(run_pairs)), function(i) {
  a <- run_pairs[1L, i]
  b <- run_pairs[2L, i]
  difference <- abs(probabilities_by_run[, , a] - probabilities_by_run[, , b])
  data.frame(
    run_pair = paste(a, "versus", b),
    mean_absolute_probability_difference = mean(difference),
    maximum_absolute_probability_difference = max(difference)
  )
}))

hb_validation_predictions <- cbind(
  test_manifest,
  chosen_alternative = truth,
  predicted_alternative = max.col(pooled_probability, ties.method = "first"),
  probability_camera_1 = pooled_probability[, 1L],
  probability_camera_2 = pooled_probability[, 2L],
  probability_buy_neither = pooled_probability[, 3L]
)
write.csv(hb_validation_scores, "CSCC_HB_Validation_Scores.csv", row.names = FALSE)
write.csv(hb_validation_by_usage, "CSCC_HB_Validation_By_Usage.csv", row.names = FALSE)
write.csv(hb_prediction_agreement, "CSCC_HB_Prediction_Agreement.csv", row.names = FALSE)
write.csv(hb_validation_predictions, "CSCC_HB_Validation_Predictions.csv", row.names = FALSE)

cat("\nOUTPUT 1: held-out prediction scores\n")
print(hb_validation_scores, row.names = FALSE, digits = 5)
cat("\nOUTPUT 2: held-out scores by usage\n")
print(hb_validation_by_usage, row.names = FALSE, digits = 5)
cat("\nOUTPUT 3: prediction agreement between runs\n")
print(hb_prediction_agreement, row.names = FALSE, digits = 5)
cat("\nHigher accuracy is better; lower log loss and Brier score are better.\n")
cat("Prediction draws used per run:", n_prediction_draws, "\n")
cat("Matching-ID linkage and the pooled specification remain assumptions.\n")
cat("This check does not resolve outstanding convergence flags.\n")
cat("CSV files saved in:", getwd(), "\n")
