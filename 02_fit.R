# Stage 02: estimate the three HB-MNL runs, or reuse compatible saved runs.
# This is the first stage that estimates a model.
# Lecture estimator: bayesm::rhierMnlRwMixture, p = 3, ncomp = 1.
# The three runs estimate the SAME pooled model with different random seeds.

if (!requireNamespace("bayesm", quietly = TRUE)) {
  stop("Install bayesm first: install.packages('bayesm')")
}

hb_seeds <- c(123, 456, 789)
hb_main_settings <- list(R = 20000, keep = 5, nprint = 2000)
hb_runs <- vector("list", length(hb_seeds))

for (j in seq_along(hb_seeds)) {
  filename <- paste0("CSCC_HB_run_", j, ".rds")

  if (file.exists(filename)) {
    # A second execution can reuse the completed run.
    # Check that it represents the data and settings used in this execution.
    saved <- readRDS(filename)
    compatible <- identical(saved$predictors, hb_predictors) &&
      identical(saved$respondent_ids, names(lgtdata)) &&
      identical(saved$seed, hb_seeds[j]) &&
      identical(saved$mcmc_settings, hb_main_settings) &&
      identical(saved$validation_split, validation_split) &&
      isTRUE(all.equal(
        saved$training_data, Data_hb_train, check.attributes = FALSE
      )) &&
      isTRUE(all.equal(
        saved$validation_data, Data_hb_test, check.attributes = FALSE
      ))
    if (!compatible) {
      stop(paste(filename,
                 "does not match the current inputs/settings. Use a separate working folder."))
    }
    hb_runs[[j]] <- saved$model
    rm(saved)
    cat("Reusing completed run", j, "from", filename, "\n")
    
  } else {
    # On a first execution this branch estimates and saves the missing run.
    set.seed(hb_seeds[j])
    cat("Estimating HB-MNL run", j, "of", length(hb_seeds), "\n")
    hb_runs[[j]] <- bayesm::rhierMnlRwMixture(
      Data = Data_hb_train,
      Prior = list(ncomp = 1),
      Mcmc = hb_main_settings
    )
    saveRDS(list(
      model = hb_runs[[j]],
      seed = hb_seeds[j],
      mcmc_settings = hb_main_settings,
      predictors = hb_predictors,
      respondent_ids = names(lgtdata),
      validation_split = validation_split,
      training_data = Data_hb_train,
      validation_data = Data_hb_test,
      bayesm_version = as.character(utils::packageVersion("bayesm")),
      grouping_assumption = "Matching IDs across usage files identify the same person."
    ), filename)
    cat("Saved completed run", j, "to", filename, "\n")
  }
}

cat("\nThe three fitted runs are now available in hb_runs.\n")
