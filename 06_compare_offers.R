# Compare camera offers using completed HB-MNL fits.
# Keep this file in the same working folder and run:
# source("06_compare_offers.R")
#
# Reuses completed fits in memory, or loads the three saved run files.
# If needed, a file chooser asks you to locate CSCC_HB_run_1.rds.
# The other two run files must be in the same folder as that first file.
# This script NEVER starts a new estimation.
# It starts from the first held-out question, as the readable report does.
# Saved run files contain the prepared data needed for this comparison.
# Row 1 = Camera 1; row 2 = Camera 2; row 3 = buy neither.
# The entries edited below are PRODUCT SPECIFICATIONS, not fitted coefficients.

comparison_required <- c(
  "Data_hb_train", "Data_hb_test",
  "hb_runs", "hb_predictors", "hb_main_settings"
)
comparison_ready <- all(vapply(comparison_required, function(nm) {
  exists(nm, envir = globalenv(), inherits = FALSE)
}, logical(1)))
if (comparison_ready) {
  comparison_ready <- is.list(hb_runs) && length(hb_runs) == 3L &&
    all(vapply(hb_runs, function(fit) {
      !is.null(fit$betadraw) && length(dim(fit$betadraw)) == 3L
    }, logical(1)))
}

if (!comparison_ready) {
  comparison_filenames <- paste0("CSCC_HB_run_", 1:3, ".rds")
  comparison_paths <- comparison_filenames
  if (!all(file.exists(comparison_paths))) {
    if (!interactive()) {
      stop(paste(
        "Completed fits are not loaded, and the saved run files are missing from:",
        getwd(),
        "Run this file in RStudio, or put all three CSCC_HB_run_*.rds files here."
      ))
    }
    message(
      "Select CSCC_HB_run_1.rds from the folder containing your completed models.",
      "\nChoose the saved model file, not an R script."
    )
    comparison_first_file <- file.choose()
    if (basename(comparison_first_file) != "CSCC_HB_run_1.rds") {
      stop("Please run the script again and choose CSCC_HB_run_1.rds.")
    }
    comparison_paths <- file.path(
      dirname(comparison_first_file), comparison_filenames
    )
  }
  if (!all(file.exists(comparison_paths))) {
    stop(paste(
      "These saved runs were not found beside the selected file:",
      paste(comparison_filenames[!file.exists(comparison_paths)], collapse = ", ")
    ))
  }
  
  hb_runs <- vector("list", 3L)
  for (j in seq_len(3L)) {
    cat("Loading completed model", j, "of 3; no estimation.\n")
    comparison_saved <- readRDS(comparison_paths[j])
    comparison_fields <- c(
      "model", "predictors", "respondent_ids", "mcmc_settings",
      "training_data", "validation_data", "validation_split"
    )
    if (!all(comparison_fields %in% names(comparison_saved))) {
      stop(paste(
        comparison_filenames[j],
        "does not contain the expected saved Part C model and input data."
      ))
    }
    if (j == 1L) {
      hb_predictors <- comparison_saved$predictors
      hb_main_settings <- comparison_saved$mcmc_settings
      Data_hb_train <- comparison_saved$training_data
      Data_hb_test <- comparison_saved$validation_data
      comparison_saved_split <- comparison_saved$validation_split
    }
    comparison_matches <- identical(
      comparison_saved$predictors, hb_predictors
    ) && identical(
      comparison_saved$respondent_ids, names(Data_hb_train$lgtdata)
    ) && identical(
      comparison_saved$mcmc_settings, hb_main_settings
    ) && identical(
      comparison_saved$validation_split, comparison_saved_split
    ) && isTRUE(all.equal(
      comparison_saved$training_data, Data_hb_train, check.attributes = FALSE
    )) && isTRUE(all.equal(
      comparison_saved$validation_data, Data_hb_test, check.attributes = FALSE
    ))
    if (!comparison_matches) {
      stop("The three saved runs do not use matching inputs, IDs, or settings.")
    }
    hb_runs[[j]] <- comparison_saved$model
    rm(comparison_saved)
  }
}

# Use the first ID's first test question as the baseline offers.
# Its feature matrix was saved with the model, so raw CSVs are not needed here.
stopifnot(
  identical(names(Data_hb_train$lgtdata), names(Data_hb_test$lgtdata)),
  length(Data_hb_test$lgtdata[[1]]$y) >= 1L
)
comparison_bundle <- list(
  models = hb_runs, predictors = hb_predictors, settings = hb_main_settings
)

# ---------- EDIT THIS SECTION ----------

# Default: the first respondent ID represented in the fitted model.
# To choose another existing ID, replace the right-hand side with its ID in quotes.
comparison_id <- names(Data_hb_train$lgtdata)[1]

# Start with the same offers shown in the report's example.
comparison_baseline_X <- as.matrix(
  Data_hb_test$lgtdata[[1]]$X[1:3, , drop = FALSE]
)
comparison_changed_X <- comparison_baseline_X

# EXAMPLE CHANGE: give Camera 1 a resolution of 12 MP.
# Set the complete resolution block: 5 MP, 8 MP, 10 MP, 12 MP.
# All four zeros would mean the 3 MP reference level.
comparison_resolution_columns <- c(
  "resolution_5mp", "resolution_8mp", "resolution_10mp", "resolution_12mp"
)
comparison_changed_X[1, comparison_resolution_columns] <- c(0, 0, 0, 1)

# EXAMPLE CHANGE: set Camera 1's price to 330 survey price units.
comparison_changed_X[1, "price100"] <- 330 / 100

# EXAMPLE CHANGE: make Camera 2 DSLR and set its price to 550.
# camera_type_dslr: 1 = DSLR, 0 = digital reference.
comparison_changed_X[2, "camera_type_dslr"] <- 1
comparison_changed_X[2, "price100"] <- 550 / 100

# Optional examples of other edits:
# comparison_changed_X[1, "lens_interchangeable"] <- 1
# comparison_changed_X[2, "video_yes"] <- 0
#
# Available predictor names can be inspected with:
# View(data.frame(predictor = hb_predictors))
#
# Use feature levels represented in the fitted model. The observed survey prices
# were 130 through 700; using prices outside that range is extrapolation.
# Both calculations below use the same 500 retained draws per run.
# The report's sample-average illustration used 100, so its displayed number
# may differ slightly from this file's baseline due to simulation approximation.
comparison_draws_per_run <- 500L

# ---------- CALCULATIONS ----------

# The same probability calculation used in the readable report.
comparison_probability <- function(X, bundle, draws_per_run = 100L) {
  # Lecture anchors: Mixed Logit example lines 183-190 and 270-279.
  # Average logit probabilities across individual coefficients and draws.
  # Subtracting the maximum utility improves numerical stability without
  # changing the probabilities (First MNL example lines 233-237).
  stopifnot(identical(colnames(X), bundle$predictors), nrow(X) == 3L)
  per_run <- lapply(bundle$models, function(fit) {
    stopifnot(dim(fit$betadraw)[2] == ncol(X))
    stored <- seq_len(dim(fit$betadraw)[3]) * bundle$settings$keep
    later <- which(stored > 6000L)
    if (!length(later)) stop("No draws remain after the current initial cutoff.")
    take <- later[unique(round(seq(
      1L, length(later), length.out = min(draws_per_run, length(later))
    )))]
    # Rows of B are respondent-by-draw combinations, columns are coefficients.
    b <- fit$betadraw[, , take, drop = FALSE]
    B <- matrix(aperm(b, c(1L, 3L, 2L)), ncol = ncol(X))
    u <- X %*% t(B)
    u <- sweep(u, 2L, apply(u, 2L, max), "-")
    e <- exp(u)
    p <- sweep(e, 2L, colSums(e), "/")
    rowMeans(p)
  })
  probability <- colMeans(do.call(rbind, per_run))
  stopifnot(all(is.finite(probability)), abs(sum(probability) - 1) < 1e-10)
  probability
}



# Check that the product coding describes two cameras and an outside option.
comparison_check_X <- function(X) {
  stopifnot(
    is.matrix(X), is.numeric(X),
    identical(colnames(X), comparison_bundle$predictors),
    nrow(X) == 3L, all(is.finite(X)),
    all(X[3, ] == 0),
    all(X[1:2, "camera_offer"] == 1),
    all(X[1:2, "price100"] >= 0)
  )
  indicators <- setdiff(colnames(X), "price100")
  stopifnot(all(X[, indicators, drop = FALSE] %in% c(0, 1)))
  groups <- list(
    c("resolution_5mp", "resolution_8mp", "resolution_10mp", "resolution_12mp"),
    c("optical_zoom_8x", "optical_zoom_12x"),
    c("display_2_7inch", "display_3inch"),
    c("shooting_modes_5", "shooting_modes_10", "shooting_modes_20"),
    c("shutter_lag_0_5s", "shutter_lag_0_8s"),
    c("weight_170g", "weight_250g", "weight_550g")
  )
  for (columns in groups) {
    stopifnot(all(rowSums(X[1:2, columns, drop = FALSE]) <= 1))
  }
}
comparison_check_X(comparison_baseline_X)
comparison_check_X(comparison_changed_X)

# Locate the selected ID's coefficient row.
comparison_ids <- names(Data_hb_train$lgtdata)
comparison_id_position <- match(as.character(comparison_id), comparison_ids)
if (is.na(comparison_id_position)) {
  stop("The selected ID is not represented in the fitted model.")
}
stopifnot(all(vapply(comparison_bundle$models, function(fit) {
  dim(fit$betadraw)[1] == length(comparison_ids)
}, logical(1))))

# Use the existing probability function with just this ID's coefficient draws.
# Keeping the respondent dimension makes its array structure consistent.
comparison_person_bundle <- comparison_bundle
comparison_person_bundle$models <- lapply(comparison_bundle$models, function(fit) {
  list(betadraw = fit$betadraw[comparison_id_position, , , drop = FALSE])
})

comparison_id_before <- comparison_probability(
  comparison_baseline_X, comparison_person_bundle,
  draws_per_run = comparison_draws_per_run
)
comparison_id_after <- comparison_probability(
  comparison_changed_X, comparison_person_bundle,
  draws_per_run = comparison_draws_per_run
)
comparison_sample_before <- comparison_probability(
  comparison_baseline_X, comparison_bundle,
  draws_per_run = comparison_draws_per_run
)
comparison_sample_after <- comparison_probability(
  comparison_changed_X, comparison_bundle,
  draws_per_run = comparison_draws_per_run
)

# Averages are calculated over probabilities, using the SAME draws before/after.
# The sample calculation gives equal weight to each fitted respondent ID.
comparison_results <- data.frame(
  scope = rep(c(paste("ID", comparison_id), "Sample average"), each = 3L),
  alternative = rep(c("Camera 1", "Camera 2", "Buy neither"), 2L),
  before_percent = 100 * c(comparison_id_before, comparison_sample_before),
  after_percent = 100 * c(comparison_id_after, comparison_sample_after)
)
comparison_results$change_percentage_points <-
  comparison_results$after_percent - comparison_results$before_percent

cat("\nBefore/after probabilities for the edited camera offers\n")
cat("Selected ID:", as.character(comparison_id), "\n")
cat("Sample average uses", length(comparison_ids), "equally weighted ID groups.\n")
cat("These are exploratory probabilities conditional on the fitted model.\n")
print(comparison_results, row.names = FALSE, digits = 4)
if (interactive()) View(comparison_results)

# To inspect the before/after product indicators:
# View(as.data.frame(comparison_baseline_X))
# View(as.data.frame(comparison_changed_X))
#
# Optional export:
# write.csv(comparison_results, "CSCC_HB_Offer_Comparison.csv", row.names = FALSE)
