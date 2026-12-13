# LEARNING COPY: 06_compare_offers.R
#
# THE PURPOSE OF THIS FILE
# We have already learned people's preferences in file 02.
# Here we use those fitted preferences to compare ORIGINAL offers with EDITED offers.
# We calculate how the predicted choices change for one selected ID and for the sample.
# You edit product input values, such as resolution, camera type, or price.
# The fitted preference weights stay the same; no new model is estimated here.
#
# WHAT YOU NEED BEFORE STARTING
# The three completed model runs must already exist from file 02.
# If their fitted objects and prepared inputs are available in this R session, use them.
# Otherwise the script loads CSCC_HB_run_1.rds, CSCC_HB_run_2.rds, and CSCC_HB_run_3.rds.
# If they are not in the working folder, RStudio opens a file chooser.
# Choose CSCC_HB_run_1.rds; the other two must be beside it in that same folder.
# These files contain the prepared inputs, so this comparison can run in a fresh
# R session without rerunning files 00-05 or rereading the original CSVs.
# Missing fitted files must be created by file 02; this file does not create them.
#
# WHAT "BEFORE" AND "AFTER" MEAN HERE
# Before / baseline: the first fitted ID's first reserved test question's three offers.
# After / changed: a COPY of those three offers, with the edits in section 04 applied.
# Row 1 = Camera 1; row 2 = Camera 2; row 3 = buy neither.
# Changing comparison_id chooses whose fitted preferences to use for the individual result.
# It does NOT switch the starting offers to that ID's own survey question.
# We show the same before/after offers to the selected ID and to every ID in the sample.
# The sample result gives every fitted ID equal weight when averaging probabilities.
#
# WHERE YOU EDIT
# Section 04 below is clearly marked EDIT THIS SECTION.
# The supplied example is already ACTIVE: Camera 1 is set to 12 MP and price 330;
# Camera 2 is set to DSLR and price 550. Those assignments run when you run this file.
# If a specified value already matches the original offer, that input stays the same.
# Other inputs retain the original offers' values unless you add an edit for them.
# The two optional lens/video examples still start with #, so R ignores them.
#
# HOW TO CHOOSE FEATURE LEVELS
# A 0/1 input describes a product; it is not an estimated preference coefficient.
# For a binary feature, 1 selects the named level and 0 selects its reference level.
# For a feature with several columns, set the WHOLE group together.
# At most one column in that group can be 1. All zeros select the omitted reference level.
# Example: resolution columns are 5 MP, 8 MP, 10 MP, 12 MP in that order.
# 3 MP = c(0, 0, 0, 0); 5 MP = c(1, 0, 0, 0); 8 MP = c(0, 1, 0, 0);
# 10 MP = c(0, 0, 1, 0); 12 MP = c(0, 0, 0, 1).
# Price is numeric, not a 0/1 indicator: use price100 = actual price / 100.
# Keep camera_offer = 1 for the two cameras, and leave the buy-neither row entirely zero.
# The feature-guide preview lists the groups and their reference levels.
#
# WHAT YOU WILL SEE AT THE END
# The final table has six rows: three alternatives for the selected ID,
# then three alternatives for the equally weighted sample average.
# before_percent and after_percent are choice probabilities expressed as percentages.
# change_percentage_points is after minus before. A change from 40% to 50% is +10 points.
# Each scope's three before probabilities sum to 100%, as do its three after probabilities.
# Even an unedited alternative's probability can change because the offers compete.
# These are hypothetical predictions under the fitted model, not observed market shares.
# This compares offers; it does not search for an optimal price or calculate profit.
#
# HOW TO STUDY AND REUSE IT
# Run the numbered sections in order, including their LOOK previews.
# Run section 02's WHOLE loading block together, including its loops and closing }.
# Run complete function definitions, including their closing }, in sections 05 and 06.
# A # line is an explanation. View(...) opens an actual table in RStudio.
# if (interactive()) skips that display during background runs.
# Objects starting with preview06_ are for looking at intermediate work only.
# To make another comparison, change the product edits and run from section 04 to the end,
# or save the edited file and run the complete script again.
# Section 04 starts again from the original baseline before applying your current edits.
# This script displays its results in R. It does not update file 05's HTML report.
# The CSV export at the very end remains optional and commented out.
#
# Original line numbers in the headings refer to your attached 269-line file.
# Comments and previews make this learning copy longer.
# The original loading, product edits, coding checks, calculations, and output are preserved.
# Your actual probabilities appear when YOU run the file with the completed models.
#
# SIMPLE R NOTATION
# <- stores a result. $ selects a named part. [[i]] selects list entry i.
# X[row, "column_name"] selects a particular product input to inspect or edit.
# c(...) lists values in order. A quoted ID such as "123456789" is an identifying label.
# bundle is a list of fitted models, input-column names, and sampling settings.
# %*% multiplies input values by weights and adds the contributions to get utility.
# stopifnot(...) checks a rule and stops if it fails.
# drop = FALSE preserves a table/array's directions when selecting part of it.
#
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


# 01. Check whether completed fits and prepared inputs are in this session (lines 1-26) ----
# List the five R objects that this comparison needs.
comparison_required <- c(
  "Data_hb_train", "Data_hb_test",
  "hb_runs", "hb_predictors", "hb_main_settings"
)

# Check that all five object names exist in the current R workspace.
# inherits = FALSE limits the check to that workspace rather than looking in parent environments.
comparison_ready <- all(vapply(comparison_required, function(nm) {
  exists(nm, envir = globalenv(), inherits = FALSE)
}, logical(1)))

# If the names exist, also make a quick check that there are three fitted coefficient arrays.
# This is an availability/structure check; the saved-file loading branch has further comparisons.
if (comparison_ready) {
  comparison_ready <- is.list(hb_runs) && length(hb_runs) == 3L &&
    all(vapply(hb_runs, function(fit) {

      # Each fitted object must contain betadraw with three directions: IDs, inputs, draws.
      !is.null(fit$betadraw) && length(dim(fit$betadraw)) == 3L
    }, logical(1)))
}


# LOOK 01: whether each required object is already in this R workspace.
# The next section loads the saved models if the overall readiness check failed.
preview06_session_objects <- data.frame(
  required_object = comparison_required,
  exists_in_session = vapply(comparison_required, function(nm) {
    exists(nm, envir = globalenv(), inherits = FALSE)
  }, logical(1)),
  row.names = NULL
)
if (interactive()) {
  View(preview06_session_objects, title = "01 - Objects available before loading")
}



# 02. Load the saved runs if the required objects are not ready (original lines 28-98) ----
# RUN THIS WHOLE if BLOCK TOGETHER, including the file checks and loading loop.
# If section 01 found usable objects, R skips this loading block.
if (!comparison_ready) {

  # Make the three expected model filenames.
  comparison_filenames <- paste0("CSCC_HB_run_", 1:3, ".rds")

  # Start by looking for them in the current working folder.
  comparison_paths <- comparison_filenames

  # If any is missing there, use a chooser in an interactive session.
  if (!all(file.exists(comparison_paths))) {

    # A background run has no file chooser, so explain the missing files and stop.
    if (!interactive()) {
      stop(paste(
        "Completed fits are not loaded, and the saved run files are missing from:",
        getwd(),
        "Run this file in RStudio, or put all three CSCC_HB_run_*.rds files here."
      ))
    }

    # Tell the RStudio user which SAVED MODEL file to choose.
    message(
      "Select CSCC_HB_run_1.rds from the folder containing your completed models.",
      "\nChoose the saved model file, not an R script."
    )

    # Open the file chooser; choose CSCC_HB_run_1.rds, not an .R script.
    comparison_first_file <- file.choose()

    # Check that the selected filename is the expected first run.
    if (basename(comparison_first_file) != "CSCC_HB_run_1.rds") {
      stop("Please run the script again and choose CSCC_HB_run_1.rds.")
    }

    # Look for all three run filenames in that selected file's folder.
    # dirname gives its folder; file.path joins that folder with each expected filename.
    comparison_paths <- file.path(
      dirname(comparison_first_file), comparison_filenames
    )
  }

  # Stop and list missing files if the full set of three is still unavailable.
  if (!all(file.exists(comparison_paths))) {
    stop(paste(
      "These saved runs were not found beside the selected file:",
      paste(comparison_filenames[!file.exists(comparison_paths)], collapse = ", ")
    ))
  }
  

  # Prepare three slots for the fitted models we are about to read.
  hb_runs <- vector("list", 3L)

  # Read each completed run in order, without estimating anything.
  for (j in seq_len(3L)) {
    cat("Loading completed model", j, "of 3; no estimation.\n")

    # Read the saved bundle containing this model and its supporting data.
    comparison_saved <- readRDS(comparison_paths[j])

    # List the fields that a saved Part C run needs to contain.
    comparison_fields <- c(
      "model", "predictors", "respondent_ids", "mcmc_settings",
      "training_data", "validation_data", "validation_split"
    )

    # Check that all required fields are actually in the saved bundle.
    if (!all(comparison_fields %in% names(comparison_saved))) {
      stop(paste(
        comparison_filenames[j],
        "does not contain the expected saved Part C model and input data."
      ))
    }

    # From run 1, retrieve the common inputs/settings that the next runs must match.
    if (j == 1L) {

      # Input-column names in the fitted-weight order.
      hb_predictors <- comparison_saved$predictors

      # Sampling settings from the completed estimation.
      hb_main_settings <- comparison_saved$mcmc_settings

      # Prepared training inputs and recorded answers.
      Data_hb_train <- comparison_saved$training_data

      # Prepared test inputs and recorded answers, including the baseline offers used below.
      Data_hb_test <- comparison_saved$validation_data

      # The train/test assignment table, used when comparing the saved bundles.
      comparison_saved_split <- comparison_saved$validation_split
    }

    # Check that every saved run matches those common inputs and settings:
    # input names, ID order, sampling settings, split, training data, and test data.
    # all.equal compares data contents; check.attributes = FALSE leaves out extra attributes.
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

    # Stop if a run belongs to a different prepared analysis.
    if (!comparison_matches) {
      stop("The three saved runs do not use matching inputs, IDs, or settings.")
    }

    # Put the fitted model in slot j.
    hb_runs[[j]] <- comparison_saved$model

    # Remove the temporary bundle from memory, not the model file on disk.
    rm(comparison_saved)
  }
}


# LOOK 02: the completed model arrays now available, either reused or loaded.
preview06_model_sizes <- data.frame(
  run = seq_along(hb_runs),
  source = if (comparison_ready) "Current R session" else "Saved .rds files",
  respondent_ids = vapply(hb_runs, function(fit) dim(fit$betadraw)[1], integer(1)),
  weights_per_id = vapply(hb_runs, function(fit) dim(fit$betadraw)[2], integer(1)),
  stored_draws = vapply(hb_runs, function(fit) dim(fit$betadraw)[3], integer(1))
)
if (interactive()) {
  View(preview06_model_sizes, title = "02 - Completed fitted runs available for comparison")
}



# 03. Confirm matching ID order and package the models (original lines 100-108) ----
# Use the first ID's first test question as the baseline offers.
# Its feature matrix was saved with the model, so raw CSVs are not needed here.

# Check identical train/test ID labels and at least one test question for the first ID.
stopifnot(
  identical(names(Data_hb_train$lgtdata), names(Data_hb_test$lgtdata)),
  length(Data_hb_test$lgtdata[[1]]$y) >= 1L
)

# Keep the three fitted models, input names, and settings together for probability calculations.
comparison_bundle <- list(
  models = hb_runs, predictors = hb_predictors, settings = hb_main_settings
)


# 04. EDIT THE PERSON AND PRODUCT OFFERS HERE (original lines 110-150) ----
# This is the section you normally change when comparing different camera specifications.
# ---------- EDIT THIS SECTION ----------

# Default: the first respondent ID represented in the fitted model.
# To choose another existing ID, replace the right-hand side with its ID in quotes.

# Default: use the first fitted ID for the individual result.
# You can replace the right-hand side with an existing ID in quotes.
# This chooses a person's fitted preferences; it does not change the baseline offers.
comparison_id <- names(Data_hb_train$lgtdata)[1]


# LOOK 04a: the available IDs, marking the one selected for the individual comparison.
# Changing this ID affects the individual prediction, not the original camera offers.
preview06_available_ids <- data.frame(
  respondent_id = names(Data_hb_train$lgtdata),
  selected = names(Data_hb_train$lgtdata) == as.character(comparison_id),
  row.names = NULL
)
if (interactive()) {
  View(preview06_available_ids, title = "04a - Available IDs and selected persona")
}


# Start with the same offers shown in the report's example.

# Retrieve the three alternative-input rows from the FIRST ID's FIRST test question.
# They are the original BEFORE offers, regardless of which comparison_id you selected.
comparison_baseline_X <- as.matrix(
  Data_hb_test$lgtdata[[1]]$X[1:3, , drop = FALSE]
)

# Start the AFTER offers as a copy of the BEFORE offers.
# The edits below change this copy. Running this section again starts from the same baseline.
comparison_changed_X <- comparison_baseline_X


# LOOK 04b: the actual original input values for the three BEFORE offers.
# At this point the changed copy is identical. The active edits come immediately below.
preview06_before_offers <- data.frame(
  alternative = c("Camera 1", "Camera 2", "Buy neither"),
  as.data.frame(comparison_baseline_X),
  row.names = NULL, check.names = FALSE
)
if (interactive()) {
  View(preview06_before_offers, title = "04b - Original offers before product edits")
}



# LOOK 04c: a plain-language guide to the model's product inputs and reference levels.
# The column names can also be inspected in the offer table above.
# This is an explanatory table only: its text does not change any product value.
preview06_feature_guide <- data.frame(
  feature = c("Camera offered", "Camera type", "Lens", "Resolution", "Optical zoom",
    "Display size", "Shooting modes", "Video", "Shutter lag", "Power", "Weight", "Price"),
  input_columns = c(
    "camera_offer", "camera_type_dslr", "lens_interchangeable",
    "resolution_5mp, resolution_8mp, resolution_10mp, resolution_12mp",
    "optical_zoom_8x, optical_zoom_12x", "display_2_7inch, display_3inch",
    "shooting_modes_5, shooting_modes_10, shooting_modes_20", "video_yes",
    "shutter_lag_0_5s, shutter_lag_0_8s", "power_rechargeable",
    "weight_170g, weight_250g, weight_550g", "price100"
  ),
  coding_rule = c(
    "Keep 1 for Camera 1 and Camera 2; 0 for buy neither",
    "1 = DSLR; 0 = Digital", "1 = Interchangeable; 0 = Fixed",
    "One 1 selects the named MP level; all four 0 = 3 MP",
    "One 1 selects 8x or 12x; both 0 = 3x",
    "One 1 selects 2.7 or 3 inch; both 0 = 2.5 inch",
    "One 1 selects 5, 10, or 20 modes; all three 0 = 5 modes + manual",
    "1 = Yes; 0 = No", "One 1 selects 0.5 or 0.8 seconds; both 0 = 0.2 seconds",
    "1 = Rechargeable; 0 = Standard battery",
    "One 1 selects 170, 250, or 550 grams; all three 0 = 115 grams",
    "Actual price divided by 100; for example, 330 becomes 3.3"
  ),
  row.names = NULL
)
if (interactive()) {
  View(preview06_feature_guide, title = "04c - Guide to editing camera specifications")
}


# EXAMPLE CHANGE: give Camera 1 a resolution of 12 MP.
# Set the complete resolution block: 5 MP, 8 MP, 10 MP, 12 MP.
# All four zeros would mean the 3 MP reference level.

# Name all four non-reference resolution columns in their intended order.
comparison_resolution_columns <- c(
  "resolution_5mp", "resolution_8mp", "resolution_10mp", "resolution_12mp"
)

# Set Camera 1's entire resolution group to 12 MP: only the last column is 1.
# To select another resolution, replace the four values together using the guide at the top.
comparison_changed_X[1, comparison_resolution_columns] <- c(0, 0, 0, 1)

# EXAMPLE CHANGE: set Camera 1's price to 330 survey price units.

# Set Camera 1's actual price to 330 by storing 330 / 100 = 3.3 in price100.
comparison_changed_X[1, "price100"] <- 330 / 100

# EXAMPLE CHANGE: make Camera 2 DSLR and set its price to 550.
# camera_type_dslr: 1 = DSLR, 0 = digital reference.

# Set Camera 2's camera-type input to DSLR. A 0 here would mean Digital.
comparison_changed_X[2, "camera_type_dslr"] <- 1

# Set Camera 2's price to 550 by storing 5.5 in price100.
comparison_changed_X[2, "price100"] <- 550 / 100


# Lines starting with # below remain examples, not active edits.
# Remove # from an example assignment if you want to apply it.
# For another multi-column feature, reset its whole group together, just like resolution.
# Example for Camera 1 with 12x zoom (commented out):
# comparison_changed_X[1, c("optical_zoom_8x", "optical_zoom_12x")] <- c(0, 1)
# Example for its 3x reference zoom (commented out):
# comparison_changed_X[1, c("optical_zoom_8x", "optical_zoom_12x")] <- c(0, 0)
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

# Use up to 500 selected later stored draws per run for BOTH before and after.
# Reusing identical draw positions makes the comparison use the same sampled preferences.
# This number controls the prediction calculation; it does not run extra estimation steps.
comparison_draws_per_run <- 500L


# LOOK 04d: every input, with original and edited values side by side for both cameras.
# This shows the effects of all active assignments in the editing section above.
# After editing the specifications, rerun section 04 to refresh this view.
preview06_offer_comparison <- data.frame(
  input = colnames(comparison_baseline_X),
  camera_1_before = as.numeric(comparison_baseline_X[1L, ]),
  camera_1_after = as.numeric(comparison_changed_X[1L, ]),
  camera_2_before = as.numeric(comparison_baseline_X[2L, ]),
  camera_2_after = as.numeric(comparison_changed_X[2L, ]),
  row.names = NULL
)
if (interactive()) {
  View(preview06_offer_comparison, title = "04d - Original and edited product inputs")
}



# LOOK 04e: the planned calculation for one ID versus all fitted IDs.
# The same later draw positions will be used before/after and for both scopes.
preview06_later_draw_count <- sum(
  seq_len(dim(hb_runs[[1]]$betadraw)[3]) * hb_main_settings$keep > 6000L)
preview06_prediction_plan <- data.frame(
  scope = c(paste("ID", comparison_id), "Sample average"),
  equally_weighted_id_groups = c(1L, length(Data_hb_train$lgtdata)),
  runs = length(hb_runs),
  later_draws_available_per_run = preview06_later_draw_count,
  requested_draws_per_run = comparison_draws_per_run,
  selected_draws_per_run = min(comparison_draws_per_run, preview06_later_draw_count)
)
if (interactive()) {
  View(preview06_prediction_plan, title = "04e - Individual and sample prediction plan")
}


# ---------- CALCULATIONS ----------


# 05. Define the probability calculation (original lines 154-181) ----
# Define this whole function together. It is called four times in section 08.
# X contains three offers. bundle supplies the ID(s)' fitted weight draws and settings.
# The default is 100 draws, but the calls below explicitly request comparison_draws_per_run = 500.
# The same probability calculation used in the readable report.
comparison_probability <- function(X, bundle, draws_per_run = 100L) {
  # Lecture anchors: Mixed Logit example lines 183-190 and 270-279.
  # Average logit probabilities across individual coefficients and draws.
  # Subtracting the maximum utility improves numerical stability without
  # changing the probabilities (First MNL example lines 233-237).

  # Check the ordered input names and the three-alternative row count.
  stopifnot(identical(colnames(X), bundle$predictors), nrow(X) == 3L)

  # Calculate one probability vector from each fitted run.
  per_run <- lapply(bundle$models, function(fit) {

    # Check that the fitted weights and offer inputs have matching column counts.
    stopifnot(dim(fit$betadraw)[2] == ncol(X))

    # Convert stored-draw positions into original sampling steps, using the saved keep setting.
    stored <- seq_len(dim(fit$betadraw)[3]) * bundle$settings$keep

    # Consider only draws after step 6,000, as in the earlier files.
    later <- which(stored > 6000L)

    # Stop if the later portion is empty.
    if (!length(later)) stop("No draws remain after the current initial cutoff.")

    # Choose evenly spaced positions through those later draws, up to the requested count.
    take <- later[unique(round(seq(
      1L, length(later), length.out = min(draws_per_run, length(later))
    )))]
    # Rows of B are respondent-by-draw combinations, columns are coefficients.

    # Take the selected draws for every ID included in this bundle.
    b <- fit$betadraw[, , take, drop = FALSE]

    # Arrange one row per ID/draw combination, with the 22 weights across columns.
    # For one selected ID and 500 draws: 500 rows x 22 columns.
    # For 516 IDs and 500 draws: 258,000 rows x 22 columns, within each run.
    B <- matrix(aperm(b, c(1L, 3L, 2L)), ncol = ncol(X))

    # Calculate the three offers' utilities for each ID/draw combination.
    u <- X %*% t(B)

    # Subtract each column's maximum utility to stabilize the arithmetic.
    # The final probabilities stay the same under this common subtraction.
    u <- sweep(u, 2L, apply(u, 2L, max), "-")

    # Exponentiate the adjusted utilities.
    e <- exp(u)

    # Divide by the column total so its three alternative probabilities sum to 1.
    p <- sweep(e, 2L, colSums(e), "/")

    # Average each alternative's probability over the included IDs and draws in this run.
    rowMeans(p)
  })

  # Average the run-level vectors equally. Average probabilities, not coefficient weights.
  probability <- colMeans(do.call(rbind, per_run))

  # Check finite values and a total probability of 1, allowing tiny rounding error.
  stopifnot(all(is.finite(probability)), abs(sum(probability) - 1) < 1e-10)

  # Return the three alternative probabilities on the 0-to-1 scale.
  probability
}




# 06. Define and apply the product-coding checks (original lines 185-210) ----
# The function checks whether edited inputs still describe valid model alternatives.
# Check that the product coding describes two cameras and an outside option.
comparison_check_X <- function(X) {
  stopifnot(

    # X must be a numeric matrix.
    is.matrix(X), is.numeric(X),

    # Its columns must match the fitted input names and order.
    identical(colnames(X), comparison_bundle$predictors),

    # It must have three alternative rows and only finite values.
    nrow(X) == 3L, all(is.finite(X)),

    # The entire buy-neither input row must stay zero.
    all(X[3, ] == 0),

    # Both real cameras must have camera_offer = 1.
    all(X[1:2, "camera_offer"] == 1),

    # Their price inputs must be nonnegative.
    all(X[1:2, "price100"] >= 0)
  )

  # Every input except price100 is a 0/1 indicator.
  indicators <- setdiff(colnames(X), "price100")

  # Check that all indicator entries are either 0 or 1.
  stopifnot(all(X[, indicators, drop = FALSE] %in% c(0, 1)))

  # List the feature groups where at most one non-reference level can be active.
  groups <- list(
    c("resolution_5mp", "resolution_8mp", "resolution_10mp", "resolution_12mp"),
    c("optical_zoom_8x", "optical_zoom_12x"),
    c("display_2_7inch", "display_3inch"),
    c("shooting_modes_5", "shooting_modes_10", "shooting_modes_20"),
    c("shutter_lag_0_5s", "shutter_lag_0_8s"),
    c("weight_170g", "weight_250g", "weight_550g")
  )

  # Repeat the check for every listed group in both camera rows.
  for (columns in groups) {

    # More than one 1 would mean two feature levels at once, such as 8 MP AND 12 MP.
    # A sum of zero is allowed: it means the omitted reference level.
    stopifnot(all(rowSums(X[1:2, columns, drop = FALSE]) <= 1))
  }
}

# Run the checks on the BEFORE offers and then the AFTER offers.
# If the checks pass, R continues without a printed result.
comparison_check_X(comparison_baseline_X)
comparison_check_X(comparison_changed_X)


# LOOK 06: a small view of the offer structure after the original coding checks have passed.
# The detailed group checks ran above; this preview shows basic input counts and flags.
preview06_coding_summary <- data.frame(
  offers = c("Before", "After"),
  alternatives = c(nrow(comparison_baseline_X), nrow(comparison_changed_X)),
  input_columns = c(ncol(comparison_baseline_X), ncol(comparison_changed_X)),
  neither_row_all_zero = c(all(comparison_baseline_X[3L, ] == 0),
    all(comparison_changed_X[3L, ] == 0)),
  both_cameras_marked = c(all(comparison_baseline_X[1:2, "camera_offer"] == 1),
    all(comparison_changed_X[1:2, "camera_offer"] == 1))
)
if (interactive()) {
  View(preview06_coding_summary, title = "06 - Before and after offer structure")
}



# 07. Locate the selected ID and prepare their fitted draws (original lines 212-227) ----
# Locate the selected ID's coefficient row.

# Retrieve all fitted ID labels in their coefficient-array order.
comparison_ids <- names(Data_hb_train$lgtdata)

# Find the selected ID's position in that order.
comparison_id_position <- match(as.character(comparison_id), comparison_ids)

# Stop if this ID was not represented in the fitted model.
if (is.na(comparison_id_position)) {
  stop("The selected ID is not represented in the fitted model.")
}

# Check that every run's ID dimension matches the number of fitted ID labels.
stopifnot(all(vapply(comparison_bundle$models, function(fit) {
  dim(fit$betadraw)[1] == length(comparison_ids)
}, logical(1))))

# Use the existing probability function with just this ID's coefficient draws.
# Keeping the respondent dimension makes its array structure consistent.

# Copy the bundle's structure so we can supply just one person's fitted draws.
comparison_person_bundle <- comparison_bundle

# From each fitted run, keep only the selected ID's coefficient rows.
comparison_person_bundle$models <- lapply(comparison_bundle$models, function(fit) {

  # drop = FALSE keeps the array's three directions: 1 ID x 22 inputs x 4,000 stored draws.
  # These are already fitted weights; no new individual model is estimated.
  list(betadraw = fit$betadraw[comparison_id_position, , , drop = FALSE])
})


# LOOK 07: the difference between the one-ID bundle and full-sample bundle.
# Only the ID dimension changes. Both keep the fitted inputs and stored draws.
preview06_bundle_sizes <- data.frame(
  scope = c(paste("ID", comparison_id), "Sample average"),
  id_rows_per_run = c(dim(comparison_person_bundle$models[[1]]$betadraw)[1],
    dim(comparison_bundle$models[[1]]$betadraw)[1]),
  weights_per_id = c(dim(comparison_person_bundle$models[[1]]$betadraw)[2],
    dim(comparison_bundle$models[[1]]$betadraw)[2]),
  stored_draws_per_run = c(dim(comparison_person_bundle$models[[1]]$betadraw)[3],
    dim(comparison_bundle$models[[1]]$betadraw)[3])
)
if (interactive()) {
  View(preview06_bundle_sizes, title = "07 - Selected ID's draws versus all IDs' draws")
}



# 08. Calculate the four probability vectors (original lines 229-244) ----
# First: the selected ID's probabilities for the BEFORE offers.
comparison_id_before <- comparison_probability(
  comparison_baseline_X, comparison_person_bundle,
  draws_per_run = comparison_draws_per_run
)

# Second: the SAME ID's probabilities for the AFTER offers, using the same fitted draws.
comparison_id_after <- comparison_probability(
  comparison_changed_X, comparison_person_bundle,
  draws_per_run = comparison_draws_per_run
)


# LOOK 08a: before/after choice probabilities for just the selected ID.
# The three before percentages sum to 100, as do the three after percentages.
preview06_individual_results <- data.frame(
  respondent_id = as.character(comparison_id),
  alternative = c("Camera 1", "Camera 2", "Buy neither"),
  before_percent = 100 * comparison_id_before,
  after_percent = 100 * comparison_id_after,
  change_percentage_points = 100 * (comparison_id_after - comparison_id_before)
)
if (interactive()) {
  View(preview06_individual_results, title = "08a - Selected ID's before and after probabilities")
}


# Third: average probabilities for the BEFORE offers across all fitted IDs equally.
comparison_sample_before <- comparison_probability(
  comparison_baseline_X, comparison_bundle,
  draws_per_run = comparison_draws_per_run
)

# Fourth: average probabilities for the AFTER offers across those same IDs equally.
# These calls use the full bundle, while the two individual calls used the one-ID bundle.
comparison_sample_after <- comparison_probability(
  comparison_changed_X, comparison_bundle,
  draws_per_run = comparison_draws_per_run
)


# LOOK 08b: the same offers evaluated across all fitted IDs with equal weight per ID.
# Compare this with the individual table to see how this person differs from the sample.
preview06_sample_results <- data.frame(
  alternative = c("Camera 1", "Camera 2", "Buy neither"),
  before_percent = 100 * comparison_sample_before,
  after_percent = 100 * comparison_sample_after,
  change_percentage_points = 100 * (comparison_sample_after - comparison_sample_before)
)
if (interactive()) {
  View(preview06_sample_results, title = "08b - Sample-average before and after probabilities")
}



# 09. Combine the results into one before/after table (original lines 246-255) ----
# Averages are calculated over probabilities, using the SAME draws before/after.
# The sample calculation gives equal weight to each fitted respondent ID.

# Make six rows: three for the selected ID, followed by three for the sample average.
comparison_results <- data.frame(

  # Label whose probabilities each row describes.
  scope = rep(c(paste("ID", comparison_id), "Sample average"), each = 3L),

  # Label the alternative within each scope.
  alternative = rep(c("Camera 1", "Camera 2", "Buy neither"), 2L),

  # Convert BEFORE probabilities to percentages.
  before_percent = 100 * c(comparison_id_before, comparison_sample_before),

  # Convert AFTER probabilities to percentages.
  after_percent = 100 * c(comparison_id_after, comparison_sample_after)
)

# Subtract before from after to get changes in percentage points.
comparison_results$change_percentage_points <-
  comparison_results$after_percent - comparison_results$before_percent


# 10. Print and view the comparison; export only if requested (original lines 257-269) ----
# Print the selected ID, sample size, interpretation note, and the final six-row table.
cat("\nBefore/after probabilities for the edited camera offers\n")
cat("Selected ID:", as.character(comparison_id), "\n")
cat("Sample average uses", length(comparison_ids), "equally weighted ID groups.\n")
cat("These are exploratory probabilities conditional on the fitted model.\n")
print(comparison_results, row.names = FALSE, digits = 4)

# The original script already opens the final result table here in an interactive session.
if (interactive()) View(comparison_results)


# The original optional inspection/export examples below remain commented out.
# To save a CSV, remove # from the write.csv line and run that line after the results exist.
# This export saves comparison_results; it does not modify the fitted-model files or HTML report.
# To inspect the before/after product indicators:
# View(as.data.frame(comparison_baseline_X))
# View(as.data.frame(comparison_changed_X))
#
# Optional export:
# write.csv(comparison_results, "CSCC_HB_Offer_Comparison.csv", row.names = FALSE)
