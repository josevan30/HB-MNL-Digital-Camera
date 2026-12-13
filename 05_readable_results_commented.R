# LEARNING COPY: 05_readable_results.R
#
# WHERE WE ARE IN THE PROJECT
# File 00 combined the data. File 01 prepared the per-ID training and test inputs.
# File 02 estimated preference weights. File 03 summarized them and checked sampling.
# File 04 checked predictions against the reserved survey answers.
# THIS FILE presents those results as readable tables and an HTML report.
# It also calculates a sample-average probability illustration and one price-change example.
# It uses the fitted models we already have; it does not estimate preference weights again.
#
# WHAT WE ARE BUILDING HERE
# 1. A population preference table with feature comparisons and uncertainty labels.
# 2. A table of each ID's price weight, plus five example IDs and the across-ID spread.
# 3. Readable specifications for one observed pair of cameras and the buy-neither option.
# 4. Probabilities for that example ID and sample-average probabilities for the same offers.
# 5. A comparison after automatically changing only Camera 1's price.
# 6. CSV tables and the HTML page that brings these results together.
#
# THE TWO PROBABILITY COLUMNS HAVE DIFFERENT MEANINGS
# This ID's held-out probability: the saved prediction for ONE ID and ONE test question.
# It was calculated in file 04 with 500 selected later draws per run.
# Sample-average illustration: show the SAME offers hypothetically to EVERY sampled ID,
# use each ID's fitted weights, calculate their probabilities, then average the probabilities.
# It uses 100 selected later draws per run and gives every ID equal weight.
# An ID with 10 original questions gets the same averaging weight as an ID with 30.
# This is a calculation for the survey sample under our model, not an observed market share.
# We still assume that matching IDs across usages refer to one person and that each ID's
# preferences are shared across their available usages in the current pooled model.
#
# THE PREFERENCE LABELS
# Positive mean supported: the population mean's whole 95% interval is above zero.
# Negative mean supported: the whole interval is below zero.
# Sign uncertain: the interval includes zero, so this rule does not label the mean clearly
# positive or negative.
# The rule uses the interval, not just how close the estimated average is to zero.
# These labels concern the POPULATION MEAN; individual people can have different weights.
# Review / Pass screen: the separate sampling-check labels defined in file 03.
# A coefficient's sign label and its diagnostic label answer different questions.
#
# REMEMBER THE THREE DIFFERENT KINDS OF SPREAD
# Posterior SD and Lower/Upper 95% in the population table concern uncertainty in a
# population-mean weight. They do not measure differences in taste between people.
# Lower/Upper 95% in an ID's price table concern uncertainty in THAT person's price weight.
# Estimated spread in the heterogeneity table concerns differences ACROSS IDs' price weights.
#
# HOW TO STUDY IT
# Run files 00 through 04 first in the SAME R session and working folder.
# Work through the numbered sections in order, including their LOOK previews.
# Sections 01-04 define four functions: reusable instructions used LATER IN THIS FILE.
# Defining them does not run their calculations or make a visible result yet.
# The first preview appears in section 05, when we start assembling the report tables.
# Run each complete function definition, including its closing }.
# Section 09 contains a large tryCatch(...) statement. Run that WHOLE section together.
# The HTML text is collected in section 11 and saved/opened in section 12.
# A # line is an explanation. View(...) opens an actual table in RStudio.
# if (interactive()) skips that display during background runs.
# Objects starting with preview05_ are display aids; they do not change the report tables.
# Example previews are skipped if their original example calculation was unavailable.
#
# Original line numbers in the headings refer to your attached 345-line file.
# Extra comments and previews make this learning copy longer.
# All original calculations, helper functions, HTML text, filenames, and opening behavior
# are preserved. When YOU run it, the previews contain your actual results.
#
# SIMPLE R WORDS USED BELOW
# A function stores a reusable instruction. It runs when called with its inputs.
# bundle is a list of three things: models (fitted outputs), predictors (input names),
# and settings (the sampling settings from file 02).
# <- stores a result. $ selects a named part. [[...]] selects a list entry or table column.
# [rows, columns] selects rows/columns; a blank position keeps all entries there.
# %*% multiplies input values by weights and adds the contributions.
# NULL means there is no object/result available yet.
# HTML is text that tells a browser how to display headings, paragraphs, and tables.
# CSS is text that controls their appearance, such as colors, spacing, and fonts.
# Those page-building statements do not estimate additional model parameters.
#
# Stage 05: present the results created by stages 00 through 04.
# The functions below format the tables and calculate a probability illustration.
# They are used in THIS stage; study them after the estimation and checks.


# 01. Define the sample-average probability calculation (original lines 5-31) ----
# X will contain the SAME three offers for every ID: Camera 1, Camera 2, buy neither.
# bundle supplies the fitted models, input names, and sampling settings.
# draws_per_run defaults to 100. The function is called in section 09 below.
cscc_market_probability <- function(X, bundle, draws_per_run = 100L) {
  # Lecture anchors: Mixed Logit example lines 183-190 and 270-279.
  # Average logit probabilities across individual coefficients and draws.
  # Subtracting the maximum utility improves numerical stability without
  # changing the probabilities (First MNL example lines 233-237).

  # Require input columns in exactly the fitted-weight order and exactly three alternatives.
  stopifnot(identical(colnames(X), bundle$predictors), nrow(X) == 3L)

  # Calculate one sample-average probability vector from each fitted run.
  per_run <- lapply(bundle$models, function(fit) {

    # Check that the input-column count matches the number of fitted weights.
    stopifnot(dim(fit$betadraw)[2] == ncol(X))

    # Convert stored-draw positions into original sampling steps, using keep = 5 here.
    stored <- seq_len(dim(fit$betadraw)[3]) * bundle$settings$keep

    # Use the same later portion after step 6,000 as in files 03 and 04.
    later <- which(stored > 6000L)

    # Stop this example calculation if no later draws are available.
    if (!length(later)) stop("No draws remain after the current initial cutoff.")

    # Select up to 100 evenly spaced later stored draws from this run.
    # This reads existing draws; it does not fit or update the model.
    take <- later[unique(round(seq(
      1L, length(later), length.out = min(draws_per_run, length(later))
    )))]
    # Rows of B are respondent-by-draw combinations, columns are coefficients.

    # Take all IDs and all weights, but only the selected draws.
    b <- fit$betadraw[, , take, drop = FALSE]

    # Arrange one row per ID/draw combination, with the 22 weights across columns.
    # aperm changes the order of the array's directions so matrix can group them this way.
    # With 516 IDs and 100 draws, B has 51,600 rows x 22 weight columns per run.
    B <- matrix(aperm(b, c(1L, 3L, 2L)), ncol = ncol(X))

    # Multiply the same three offers by all those weight vectors.
    # u has three alternative rows and one column per ID/draw combination.
    u <- X %*% t(B)

    # In each column, subtract its largest utility from all three utilities.
    # This stabilizes the arithmetic while leaving final probabilities unchanged.
    u <- sweep(u, 2L, apply(u, 2L, max), "-")

    # Exponentiate the adjusted utility scores.
    e <- exp(u)

    # Divide each column's three values by their total, so its probabilities add to 1.
    p <- sweep(e, 2L, colSums(e), "/")

    # Average each alternative's probability across the IDs and selected draws in this run.
    # Every ID contributes the same number of draws, giving equal averaging weight per ID.
    rowMeans(p)
  })

  # Stack the three run-level vectors and average them, giving equal weight to each run.
  probability <- colMeans(do.call(rbind, per_run))

  # Check that the final three values are finite and add to 1, allowing tiny rounding error.
  stopifnot(all(is.finite(probability)), abs(sum(probability) - 1) < 1e-10)

  # Return the sample-average probabilities for the three alternatives.
  probability
}


# 02. Define how to turn coded camera rows into readable specifications (lines 33-56) ----
# Here row means one alternative's full original data row, including all feature levels.
cscc_decode_profile <- function(row) {

  # Buy neither has no camera specifications: return 11 "Not applicable" labels.
  if (row$none == 1) return(rep("Not applicable", 11L))

  # Define a small instruction that reads one feature's 0/1 columns and returns its label.
  level <- function(columns, labels) {

    # Find which of those columns has a 1. unlist turns the selected row into a vector.
    active <- which(as.numeric(unlist(
      row[1, columns, drop = FALSE], use.names = FALSE
    )) == 1)

    # A real camera must have exactly one active level for this feature.
    if (length(active) != 1L) stop("A camera attribute has ambiguous coding.")

    # Return the text label for the active level.
    labels[active]
  }

  # Collect ten readable feature labels plus the actual price, in the order listed below.
  c(

    # Camera type: Digital or DSLR.
    level(c("camera_type_digital", "camera_type_dslr"), c("Digital", "DSLR")),

    # Lens: Fixed or Interchangeable.
    level(c("lens_fixed", "lens_interchangeable"), c("Fixed", "Interchangeable")),

    # Resolution: 3, 5, 8, 10, or 12 MP.
    level(paste0("resolution_", c(3, 5, 8, 10, 12), "mp"), paste(c(3, 5, 8, 10, 12), "MP")),

    # Optical zoom: 3x, 8x, or 12x.
    level(paste0("optical_zoom_", c(3, 8, 12), "x"), paste0(c(3, 8, 12), "x")),

    # Display size: 2.5, 2.7, or 3 inches.
    level(c("display_2_5inch", "display_2_7inch", "display_3inch"), c("2.5 inch", "2.7 inch", "3 inch")),

    # Shooting-mode option, including the manual option when selected.
    level(c("shooting_modes_5_manual", "shooting_modes_5", "shooting_modes_10", "shooting_modes_20"),
      c("5 modes + manual", "5 modes", "10 modes", "20 modes")),

    # Whether video is available.
    level(c("video_no", "video_yes"), c("No", "Yes")),

    # Shutter lag in seconds.
    level(c("shutter_lag_0_2s", "shutter_lag_0_5s", "shutter_lag_0_8s"), c("0.2 s", "0.5 s", "0.8 s")),

    # Power source.
    level(c("power_standard_battery", "power_rechargeable"), c("Standard battery", "Rechargeable")),

    # Weight in grams.
    level(paste0("weight_", c(115, 170, 250, 550), "g"), paste(c(115, 170, 250, 550), "g")),

    # Actual survey price, converted to text so it can sit beside feature labels.
    as.character(row$price)
  )
}


# 03. Define how to display text safely inside the HTML page (original lines 58-65) ----
# A browser treats characters such as < and > as instructions unless they are escaped.
# These replacements make ordinary table values appear as text on the page.
cscc_html_escape <- function(x) {

  # Convert the input to text first.
  x <- as.character(x)

  # Replace the ampersand first, before creating other escaped-character sequences.
  x <- gsub("&", "&amp;", x, fixed = TRUE)

  # Replace the less-than sign.
  x <- gsub("<", "&lt;", x, fixed = TRUE)

  # Replace the greater-than sign.
  x <- gsub(">", "&gt;", x, fixed = TRUE)

  # Replace a double quotation mark.
  x <- gsub('"', "&quot;", x, fixed = TRUE)

  # Return the escaped text. This changes presentation text, not fitted numbers.
  x
}


# 04. Define how to turn an R table into an HTML table (original lines 67-85) ----
# d is the table to display. digits defaults to three decimal places for numeric columns.
cscc_html_table <- function(d, digits = 3L) {

  # If no table is available, return a short paragraph instead of an empty table.
  if (is.null(d) || !nrow(d)) return("<p>No table available.</p>")

  # Prepare each column's displayed cell values.
  cells <- lapply(d, function(x) {

    # For numeric columns, format the display; blank out missing values.
    # The original R table retains its numerical values and precision.
    if (is.numeric(x)) {
      x <- ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
    }

    # Escape the displayed text using the instruction defined just above.
    cscc_html_escape(x)
  })

  # Build one HTML row for each row in the R table.
  rows <- vapply(seq_len(nrow(d)), function(i) {

    # Retrieve this row's displayed value from every prepared column.
    values <- vapply(cells, function(col) col[i], character(1))

    # Wrap those values in table-row and table-cell tags.
    paste0("<tr><td>", paste(values, collapse = "</td><td>"), "</td></tr>")
  }, character(1))

  # Join the table opening, column headings, prepared rows, and closing tags.
  # paste(..., collapse = ...) joins many text pieces into one text value.
  paste0(
    '<div class="table-wrap"><table><thead><tr><th>',
    paste(cscc_html_escape(names(d)), collapse = "</th><th>"),
    "</th></tr></thead><tbody>", paste(rows, collapse = ""),
    "</tbody></table></div>"
  )
}


# 05. Retrieve the earlier result tables and make headings readable (lines 87-106) ----
# These are existing R objects from files 03 and 04; this section does not reread CSVs.
# Use the tables already produced in stages 03 and 04.
# No pre-existing summary CSV files are needed.

# Copy the population-mean weight summary for reporting.
cscc_pop <- hb_population_summary

# Copy the individual price-weight summary.
cscc_ind <- hb_price_summary

# Copy the complete diagnostics table, including the price-spread summary.
cscc_diag <- hb_diagnostics

# Copy the overall prediction scores.
cscc_scores <- hb_validation_scores

# Copy prediction scores separated by usage.
cscc_by_usage <- hb_validation_by_usage

# Copy the question-by-question test predictions, used to choose an example below.
cscc_predictions <- hb_validation_predictions

# Copy the one-row diagnostic overview.
cscc_overview <- hb_diagnostic_overview


# Replace the copied score table's technical column names with readable headings.
if (!is.null(cscc_scores)) names(cscc_scores) <- c(
  "Model", "Choice screens", "Accuracy (%)", "Mean log loss", "Brier score"
)

# Do the same for the score table by usage.
if (!is.null(cscc_by_usage)) names(cscc_by_usage) <- c(
  "Usage", "Model", "Choice screens", "Accuracy (%)", "Mean log loss", "Brier score"
)

# Do the same for the diagnostic overview. The underlying results are unchanged.
if (!is.null(cscc_overview)) names(cscc_overview) <- c(
  "Runs", "Later draws per run", "Quantities checked", "Maximum R-hat",
  "Minimum bulk ESS", "Minimum tail ESS", "R-hat flags", "ESS flags"
)


# LOOK 05: a map of the earlier result tables used to build this report.
# This overview shows their sources and row counts; later previews show the actual tables.
preview05_table_sources <- data.frame(
  source_object = c("hb_population_summary", "hb_price_summary", "hb_diagnostics",
    "hb_validation_scores", "hb_validation_by_usage", "hb_validation_predictions",
    "hb_diagnostic_overview"),
  rows = vapply(list(cscc_pop, cscc_ind, cscc_diag, cscc_scores, cscc_by_usage,
    cscc_predictions, cscc_overview), function(d) if (is.null(d)) 0L else nrow(d), integer(1)),
  used_for = c("Population preference table", "Individual price table", "Across-ID price spread",
    "Overall prediction scores", "Scores by usage", "Choosing a real test-question example",
    "Sampling-check overview"),
  row.names = NULL
)
if (interactive()) {
  View(preview05_table_sources, title = "05 - Earlier result tables used in the report")
}



# 06. Build the readable population preference table (original lines 108-129) ----
# A regression-style table of population mean preferences.

# Remove the population_mean__ prefix to recover the input names.
cscc_keys <- sub("^population_mean__", "", cscc_pop$variable)

# Find their positions in the input order used by the feature-comparison dictionary from 00.
cscc_order <- match(cscc_predictors, cscc_keys)

# Check that all expected coefficients were found in the copied in-memory summary.
# The original error text says "CSV", but this code is using hb_population_summary from 03.
if (anyNA(cscc_order)) stop("The preference CSV does not contain the expected 22 coefficients.")

# Reorder the copied summary to match the dictionary's attribute/comparison labels.
cscc_pop <- cscc_pop[cscc_order, , drop = FALSE]

# Label the sign using the WHOLE 95% interval, not only the average:
# lower bound > 0 means positive supported; upper bound < 0 means negative supported;
# otherwise the interval includes zero and the sign is uncertain.
cscc_sign <- ifelse(cscc_pop$q025 > 0, "Positive mean supported",
  ifelse(cscc_pop$q975 < 0, "Negative mean supported", "Sign uncertain"))

# Assemble one row per population-mean coefficient, with labels explaining each comparison.
HB_readable_coefficients <- data.frame(

  # Name the feature group, such as Resolution or Price.
  Attribute = cscc_coefficient_dictionary$Attribute,

  # Explain what is being compared, such as 5 MP versus the 3 MP reference level.
  Comparison = cscc_coefficient_dictionary$Comparison,

  # Average retained population-mean weight from file 03.
  Posterior_mean = cscc_pop$mean,

  # Uncertainty in that population-mean weight, not differences between people's tastes.
  Posterior_SD = cscc_pop$sd,

  # Lower and upper ends of the population mean's 95% credible interval.
  Lower_95 = cscc_pop$q025,
  Upper_95 = cscc_pop$q975,

  # The sign label calculated above.
  Sign = cscc_sign,

  # Apply the separate R-hat/ESS screening rule defined in file 03.
  Diagnostic_status = cscc_screen_status(cscc_pop),

  # Keep the text labels as ordinary text columns.
  stringsAsFactors = FALSE
)

# Give the assembled table the headings that will appear in the report.
names(HB_readable_coefficients) <- c(
  "Attribute", "Comparison", "Posterior mean", "Posterior SD",
  "Lower 95%", "Upper 95%", "Sign", "Diagnostic status"
)


# LOOK 06: the exact population preference table that will appear in HTML section 1.
# Read Comparison before interpreting a weight: it names the reference level.
# The sign label uses the interval; Diagnostic status uses the sampling checks.
if (interactive()) {
  View(HB_readable_coefficients, title = "06 - Readable population preference coefficients")
}



# 07. Build the individual price table and choose five examples (lines 131-150) ----
# Individual price estimates: their intervals describe uncertainty for each ID.

# Retrieve the ID labels from the individual summary.
cscc_ids <- cscc_ind$respondent_id

# If IDs are numeric, display them as full numbers with no decimal places.
# IDs are identifying labels here, not quantities to average.
if (is.numeric(cscc_ids)) cscc_ids <- formatC(cscc_ids, format = "f", digits = 0)

# Assemble one row for every ID's price weight.
HB_readable_individual_prices <- data.frame(

  # Store the ID as text for display.
  ID = as.character(cscc_ids),

  # That ID's average price coefficient, for a 100-unit price increase because we use price100.
  Price_coefficient = cscc_ind$mean,

  # The lower and upper 95% bounds describe uncertainty about THIS ID's price weight.
  Lower_95 = cscc_ind$q025,
  Upper_95 = cscc_ind$q975,

  # Convert the fraction of negative price-weight draws to a percentage: 0.95 becomes 95.
  # This is about the coefficient's sign, not the probability of choosing a camera.
  Probability_negative_percent = 100 * cscc_ind$probability_negative,

  # Attach the sampling-check label for this ID's price coefficient.
  Diagnostic_status = cscc_screen_status(cscc_ind),
  stringsAsFactors = FALSE
)

# Set readable headings for the complete individual price table.
names(HB_readable_individual_prices) <- c(
  "ID", "Price coefficient", "Lower 95%", "Upper 95%",
  "Probability coefficient is negative (%)", "Diagnostic status"
)


# LOOK 07a: the full individual price table, one row per ID.
# 100 in the negative-probability column means all retained draws for that ID were negative.
# A negative price weight lowers utility when price increases, holding other inputs fixed.
if (interactive()) {
  View(HB_readable_individual_prices, title = "07a - Every ID's price coefficient")
}


# Find the row positions from the lowest to highest average price coefficient.
# order gives positions; it does not rearrange the full readable table itself.
cscc_sorted <- order(cscc_ind$mean)

# Choose five evenly spaced positions through that ordered list, including its two ends.
# These are illustrations of different estimated price weights, not established segments.
cscc_examples <- cscc_sorted[unique(round(seq(
  1L, length(cscc_sorted), length.out = 5L
)))]


# LOOK 07b: the five example IDs selected from low to high average price weights.
# These are the same five rows displayed first in HTML section 3.
preview05_example_ids <- HB_readable_individual_prices[cscc_examples, , drop = FALSE]
if (interactive()) {
  View(preview05_example_ids, title = "07b - Five individual price examples")
}


# 08. Retrieve the estimated differences in price weights across IDs (lines 151-158) ----
# Take the sample_price_sd row already calculated and summarized in file 03.
# It describes the across-ID standard deviation computed separately at each retained draw.
# Here we display its average, uncertainty range, and sampling-check numbers.
cscc_heterogeneity <- cscc_diag[
  cscc_diag$variable == "sample_price_sd",
  c("mean", "q025", "q975", "rhat", "ess_bulk", "ess_tail"),
  drop = FALSE
]

# Give that one-row table readable headings.
# A positive spread estimate alone is not a formal test against a homogeneous model.
names(cscc_heterogeneity) <- c(
  "Estimated spread", "Lower 95%", "Upper 95%", "R-hat", "Bulk ESS", "Tail ESS"
)


# LOOK 08: the across-ID price-spread summary used in HTML section 3.
# Its interval describes uncertainty about the spread itself, not an individual ID's weight.
if (interactive()) {
  View(cscc_heterogeneity, title = "08 - Differences in price coefficients across IDs")
}



# 09. Build one camera-offer example and price-change illustration (lines 160-258) ----
# RUN THIS WHOLE SECTION TOGETHER, including the complete tryCatch(...) expression.
# The top four helper functions are used here; we do not need to return to another file.
# One observed set of camera specifications and the model's choice probabilities.
# Prefer a held-out screen so its respondent-specific probability is already saved.

# Start the three optional example tables as unavailable, ready to be filled.
HB_example_profiles <- NULL
HB_example_probabilities <- NULL
HB_example_price_change <- NULL

# Start the explanatory notes as empty text, and the optional error message as NULL.
cscc_example_note <- ""
cscc_market_note <- ""
cscc_example_error <- NULL

# tryCatch lets the report continue with available results if this optional example fails.
# The error-handling instruction at the end records a message for the HTML page.
tryCatch({

  # Use the combined camera records from file 00 to recover original specifications.
  cscc_camera <- hb_data

  # Prefer the FIRST saved test-prediction row, so its individual probabilities are available.
  # This original report selection can be a different ID from the 30-question teaching
  # examples used in the commented files 01-04.
  if (!is.null(cscc_predictions) && nrow(cscc_predictions)) {

    # Select that one test question's prediction row.
    demo <- cscc_predictions[1, , drop = FALSE]

    # Find the matching ID, usage, and task in the combined camera data.
    keep <- cscc_camera$respondent_id == demo$respondent_id &
      as.character(cscc_camera$scenario) == demo$scenario &
      cscc_camera$task == demo$task

    # Retrieve that ID's already calculated three test probabilities from file 04.
    # These use that ID's own weights and 500 selected draws per run.
    individual_probability <- as.numeric(unlist(demo[1, c(
      "probability_camera_1", "probability_camera_2", "probability_buy_neither"
    )], use.names = FALSE))

  # If there is no saved prediction row, use the first observed question instead.
  } else {

    # Select the first observed row to identify its question.
    first <- cscc_camera[1, , drop = FALSE]

    # Find all three rows belonging to that same ID/usage/task.
    keep <- cscc_camera$respondent_id == first$respondent_id &
      cscc_camera$scenario == first$scenario & cscc_camera$task == first$task

    # No individual probability column is available in this fallback case.
    individual_probability <- NULL
  }

  # Retrieve that question's three alternative rows.
  screen <- cscc_camera[keep, , drop = FALSE]

  # Put them in Camera 1, Camera 2, buy-neither order.
  screen <- screen[order(screen$product), , drop = FALSE]

  # Check that there are exactly three rows in the expected product order.
  stopifnot(nrow(screen) == 3L, all(screen$product == 1:3))

  # Make a table with one attribute per row and one alternative per column.
  HB_example_profiles <- data.frame(

    # Write the eleven attribute/price row labels.
    Attribute = c(
      "Camera type", "Lens", "Resolution", "Optical zoom", "Display size",
      "Shooting modes", "Video", "Shutter lag", "Power", "Weight",
      "Price (survey units)"
    ),

    # Decode each camera's 0/1 inputs into readable labels using section 02's function.
    Camera_1 = cscc_decode_profile(screen[1, , drop = FALSE]),
    Camera_2 = cscc_decode_profile(screen[2, , drop = FALSE]),

    # Decode buy neither; the helper gives it "Not applicable" specifications.
    Buy_neither = cscc_decode_profile(screen[3, , drop = FALSE]),
    stringsAsFactors = FALSE
  )

  # Set the readable alternative-column headings.
  names(HB_example_profiles) <- c("Attribute", "Camera 1", "Camera 2", "Buy neither")

  # Start the probability table, one row per alternative.
  HB_example_probabilities <- data.frame(
    Alternative = c("Camera 1", "Camera 2", "Buy neither"),

    # Mark which alternative was actually selected by this one ID on this question.
    Recorded_choice_on_screen = ifelse(screen$choice == 1, "Selected", ""),
    stringsAsFactors = FALSE
  )

  # Set a readable heading for the recorded-choice column.
  names(HB_example_probabilities)[2] <- "Recorded choice on this screen"

  # Add this ID's held-out probability column if the saved prediction was available.
  # Multiply by 100 for display as percentages.
  if (!is.null(individual_probability)) {
    HB_example_probabilities[["This ID's held-out probability (%)"]] <-
      100 * individual_probability
  }

  # Write a note identifying the exact ID, usage, and original task used in the example.
  cscc_example_note <- paste(
    "Specifications from ID", formatC(screen$respondent_id[1], format = "f", digits = 0),
    "| Usage:", as.character(screen$scenario[1]), "| Task:", screen$task[1]
  )


  # Now show these SAME offers hypothetically to every sampled ID in the fitted model.
  # A market illustration across all ID groups, with equal weight per ID.

  # Package fitted outputs, ordered input names, and sampling settings for the helper.
  bundle <- list(
    models = hb_runs, predictors = hb_predictors, settings = hb_main_settings
  )

  # Keep the 22 model input columns for the three example alternatives.
  X_market <- as.matrix(screen[, cscc_predictors, drop = FALSE])

  # Call section 01's function: calculate and average probabilities across all IDs,
  # using 100 later stored draws per run. It does not average the weights first.
  p_original <- cscc_market_probability(X_market, bundle, draws_per_run = 100L)

  # Add the sample-average percentages beside the one-ID probabilities.
  HB_example_probabilities[["Sample-average illustration (%)"]] <- 100 * p_original


  # Price-change example: use the same offers, changing only Camera 1's price input.
  # Change only Camera 1's price to an adjacent experimentally observed level.

  # List the price levels used in the survey.
  price_levels <- c(130, 200, 330, 550, 700)

  # Read Camera 1's original price from the selected question.
  original_price <- screen$price[1]

  # Find that price's position in the survey-price list.
  price_position <- match(original_price, price_levels)

  # Continue with this illustration only when the original price is on that list.
  if (!is.na(price_position)) {

    # Choose the next lower listed price, unless Camera 1 is already at the lowest price.
    new_price <- if (price_position > 1L) {
      price_levels[price_position - 1L]
    } else {

      # At the lowest price, use the next higher listed price instead.
      price_levels[price_position + 1L]
    }

    # Copy the three-offer input matrix for the changed-price calculation.
    X_changed <- X_market

    # Update ONLY row 1's price100 input. Other features and Camera 2's price stay the same.
    # This changes the illustration's copied inputs, not hb_data or the fitted coefficients.
    X_changed[1, match("price100", cscc_predictors)] <- new_price / 100

    # Calculate sample-average probabilities again for the changed offers.
    p_changed <- cscc_market_probability(X_changed, bundle, draws_per_run = 100L)

    # Put original and changed probabilities side by side for all three alternatives.
    HB_example_price_change <- data.frame(
      Alternative = c("Camera 1", "Camera 2", "Buy neither"),

      # Original sample-average probability, shown as a percentage.
      Original_probability_percent = 100 * p_original,

      # Changed sample-average probability, shown as a percentage.
      Changed_probability_percent = 100 * p_changed,

      # Difference in PERCENTAGE POINTS, not a relative percentage change.
      # All three probabilities can change because they compete within the same choice set.
      Difference_percentage_points = 100 * (p_changed - p_original)
    )

    # Write the actual old and new Camera 1 prices into the table headings.
    names(HB_example_price_change) <- c(
      "Alternative", paste0("Camera 1 price = ", original_price, ": probability (%)"),
      paste0("Camera 1 price = ", new_price, ": probability (%)"),
      "Difference (percentage points)"
    )
  }

  # Explain equal weighting across IDs, the draw counts, and what the illustration represents.
  # This single price change is a comparison, not a search for the best price or profit.
  cscc_market_note <- paste(
    "The sample-average illustration gives equal weight to all",
    dim(bundle$models[[1]]$betadraw)[1],
    "ID groups and uses 100 later stored draws per run.",
    "It pools usage contexts under the current model.",
    "It is a hypothetical choice calculation, not an observed market share.",
    "The individual column refers to this ID only; it uses the previously saved",
    "held-out prediction, calculated with 500 draws per run."
  )

# If anything inside the optional example fails, record its error text for the report.
}, error = function(e) {

  # <<- stores the message outside this small error-handler function.
  cscc_example_error <<- conditionMessage(e)
})


# LOOK 09a: the actual camera specifications used in the report's example.
# These previews are skipped if the corresponding optional result is unavailable.
if (interactive() && !is.null(HB_example_profiles)) {
  View(HB_example_profiles, title = "09a - Readable specifications for the example offers")
}

# LOOK 09b: recorded choice, this ID's saved test probabilities, and sample-average probabilities.
# Every probability is displayed as a percentage. Each probability column sums to 100.
# The single recorded choice belongs to the example ID, not to the whole sample.
if (interactive() && !is.null(HB_example_probabilities)) {
  View(HB_example_probabilities, title = "09b - One ID's probabilities and the sample average")
}

# LOOK 09c: sample-average probabilities before and after the automatic Camera 1 price change.
# The headings show the old and new prices. Difference is measured in percentage points.
if (interactive() && !is.null(HB_example_price_change)) {
  View(HB_example_price_change, title = "09c - Effect of changing only Camera 1's price")
}



# 10. Save the readable tables as CSV files (original lines 260-270) ----
# Save in the current working folder, replacing files with the same names.
# row.names = FALSE avoids adding a separate row-number column.
# Write readable tables next to the existing results.

# Save the readable population coefficient table.
write.csv(HB_readable_coefficients,
  "CSCC_HB_Readable_Coefficients.csv", row.names = FALSE)

# Save the complete readable individual price table.
write.csv(HB_readable_individual_prices,
  "CSCC_HB_Readable_Individual_Prices.csv", row.names = FALSE)

# Save each example table only if the optional calculation produced it.
if (!is.null(HB_example_profiles)) write.csv(HB_example_profiles,
  "CSCC_HB_Example_Camera_Profiles.csv", row.names = FALSE)
if (!is.null(HB_example_probabilities)) write.csv(HB_example_probabilities,
  "CSCC_HB_Example_Choice_Probabilities.csv", row.names = FALSE)
if (!is.null(HB_example_price_change)) write.csv(HB_example_price_change,
  "CSCC_HB_Example_Price_Change.csv", row.names = FALSE)


# 11. Assemble the HTML report's content and appearance (original lines 272-333) ----
# cscc_sections collects paragraphs, headings, and formatted tables as HTML text.
# This part lays out existing results. The sample-average example was calculated above.
cscc_sections <- c(

  # Report title, subtitle, and the existing status/assumptions notice.
  "<h1>HB-MNL: readable results</h1>",
  "<p class='subtitle'>Your estimated preferences and the choice probabilities they imply</p>",
  "<div class='notice'><strong>Current status: preliminary.</strong> The model is fitted. Inspect the numerical diagnostics before final interpretation. Matching IDs across usage files are assumed to identify the same person. Standard MNL comparison and final pricing decisions remain part of the group project.</div>",

  # REPORT SECTION 1: population coefficient table and explanations of its columns.
  "<h2>1. Preference coefficients: the regression-style table</h2>",
  "<p>These are the <strong>population mean preference coefficients</strong>. Each individual ID also has its own estimated coefficients. Positive means favor the listed level relative to its reference; negative means favor the reference on average. These are utility coefficients, rather than percentage changes in purchase probability.</p>",
  "<p><strong>Posterior mean</strong> is the estimated average effect. <strong>Posterior SD</strong> and the <strong>95% credible interval</strong> describe uncertainty about that average. They do not measure the spread of consumers' individual tastes. <strong>Review</strong> marks an outstanding R-hat or effective-sample-size flag.</p>",

  # Convert the actual coefficient table into HTML with the helper from section 04.
  cscc_html_table(HB_readable_coefficients),

  # Explain the camera constant at reference features and price zero.
  # Price zero is outside the actual camera prices observed in this survey.
  "<p>The camera constant is an intercept at the reference features and price zero. Interpret it as part of the complete utility expression; price zero is outside the camera prices observed in this study.</p>",

  # REPORT SECTION 2: original example specifications and choice probabilities.
  "<h2>2. From camera specifications to choice probabilities</h2>",
  "<p>For each ID and stored draw, the model multiplies each feature by its coefficient, adds those contributions to obtain utility, and converts the three utilities into probabilities with exp(utility) / sum(exp(utility)). The calculation includes buy neither. We then average probabilities across draws and, for the sample-average illustration, across IDs.</p>",

  # Add the ID/usage/task note, then the camera-specification and probability tables.
  paste0("<p><strong>", cscc_html_escape(cscc_example_note), "</strong></p>"),
  cscc_html_table(HB_example_profiles),

  # Show probabilities to two decimal places in the HTML display.
  cscc_html_table(HB_example_probabilities, digits = 2L),

  # Add the sample-average interpretation note and the explanation of uncertain choices.
  paste0("<p>", cscc_html_escape(cscc_market_note), "</p>"),
  "<p>A choice probability describes uncertainty. The option with the highest probability need not be the option selected on one particular screen. The recorded choice belongs to the single ID shown above.</p>",

  # Add the original-versus-changed-price comparison.
  "<h3>One change: adjust only Camera 1's price</h3>",
  "<p>The configurations and Camera 2's price stay fixed. Only Camera 1's price changes. These are sample-average illustrative predictions; they do not optimize price.</p>",
  cscc_html_table(HB_example_price_change, digits = 2L),

  # REPORT SECTION 3: five individual price examples and the complete price table.
  "<h2>3. The heterogeneous part: individual price coefficients</h2>",
  "<p>Below are five examples selected across the ordered individual posterior mean price coefficients. They illustrate the output structure and uncertainty; they are not established consumer segments.</p>",

  # Display the five selected IDs. The full table remains available in an expandable panel.
  cscc_html_table(HB_readable_individual_prices[cscc_examples, , drop = FALSE]),

  # <details> and <summary> make a browser section the reader can open and close.
  "<details><summary>Open the complete individual price table</summary>",
  cscc_html_table(HB_readable_individual_prices), "</details>",

  # Then display the across-ID price-spread summary and its explanation.
  "<h3>Estimated spread of latent price coefficients across the sample</h3>",
  "<p>This summarizes the across-ID standard deviation computed separately at each posterior draw. It describes variation among latent individual coefficients under the current model. A positive estimate alone is not a formal test against a homogeneous model.</p>",
  cscc_html_table(cscc_heterogeneity),

  # REPORT SECTION 4: prediction scores already calculated in file 04.
  "<h2>4. Held-out prediction performance</h2>",
  "<p>Higher accuracy and lower log loss/Brier score are better. These scores assess new tasks for IDs represented in training. Comparison with Person B's standard MNL still needs the same held-out screens and compatible predictor coding.</p>",
  cscc_html_table(cscc_scores),

  # Put the scores by usage in another expandable panel.
  "<details><summary>Performance by usage situation</summary>",
  cscc_html_table(cscc_by_usage), "</details>",

  # REPORT SECTION 5: sampling-check overview and the existing model/interpretation notes.
  "<h2>5. Numerical checks and remaining work</h2>",
  "<p>The numerical diagnostics check the sampling algorithm. They are separate from the preference and probability tables above. Good held-out scores do not remove outstanding convergence flags. Review the flagged results before final interpretations or pricing recommendations.</p>",
  cscc_html_table(cscc_overview),
  "<p>The current model uses one normal distribution of individual coefficients and a linear price effect in utility. Explicit usage interactions have not been added. This report organizes the existing analysis; it does not change or refit the model.</p>",

  # Add the report footer reminding the reader that results depend on the stated assumptions.
  "<p class='footer'>Generated from your existing R results. All preference and simulation results remain conditional on the stated model, coding, grouping, and market assumptions.</p>"
)


# LOOK 11a: the overall held-out scores included in HTML section 4.
# Higher accuracy is better; lower log loss and Brier score are better.
if (interactive() && !is.null(cscc_scores)) {
  View(cscc_scores, title = "11a - Readable held-out prediction scores")
}

# LOOK 11b: the scores by usage, included in that section's expandable panel.
if (interactive() && !is.null(cscc_by_usage)) {
  View(cscc_by_usage, title = "11b - Readable prediction scores by usage")
}

# LOOK 11c: the sampling-check overview included in HTML section 5.
# It describes the sampling checks; prediction scores above assess a separate question.
if (interactive() && !is.null(cscc_overview)) {
  View(cscc_overview, title = "11c - Readable numerical-check overview")
}


# If the optional camera example failed, add its recorded error message near the top.
# The available preference tables can still be displayed by the original report code.
if (!is.null(cscc_example_error)) {
  cscc_sections <- append(cscc_sections, paste0(
    "<div class='notice'><strong>Example calculation needs attention:</strong> ",
    cscc_html_escape(cscc_example_error),
    ". The available coefficient tables above are still displayed.</div>"
  ), after = 1L)
}

# Wrap the sections in a complete HTML document and add CSS styling.
cscc_html <- paste0(

  # Begin the document and specify UTF-8 so text characters display properly.
  "<!doctype html><html><head><meta charset='utf-8'>",

  # Let the page adapt to the browser's screen width.
  "<meta name='viewport' content='width=device-width, initial-scale=1'>",

  # Set the browser-tab title and start the style instructions.
  "<title>HB-MNL readable results</title><style>",

  # The next lines set fonts, colors, spacing, table styles, expandable panels,
  # and print appearance. They change presentation, not any model calculation.
  "body{font-family:Arial,sans-serif;color:#17212b;background:#f4f6f8;margin:0;line-height:1.55}",
  "main{max-width:1280px;margin:32px auto;background:white;padding:30px;border-radius:12px}",
  "h1{font-size:30px;margin:0}h2{font-size:23px;margin-top:34px;border-top:1px solid #dfe5eb;padding-top:24px}",
  "h3{font-size:18px}.subtitle{color:#536273;font-size:17px}",
  ".notice{padding:14px 18px;background:#fff2cf;border-left:4px solid #c78c00;margin:20px 0}",
  ".table-wrap{overflow-x:auto;margin:18px 0}table{border-collapse:collapse;width:100%;font-size:14px}",
  "th,td{text-align:left;padding:9px 11px;border-bottom:1px solid #dde4ea;vertical-align:top}",
  "th{background:#e8eff5;color:#17364e}tbody tr:nth-child(even){background:#f8fafc}",
  "summary{cursor:pointer;font-weight:bold;padding:10px;background:#eef3f8}",
  ".footer{font-size:13px;color:#536273}@media print{body{background:white}main{margin:0;padding:0}}",

  # Finish the styles, begin the page body, and insert all the collected report sections.
  "</style></head><body><main>", paste(cscc_sections, collapse = "\n"),

  # Close the main content, page body, and HTML document.
  "</main></body></html>"
)

# 12. Save the report, print key tables, and open the HTML page (lines 334-345) ----
# Choose the output filename in the current working folder.
cscc_report_path <- "CSCC_HB_Readable_Results.html"

# Write the complete page as UTF-8 text. Re-running replaces this HTML file.
writeLines(enc2utf8(cscc_html), cscc_report_path, useBytes = TRUE)

# Print the coefficient table and example probabilities in the Console as well.
cat("\nREADABLE COEFFICIENT TABLE\n")
print(HB_readable_coefficients, row.names = FALSE, digits = 4)
cat("\nEXAMPLE CHOICE PROBABILITIES\n")
print(HB_example_probabilities, row.names = FALSE, digits = 4)

# Announce the saved report filename and that reporting has finished.
cat("\nReadable report saved at:\n", cscc_report_path, "\n")
cat("Reporting finished. Open the HTML report to read the tables.\n")

# Resolve the saved report to its full path on this computer.
cscc_report_absolute <- normalizePath(cscc_report_path, winslash = "/", mustWork = TRUE)

# Choose the local-file URL prefix appropriate for a Windows drive or another system.
cscc_file_prefix <- if (grepl("^[A-Za-z]:", cscc_report_absolute)) "file:///" else "file://"

# Turn the path into a browser-readable address, handling characters such as spaces.
cscc_report_url <- paste0(cscc_file_prefix, utils::URLencode(cscc_report_absolute, reserved = FALSE))

# In an interactive R session, try to open that saved page in the browser.
# If automatic opening fails, you can still open the saved HTML file manually.
if (interactive()) try(utils::browseURL(cscc_report_url), silent = TRUE)


# LOOK 12: which report files are present in the working folder at the end.
# The example CSVs are optional; their presence here means a file exists with that name.
# The HTML page is the report just saved by this script.
preview05_output_files <- data.frame(
  file = c("CSCC_HB_Readable_Coefficients.csv", "CSCC_HB_Readable_Individual_Prices.csv",
    "CSCC_HB_Example_Camera_Profiles.csv", "CSCC_HB_Example_Choice_Probabilities.csv",
    "CSCC_HB_Example_Price_Change.csv", cscc_report_path),
  row.names = NULL
)
preview05_output_files$present_in_working_folder <- file.exists(preview05_output_files$file)
if (interactive()) {
  View(preview05_output_files, title = "12 - Available readable tables and HTML report")
}

# WHERE THIS LEAVES US
# We have the same fitted analysis, now presented as readable tables and a saved HTML page.
# The sample-average calculations illustrate the specified offers and one price change.
# They do not optimize price, estimate profit, or establish that the sample represents a whole market.
# The report keeps the original sampling checks and modelling assumptions visible.
