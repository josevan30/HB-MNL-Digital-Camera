# LEARNING COPY: 03_diagnostics.R
#
# WHERE WE ARE IN THE PROJECT
# File 00 combined the datasets. File 01 organized the answers and train/test split.
# File 02 estimated the preference weights and saved many possible sets of weights.
# THE MODELLING HAS ALREADY HAPPENED. Here we examine and summarize those results.
# This file also calculates averages and uncertainty ranges; it is not just setup.
# File 04 will check predictions against the questions reserved for testing.
#
# WHAT WE ARE BUILDING HERE
# 1. A selected later part of each run's stored draws, for these checks and summaries.
# 2. A table summarizing each checked quantity: its average, uncertainty, and checks.
# 3. Separate tables for population weights and each person's price weight.
# 4. Rules for the "Review" and "Pass screen" labels used in the readable results.
#
# REMEMBER THESE WORDS
# Coefficient / weight: how an input such as price affects utility in the model.
# Draw: one sampled set of weights from the fitted model, including all IDs.
# Chain: one estimation run. Here the three runs from file 02 are our three chains.
# Predictor: an input column, such as video_yes or price100. There are 22 here.
# Quantity: one item being checked. It can be a coefficient or another stored measure.
# Population mean: the shared population's typical weight estimated by the model.
# It is read from the model's population output, not calculated as a simple mean of IDs.
# Individual price weight: one person's sampled coefficient for price100.
# Price spread: how different people's price weights are from one another at a draw.
# Training log-likelihood: a measure of how well the model accounts for training choices.
#
# HOW TO READ THE SUMMARY COLUMNS
# mean: the average of the retained values across all three runs.
# sd: how spread out those retained values are; this describes uncertainty in that quantity.
# q025 and q975: the lower and upper ends of the middle 95% of its retained values.
# If the sampling is reliable, these give a 95% credible interval under the model.
# This interval concerns a model quantity; it is not the range containing 95% of people.
# rhat: checks whether the runs and their earlier/later parts explore similar values.
# Values close to 1 are reassuring; this script flags values at or above 1.01.
# ess_bulk: effective information in the main part of the sampled values.
# ess_tail: effective information in the outer parts, relevant to uncertainty ranges.
# ESS stands for Effective Sample Size. Linked draws can provide less information
# than the same number of independent draws. ESS estimates that information count.
# ESS is not the number of people or survey answers; larger values are preferable.
# mcse_mean: remaining numerical uncertainty in the reported average due to finite sampling.
# It differs from sd, which describes the spread of the quantity's possible values.
#
# HOW TO STUDY THIS FILE
# Run files 00, 01, and 02 first in the SAME R session and working folder.
# Work through the numbered sections in order, including their LOOK previews.
# Run each complete statement, including its closing ) or }.
# Section 06 contains a for loop: run the WHOLE section together.
# The comments inside that loop explain its parts; they are not separate scripts.
# A # line is an explanation. View(...) opens an actual table in RStudio.
# if (interactive()) skips that display during background runs.
# Objects starting with preview03_ are only for looking at intermediate results.
# The original analysis objects and all their calculations are preserved.
#
# Original line numbers in the headings refer to your attached 181-line file.
# Comments and previews make this learning copy longer.
# The previews show your real stored results when YOU run this file; no estimates
# have been invented for the example tables.
#
# IMPORTANT LIMIT OF THESE CHECKS
# Passing this screen means no problem was flagged by THESE rules for that quantity.
# It does not prove that the entire model is correct or that predictions will be accurate.
# The script screens the 22 population means, each ID's price weight, price spread,
# and training log-likelihood. It does not individually screen every feature weight
# for every ID or every relationship between weights.
#
# SIMPLE R NOTATION
# <- stores a result. $ selects a named part. [[j]] selects list entry j.
# length(...) counts entries. dim(...) gives an array's size in each direction.
# t(...) swaps rows and columns. cbind(...) puts columns side by side.
# lapply(...) repeats a job and returns a list.
# vapply(...) repeats a job and requires each answer to have a stated size/type.
# ! means "not"; & / && mean "and"; | / || mean "or" in the checks below.
# is.finite(...) checks that a value is a usable finite number rather than NA or infinity.
# TRUE and FALSE are logical answers. mean(TRUE/FALSE values) gives the fraction TRUE.
# 3L and 6000L are whole numbers; the L does not change their value.
#
# Stage 03: check the fitted runs created or loaded by 02_fit.R.
# Uses hb_runs, hb_predictors, hb_main_settings, and Data_hb_train.
# It does not estimate a new model.
# Modern R-hat/ESS checks are additions to the supplied lecture example.
# References: https://mc-stan.org/posterior/reference/rhat.html
# https://mc-stan.org/posterior/reference/draws_summary.html


# 01. Check the package used for summaries and sampling checks (original lines 1-10) ----
# posterior supplies the summary, R-hat, and ESS functions used below.
# This only checks for the package. If missing, run the installation command shown
# in the Console, then run this section again.
if (!requireNamespace("posterior", quietly = TRUE)) {
  stop("Install posterior first: install.packages('posterior')")
}


# 02. Count the runs, inputs, and IDs we are working with (original lines 12-20) ----
# Each completed run in hb_runs counts as one chain. Currently there are three.
n_chains <- length(hb_runs)

# Count the selected input columns. File 02 learned one weight per ID for each of these inputs.
n_predictors <- length(hb_predictors)

# Read the ID labels from the training list, preserving their order.
respondent_ids <- names(Data_hb_train$lgtdata)

# Count the IDs in that list: 516 for the current three datasets.
n_respondents <- length(Data_hb_train$lgtdata)

# Find which input-column position belongs to price100, so we can extract price weights.
price_index <- match("price100", hb_predictors)

# Stop if there are fewer than two runs, no inputs, no price100 input,
# the ID count is inconsistent, or an ID label is duplicated.
# is.na(price_index) means that match could not find price100.
if (n_chains < 2L || n_predictors < 1L || is.na(price_index) ||
    length(respondent_ids) != n_respondents || anyDuplicated(respondent_ids)) {
  stop("Check the run list, predictor names, and respondent ID mapping.")
}


# LOOK 02: the counts and price-column position used in the checks.
preview03_setup <- data.frame(
  runs = n_chains,
  input_columns = n_predictors,
  respondent_ids = n_respondents,
  price_column_position = price_index
)
if (interactive()) {
  View(preview03_setup, title = "02 - Runs, input columns, and IDs")
}



# 03. Check the size of each fitted coefficient array (original lines 22-28) ----
# Think of betadraw as many tables stacked together.
# Each table has IDs down the rows and the 22 weights across the columns.
# There is one such table per stored draw.
# dim(...) therefore gives three sizes: IDs, weights per ID, stored draws.
# lapply reads these sizes from each run; it does not estimate anything.
model_dimensions <- lapply(hb_runs, function(fit) dim(fit$betadraw))

# Repeat these checks for each run's three size numbers, called d here.
# all(...) requires every run to pass; !all(...) means at least one failed.
if (!all(vapply(model_dimensions, function(d) {

  # Does this run have exactly the same three sizes as run 1?
  identical(d, model_dimensions[[1]]) &&

    # Are there three size numbers, with the expected number of IDs and inputs?
    # With current data, a typical d is c(516, 22, 4000).
    length(d) == 3L && d[1] == n_respondents && d[2] == n_predictors

# logical(1) tells vapply to expect one TRUE/FALSE answer from each check.
}, logical(1)))) {

  # A mismatch can indicate that a different dataset or model output was loaded.
  stop("The three coefficient arrays must have matching dimensions.")
}


# LOOK 03: one row per fitted run, showing its three coefficient-array sizes.
preview03_model_sizes <- data.frame(
  run = seq_along(model_dimensions),
  respondent_ids = vapply(model_dimensions, function(d) d[1], integer(1)),
  weights_per_id = vapply(model_dimensions, function(d) d[2], integer(1)),
  stored_draws = vapply(model_dimensions, function(d) d[3], integer(1))
)
if (interactive()) {
  View(preview03_model_sizes, title = "03 - Size of each fitted coefficient array")
}



# 04. Select the later stored draws for the checks (original lines 30-36) ----
# The third size number from run 1 is its number of stored draws: currently 4,000.
n_stored <- model_dimensions[[1]][3]

# Convert stored positions into original sampling steps.
# With keep = 5, stored positions 1, 2, 3, ... correspond to steps 5, 10, 15, ... .
stored_iterations <- seq_len(n_stored) * hb_main_settings$keep

# Choose to leave out the first 6,000 sampling steps as an initial settling period.
# This is a chosen analysis cutoff, not a universal rule or proof that settling is finished.
# The sampling checks below still matter.
initial_cutoff <- 6000L

# Keep the stored POSITIONS whose original sampling step is greater than 6,000.
# First 6,000 steps / 5 = 1,200 stored draws left out of THESE summaries.
# 4,000 - 1,200 = 2,800 retained draws PER RUN, or 8,400 across the three runs.
# First retained draw: position 1,201, from sampling step 6,005.
# This selects indices; it does not delete anything from hb_runs or the saved .rds files.
retained_index <- which(stored_iterations > initial_cutoff)

# Stop if fewer than 20 stored draws per run remain after applying the cutoff.
# This is a minimum-count check, not a guarantee of enough effective information.
if (length(retained_index) < 20L) {
  stop("Too few draws remain after the current initial cutoff.")
}


# LOOK 04a: a simple accounting of the stored draws, one row per run.
preview03_draw_counts <- data.frame(
  run = seq_len(n_chains),
  total_sampling_steps = hb_main_settings$R,
  save_every = hb_main_settings$keep,
  stored_draws = n_stored,
  initial_steps_left_out = initial_cutoff,
  stored_draws_left_out = n_stored - length(retained_index),
  retained_draws = length(retained_index)
)
if (interactive()) {
  View(preview03_draw_counts, title = "04a - Stored and retained draw counts")
}

# LOOK 04b: a few actual draw positions around the cutoff, plus the first and last.
# Read across a row: stored draw 1,200 is step 6,000 and is left out.
# Stored draw 1,201 is step 6,005 and is used. This table applies to every run.
preview03_boundary_positions <- sort(unique(c(
  1L, tail(which(stored_iterations <= initial_cutoff), 3L),
  head(retained_index, 3L), n_stored
)))
preview03_cutoff_examples <- data.frame(
  stored_draw = preview03_boundary_positions,
  original_sampling_step = stored_iterations[preview03_boundary_positions],
  used_for_checks = preview03_boundary_positions %in% retained_index
)
if (interactive()) {
  View(preview03_cutoff_examples, title = "04b - Exactly where the cutoff applies")
}



# 05. Name the items to inspect and prepare their container (original lines 38-56) ----
# We already HAVE the fitted coefficients. This section lists which parts to examine.
# Diagnostic scope:
# - all population-mean coefficients (normal hierarchy, ncomp = 1, no Z);
# - each sampled respondent's price coefficient;
# - the sample SD of price coefficients at each draw;
# - training log-likelihood.
# Other individual feature coefficients and all covariance entries are not
# exhaustively screened by this script. Passing these checks does not prove
# model validity, predictive accuracy, or convergence of every parameter.


# Make one name per checked item, in the same order used to fill the container later.
diagnostic_names <- c(

  # 22 names for the population's typical weight for each input.
  paste0("population_mean__", hb_predictors),

  # One name per ID for their individual price weight: currently 516 names.
  paste0("individual_price__", respondent_ids),

  # Add one measure of differences in price weights across IDs, and one training-fit measure.
  "sample_price_sd", "training_log_likelihood"
)

# Make room for the values we will extract from the fitted models in section 06.
# An array is a container arranged in more than two directions.
diagnostic_array <- array(

  # Start the cells as empty numeric values. We replace them with actual stored results.
  NA_real_,

  # Directions: retained draws, runs, checked items.
  # Currently this is 2,800 x 3 x 540, where 540 = 22 + 516 + 1 + 1.
  dim = c(length(retained_index), n_chains, length(diagnostic_names)),

  # Attach the checked-item names to the third direction.
  dimnames = list(NULL, NULL, diagnostic_names)
)


# LOOK 05: a map of all the items we will examine, with a description for each group.
# These are item names and explanations; their actual values are extracted next.
preview03_quantities <- data.frame(
  position = seq_along(diagnostic_names),
  quantity = diagnostic_names,
  meaning = c(
    rep("Population's typical weight for this input", n_predictors),
    rep("This ID's individual price weight", n_respondents),
    "Spread of price weights across IDs at each draw",
    "Training log-likelihood at each draw"
  ),
  row.names = NULL
)
if (interactive()) {
  View(preview03_quantities, title = "05 - Items being checked")
}



# 06. Extract the actual values from every fitted run (original lines 58-93) ----
# Run this WHOLE for loop and the following finite-value check together.
# This is reading existing fitted results. There is no estimation call here.
for (j in seq_len(n_chains)) {

  # Tell us which run's stored output is being read.
  cat("Reading stored draws from run", j, "of", n_chains, "\n")

  # Use fit as a short name for this run's fitted output.
  fit <- hb_runs[[j]]

  # A. Confirm that these results use the expected model setup.
  # This script expects weights without forced positive/negative signs.
  # If SignRes exists and any entry is nonzero, stop because the setup differs.
  if (!is.null(fit$SignRes) && any(fit$SignRes != 0)) {
    stop("This script expects the current unrestricted model, without sign restrictions.")
  }

  # The population output and training-fit measure should each have one entry per stored draw.
  # Check that their lengths match the 4,000 stored coefficient draws.
  if (length(fit$nmix$compdraw) != n_stored ||
      length(fit$loglike) != n_stored) {
    stop("A run's stored draws and log-likelihood have different lengths.")
  }

  # For every retained draw, check for one population component with 22 typical weights.
  # comp[[1]] means that draw's one component; mu holds its population-mean weights.
  if (!all(vapply(fit$nmix$compdraw[retained_index], function(comp) {
    length(comp) == 1L && length(comp[[1]]$mu) == n_predictors
  }, logical(1)))) {
    stop("This check expects the professor's ncomp = 1 specification.")
  }


  # B. Extract the 22 population-mean weights from each retained draw.
  # vapply collects each draw's mu values; numeric(n_predictors) requires 22 numbers.
  # t(...) puts retained draws in rows and the 22 population weights in columns.
  # Current result: 2,800 rows x 22 columns.
  population_means <- t(vapply(
    fit$nmix$compdraw[retained_index],
    function(comp) as.numeric(comp[[1]]$mu),
    numeric(n_predictors)
  ))

  # C. Extract only the price weight for EVERY ID at every retained draw.
  # The first blank position in [ , price_index, retained_index] keeps all IDs.
  # matrix(...) arranges IDs by draws; t(...) turns it into draws by IDs.
  # Current result: 2,800 rows x 516 columns, one column per ID's price weight.
  individual_prices <- t(matrix(
    fit$betadraw[, price_index, retained_index, drop = FALSE],
    nrow = n_respondents,
    ncol = length(retained_index)
  ))

  # D. Put the pieces side by side, then insert them into this run's array slice.
  # [, j, ] means all retained draws, this run, and all checked items.
  diagnostic_array[, j, ] <- cbind(

    # First the 22 population-mean weights.
    population_means,

    # Then the 516 individual price weights, in the ID order established above.
    individual_prices,

    # For each draw (row), calculate how different the IDs' price weights are.
    # This is spread ACROSS PEOPLE at that draw, not uncertainty for just one person.
    apply(individual_prices, 1, stats::sd),

    # Finally the training log-likelihood for the corresponding retained draw.
    # This describes training fit; it does not check predictions on reserved questions.
    as.numeric(fit$loglike)[retained_index]
  )
}

# Stop if any extracted cell contains NA, infinity, or another non-finite value.
# The container should now be filled with usable numbers from the existing fits.
if (any(!is.finite(diagnostic_array))) {
  stop("Non-finite stored values were found; inspect the saved model draws.")
}


# LOOK 06: actual population-mean price values from the first ten retained draws.
# Each run has its own column. Each row is a retained sampling draw, not a respondent.
# This helps you see what is being compared before the checks are summarized.
# Only a few cells are copied into the preview; the full array stays available below.
preview03_first_positions <- seq_len(min(10L, length(retained_index)))
preview03_price_by_run <- data.frame(
  stored_draw = retained_index[preview03_first_positions],
  sampling_step = stored_iterations[retained_index[preview03_first_positions]],
  setNames(as.data.frame(diagnostic_array[
    preview03_first_positions, , match("population_mean__price100", diagnostic_names)
  ]), paste0("run_", seq_len(n_chains))),
  row.names = NULL
)
if (interactive()) {
  View(preview03_price_by_run, title = "06 - Population price draws across runs")
}



# 07. Calculate the summary table and sampling checks (original lines 95-108) ----
# These statements DO calculate averages, uncertainty ranges, R-hat, and ESS.
# They summarize the selected results; they do not fit a new model.
cat("Computing summaries and convergence diagnostics from existing draws...\n")

# Tell posterior how to read our draws-by-runs-by-items array.
diagnostic_draws <- posterior::as_draws_array(diagnostic_array)

# Summarize each named item into one row, using all three runs' retained draws.
# as.data.frame(...) makes the result an ordinary table.
hb_diagnostics <- as.data.frame(posterior::summarise_draws(

  # Supply the arranged stored draws to summarize.
  diagnostic_draws,

  # The average sampled value for this item.
  mean = base::mean,

  # The spread of its sampled values: uncertainty about this item under the model.
  sd = stats::sd,

  # Lower end of the middle 95% of sampled values: the 2.5% point.
  # unname(...) removes an extra label from the calculated number.
  q025 = function(x) unname(stats::quantile(x, 0.025)),

  # Upper end of that middle 95%: the 97.5% point.
  q975 = function(x) unname(stats::quantile(x, 0.975)),

  # Check agreement between runs and their parts; R-hat close to 1 is reassuring.
  rhat = posterior::rhat,

  # Estimate effective information in the main part of the sampled values.
  ess_bulk = posterior::ess_bulk,

  # Estimate effective information in the outer parts of the sampled values.
  ess_tail = posterior::ess_tail,

  # Estimate numerical sampling uncertainty in the reported mean itself.
  mcse_mean = posterior::mcse_mean,

  # Use one CPU core for these summaries. This does not change the stored model draws.
  .cores = 1
))


# LOOK 07: the calculated summary table, with one row per checked item.
# Read the column guide at the top of this file for mean, interval, R-hat, ESS, and MCSE.
# The input has 2,800 retained draw rows per run; this output has 540 ITEM rows.
# The draws have been summarized into columns such as mean; they are not survey rows.
if (interactive()) {
  View(hb_diagnostics, title = "07 - Averages, uncertainty, and sampling checks")
}




# 08. Flag items that need review (original lines 111-121) ----
# The flags screen the sampling, not whether a preference is positive or negative.
# Screening guidelines, rather than a guarantee of inference quality.
# Bulk ESS guidance is > 100 times the number of chains: > 300 here.
# Use the same threshold for tail ESS as an initial screening rule.

# Choose a minimum effective sample-size target of 100 times the number of runs.
# Three runs give a target of 300. Both bulk and tail ESS must be GREATER than it.
ess_target <- 100L * n_chains

# Add an R-hat flag: TRUE if R-hat is missing/non-finite or at least 1.01.
hb_diagnostics$rhat_flag <-
  !is.finite(hb_diagnostics$rhat) | hb_diagnostics$rhat >= 1.01

# Add an ESS flag: TRUE if either ESS is missing/non-finite or no greater than the target.
# | means any one of these conditions is enough to flag the item.
hb_diagnostics$ess_flag <-
  !is.finite(hb_diagnostics$ess_bulk) |
  !is.finite(hb_diagnostics$ess_tail) |
  hb_diagnostics$ess_bulk <= ess_target |
  hb_diagnostics$ess_tail <= ess_target


# LOOK 08: only the items flagged for review by at least one rule.
# TRUE in rhat_flag or ess_flag tells you which rule flagged the row.
# If this preview is empty, no item was flagged under these rules.
# No rows are removed from the original hb_diagnostics table.
preview03_flagged_items <- hb_diagnostics[
  hb_diagnostics$rhat_flag | hb_diagnostics$ess_flag,
  c("variable", "mean", "q025", "q975", "rhat", "ess_bulk", "ess_tail",
    "rhat_flag", "ess_flag"), drop = FALSE
]
if (interactive()) {
  View(preview03_flagged_items, title = "08 - Items needing sampling review")
}



# 09. Create a one-row overview of the checks (original lines 123-132) ----
# This gives the overall counts, largest R-hat, and smallest ESS values.
hb_diagnostic_overview <- data.frame(

  # Number of runs being compared.
  chains = n_chains,

  # Retained draw count PER RUN, not across all runs.
  retained_per_chain = length(retained_index),

  # Number of checked items: currently 540, not the number of IDs alone.
  quantities_checked = nrow(hb_diagnostics),

  # Largest R-hat; na.rm = TRUE leaves out missing values when taking this maximum.
  max_rhat = max(hb_diagnostics$rhat, na.rm = TRUE),

  # Smallest bulk ESS.
  min_bulk_ess = min(hb_diagnostics$ess_bulk, na.rm = TRUE),

  # Smallest tail ESS.
  min_tail_ess = min(hb_diagnostics$ess_tail, na.rm = TRUE),

  # Count items with an R-hat flag.
  rhat_flags = sum(hb_diagnostics$rhat_flag),

  # Count items with an ESS flag. An item can contribute to BOTH flag counts.
  ess_flags = sum(hb_diagnostics$ess_flag)
)


# LOOK 09: the overall counts, worst R-hat, and smallest ESS values.
# rhat_flags and ess_flags count checked items, not automatically distinct people.
if (interactive()) {
  View(hb_diagnostic_overview, title = "09 - Overall diagnostic overview")
}


# 10. Separate the population and individual price summaries (original lines 133-144) ----
# Keep the rows whose names begin with population_mean__: currently 22 rows.
hb_population_summary <- hb_diagnostics[
  startsWith(hb_diagnostics$variable, "population_mean__"), , drop = FALSE
]

# Keep the rows whose names begin with individual_price__: currently 516 rows.
hb_price_summary <- hb_diagnostics[
  startsWith(hb_diagnostics$variable, "individual_price__"), , drop = FALSE
]

# Add each ID as a separate column, using the same order used to extract the price weights.
hb_price_summary$respondent_id <- respondent_ids

# For each ID, calculate the fraction of all retained price weights that are negative.
# [, , n_predictors + i] selects that ID's price weight across all retained draws and runs.
# < 0 returns TRUE for negative weights; mean(...) gives the fraction that are TRUE.
# A result of 0.95 means 95% of those draws have a negative price coefficient.
# It concerns the SIGN of the price weight, not the chance of choosing a camera.
# Final population/individual previews appear after the label function in section 13.
hb_price_summary$probability_negative <- vapply(
  seq_len(n_respondents),
  function(i) mean(diagnostic_array[, , n_predictors + i] < 0),
  numeric(1)
)


# 11. Save the four summary tables as CSV files (original lines 146-149) ----
# Write to the current working folder. Existing CSVs with these names are replaced.
# row.names = FALSE avoids adding a separate row-number column.
# First: all checked items, their summaries, and the two flag columns.
write.csv(hb_diagnostics, "CSCC_HB_Diagnostics.csv", row.names = FALSE)

# Second: the one-row overall diagnostic overview.
write.csv(hb_diagnostic_overview, "CSCC_HB_Diagnostics_Overview.csv", row.names = FALSE)

# Third: the 22 population-mean weight summaries.
write.csv(hb_population_summary, "CSCC_HB_Population_Preferences.csv", row.names = FALSE)

# Fourth: each ID's price-weight summary and fraction of negative draws.
write.csv(hb_price_summary, "CSCC_HB_Individual_Price_Summary.csv", row.names = FALSE)


# 12. Print selected results and release temporary storage (original lines 151-173) ----
# Print the one-row overview in the Console.
# digits = 5 controls printed precision, not the numbers saved in the tables.
cat("\nOUTPUT 1: diagnostic overview\n")
print(hb_diagnostic_overview, row.names = FALSE, digits = 5)


# Next print the items with the largest R-hat, with missing values placed first.
cat("\nOUTPUT 2: ten quantities with the highest Rhat\n")

# order(...) returns row positions in that order; it does not rearrange hb_diagnostics.
worst_order <- order(hb_diagnostics$rhat, decreasing = TRUE, na.last = FALSE)

# Show up to ten rows and only the four listed columns for this Console display.
print(hb_diagnostics[
  head(worst_order, 10),
  c("variable", "rhat", "ess_bulk", "ess_tail")
], row.names = FALSE, digits = 5)


# Then print the population's typical price weight and its uncertainty/checks.
cat("\nOUTPUT 3: population mean price coefficient\n")
print(hb_population_summary[
  hb_population_summary$variable == "population_mean__price100",
  c("variable", "mean", "q025", "q975", "rhat", "ess_bulk", "ess_tail", "mcse_mean")
], row.names = FALSE, digits = 5)


# getwd() shows which working folder received the four CSV files.
# These messages remind us to review flags and check prediction quality separately.
cat("\nSummary CSVs saved in:", getwd(), "\n")
cat("Review flagged quantities before interpreting the estimates.\n")
cat("The preference summaries remain provisional until these checks are reviewed.\n")
cat("Passing these checks does not measure held-out predictive performance.\n")


# Free the extra array and its posterior-format copy now that summaries are finished.
# This removes temporary objects from memory. It does not delete the fitted hb_runs,
# their saved .rds files, or the summary tables we just calculated.
# Release the extra diagnostic array; completed model runs remain available.
rm(diagnostic_array, diagnostic_draws)


# 13. Define the readable status labels (original lines 175-181) ----
# A function stores a reusable instruction. It runs when called with a summary table.
# Stage 05 uses it, and our final previews below call it now so you can see the labels.
# Define the labels used when presenting these diagnostic results in stage 05.
cscc_screen_status <- function(d) {

  # Mark an item as bad if ANY of these R-hat/ESS conditions is met.
  # The fixed ESS threshold of 300 here matches this project's current three-run setup.
  bad <- !is.finite(d$rhat) | d$rhat >= 1.01 |
    !is.finite(d$ess_bulk) | d$ess_bulk <= 300 |
    !is.finite(d$ess_tail) | d$ess_tail <= 300

  # Give each row "Review" if bad is TRUE; otherwise give it "Pass screen".
  # This labels sampling checks. It does not label the direction of a preference.
  ifelse(bad, "Review", "Pass screen")
}


# LOOK 13a: the population summary with easier column names and the actual status labels.
# This makes a display copy. The original summary table and its CSV are unchanged.
# average_weight is the mean estimate; lower_95 / upper_95 describe uncertainty about it.
# Review means the sampling needs attention, even if the average looks sensible.
preview03_population_table <- data.frame(
  input = sub("^population_mean__", "", hb_population_summary$variable),
  average_weight = hb_population_summary$mean,
  lower_95 = hb_population_summary$q025,
  upper_95 = hb_population_summary$q975,
  Rhat = hb_population_summary$rhat,
  bulk_ESS = hb_population_summary$ess_bulk,
  tail_ESS = hb_population_summary$ess_tail,
  diagnostic_status = cscc_screen_status(hb_population_summary),
  row.names = NULL
)
if (interactive()) {
  View(preview03_population_table, title = "13a - Population weights and screen labels")
}

# LOOK 13b: each ID's price-weight summary, with uncertainty and status.
# This preview converts probability_negative from a fraction to a PERCENTAGE for display.
# For example, 0.95 in hb_price_summary is shown as 95 here; the original is unchanged.
# The percentage describes how often the sampled coefficient is negative.
# It is not the probability of choosing a camera or a percentage change in sales.
preview03_individual_price_table <- data.frame(
  respondent_id = hb_price_summary$respondent_id,
  average_price_weight = hb_price_summary$mean,
  lower_95 = hb_price_summary$q025,
  upper_95 = hb_price_summary$q975,
  probability_negative_percent = 100 * hb_price_summary$probability_negative,
  Rhat = hb_price_summary$rhat,
  bulk_ESS = hb_price_summary$ess_bulk,
  tail_ESS = hb_price_summary$ess_tail,
  diagnostic_status = cscc_screen_status(hb_price_summary),
  row.names = NULL
)
if (interactive()) {
  View(preview03_individual_price_table, title = "13b - Individual price weights and screen labels")
}

# LOOK 13c: estimated differences in price weights across the sampled IDs.
# This summarizes the across-ID standard deviation calculated separately at each draw.
# lower_95 and upper_95 concern uncertainty about THAT spread.
# A positive spread estimate alone is not a formal comparison with a homogeneous model.
preview03_spread_row <- hb_diagnostics[
  hb_diagnostics$variable == "sample_price_sd", , drop = FALSE]
preview03_spread_table <- data.frame(
  estimated_spread = preview03_spread_row$mean,
  lower_95 = preview03_spread_row$q025,
  upper_95 = preview03_spread_row$q975,
  Rhat = preview03_spread_row$rhat,
  bulk_ESS = preview03_spread_row$ess_bulk,
  tail_ESS = preview03_spread_row$ess_tail,
  diagnostic_status = cscc_screen_status(preview03_spread_row),
  row.names = NULL
)
if (interactive()) {
  View(preview03_spread_table, title = "13c - Differences in price weights across IDs")
}

# WHERE THIS LEAVES US
# We have summarized the fitted results and screened the selected sampling quantities.
# "Pass screen" means this row meets the script's R-hat and ESS rules.
# "Review" means at least one of those checks needs attention.
# Neither label tells us whether an input is liked or disliked, or whether test predictions
# are accurate. File 04 handles prediction checks using the reserved questions.
